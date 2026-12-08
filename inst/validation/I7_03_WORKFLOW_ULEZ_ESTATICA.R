# Gate I7 - independent, optional, read-only ULEZ static workflow.
# source() only defines the function. No original JRS R script is sourced.
# This workflow DOES NOT substitute for the separately accepted I6.05 audit.

spdid_i7_ulez_workflow <- function(
  data_dir = Sys.getenv("SPDID_ULEZ_DATA_DIR", unset = ""),
  output_dir = NULL, write_files = TRUE
) {
  if (!is.character(data_dir) || length(data_dir) != 1L || is.na(data_dir)) {
    stop("Provide a single path `data_dir`.", call. = FALSE)
  }
  if (!nzchar(trimws(data_dir))) {
    message("[I7 ULEZ] SKIPPED: SPDID_ULEZ_DATA_DIR was not set. No external data loaded.")
    return(list(status = "SKIPPED_EXTERNAL_DATA", approved = NA,
                reason = "Data directory not provided"))
  }
  if (!dir.exists(data_dir)) {
    stop("ULEZ external data directory does not exist: ", data_dir,
         call. = FALSE)
  }
  if (!requireNamespace("fixest", quietly = TRUE)) {
    stop("Optional package `fixest` is required for ULEZ estimation.",
         call. = FALSE)
  }
  data_dir <- normalizePath(data_dir, mustWork = TRUE)
  replication_root <- normalizePath(file.path(data_dir, "..", "..", ".."),
                                    mustWork = TRUE)
  paths <- c(
    panel = file.path(replication_root, "data", "derived",
                      "analysis_panel_full_with_exposures.csv"),
    weight_matrix = file.path(replication_root, "data", "derived",
                              "static_W_matrices.rds"),
    assignment = file.path(data_dir, "laqn_station_ulez_assignment.csv")
  )
  if (any(!file.exists(paths))) {
    stop("External ULEZ files missing: ",
         paste(names(paths)[!file.exists(paths)], collapse = ", "),
         call. = FALSE)
  }
  normalize_names <- function(x) {
    y <- tolower(gsub("[^[:alnum:]]+", "_", x))
    gsub("^_|_$", "", y)
  }
  read_data <- function(path) {
    a <- utils::read.csv(path, check.names = FALSE,
                         stringsAsFactors = FALSE)
    names(a) <- normalize_names(names(a))
    a
  }
  to_binary <- function(x) {
    if (is.logical(x)) return(as.integer(x))
    value <- tolower(trimws(as.character(x)))
    result <- rep(NA_integer_, length(value))
    result[value %in% c("1", "true", "t", "yes", "y", "sim")] <- 1L
    result[value %in% c("0", "false", "f", "no", "n", "nao", "n\u00e3o")] <- 0L
    result
  }
  panel <- read_data(paths[["panel"]])
  needed <- c("code", "month", "d_active", "log_y", "s_bench")
  if (!all(needed %in% names(panel))) {
    stop("Missing ULEZ panel columns: ",
         paste(setdiff(needed, names(panel)), collapse = ", "), call. = FALSE)
  }
  panel$code <- toupper(trimws(as.character(panel$code)))
  panel$month <- as.Date(panel$month)
  panel$d_active <- as.integer(panel$d_active)
  panel$log_y <- as.numeric(panel$log_y)
  panel$s_bench <- as.numeric(panel$s_bench)
  if (anyNA(panel$code) || anyNA(panel$month)) {
    stop("Invalid station ID or month in ULEZ panel.", call. = FALSE)
  }
  keep <- is.finite(panel$log_y) & !is.na(panel$d_active)
  dat <- panel[keep, , drop = FALSE]
  dat <- dat[order(dat$code, dat$month), , drop = FALSE]
  ids <- sort(unique(dat$code))
  months <- sort(unique(dat$month))
  if (anyNA(dat$s_bench) || any(!is.finite(dat$s_bench))) {
    stop("Missing reference exposures.", call. = FALSE)
  }
  if (anyDuplicated(paste(dat$code, dat$month, sep = "\r"))) {
    stop("Duplicate station-month rows.", call. = FALSE)
  }
  assignment <- read_data(paths[["assignment"]])
  a_cols <- c("code", "inside_ulez_2019", "inside_ulez_2021",
              "inside_ulez_2023")
  if (!all(a_cols %in% names(assignment))) {
    stop("Station assignment does not have the expected policy columns.",
         call. = FALSE)
  }
  assignment$code <- toupper(trimws(as.character(assignment$code)))
  if (anyDuplicated(assignment$code)) {
    stop("Duplicate station assignment codes.", call. = FALSE)
  }
  a <- assignment[match(ids, assignment$code), , drop = FALSE]
  for (nm in a_cols[-1L]) a[[nm]] <- to_binary(a[[nm]])
  if (anyNA(a[, a_cols, drop = FALSE])) {
    stop("Unknown station assignment: not interpreted as untreated.",
         call. = FALSE)
  }
  starts <- as.Date(c("2019-05-01", "2021-11-01", "2023-09-01"))
  Dmat <- 1L * ((outer(a$inside_ulez_2019, months >= starts[1L], `*`) +
                 outer(a$inside_ulez_2021, months >= starts[2L], `*`) +
                 outer(a$inside_ulez_2023, months >= starts[3L], `*`)) > 0)
  dimnames(Dmat) <- list(ids, as.character(months))
  calendar <- data.frame(source_id = rep(ids, times = length(months)),
                         period = rep(months, each = length(ids)),
                         D = as.integer(as.vector(Dmat)))
  W_list <- readRDS(paths[["weight_matrix"]])
  if (!"bench_0_3km" %in% names(W_list)) {
    stop("No canonical bench_0_3km W found.", call. = FALSE)
  }
  W <- W_list$bench_0_3km
  if (!setequal(rownames(W), ids) || !setequal(colnames(W), ids)) {
    stop("W station IDs do not match the estimation universe.", call. = FALSE)
  }
  W <- W[ids, ids, drop = FALSE]
  map <- spdid::exposure_map(
    W = W, receiver_ids = ids, source_ids = ids, normalization = "none",
    mechanism = "JRS static benchmark 0-3 km",
    justification = "Declared fixed benchmark; no alternative mapping selected"
  )
  design <- spdid::exposure_design(dat, "code", "month", "d_active")
  design <- spdid::add_exposure(design, map, source_treatment = calendar,
                                exposure_threshold = 1e-10)
  state <- design$exposure$states$data
  Sdiff <- max(abs(state$S - dat$s_bench))
  Ddiff <- sum(state$D != dat$d_active)
  model_types <- c("no_exposure", "restricted", "unrestricted")
  fits <- stats::setNames(lapply(model_types, function(m) {
    fit <- spdid::estimate_exposure(
      design, outcome = "log_y", model = m,
      fixed_effects = c("code", "month")
    )
    spdid::exposure_inference(fit, cluster = "code",
                              ci_method = "jrs_1.96")
  }), model_types)
  tested <- spdid::exposure_tests(fits$unrestricted)
  wald <- tested$inference$tests$equal_exposure_slopes
  effect <- spdid::exposure_effects(
    tested, s = c(0, 0.5, 1),
    population = "ULEZ benchmark: researcher-declared illustrative S values",
    scale = "percent_exact", outcome_is_log = TRUE
  )$effects$results
  coefficients <- do.call(rbind, lapply(model_types, function(m) {
    data.frame(model = m, fits[[m]]$inference$coefficients,
               row.names = NULL, stringsAsFactors = FALSE)
  }))
  support <- table(factor(state$state, levels = c("00", "01", "10", "11")))
  diagnostics <- data.frame(
    metric = c("n_rows", "n_stations", "n_months", "n_models",
               "max_S_difference", "n_D_mismatches", "n_models_same_sample"),
    value = as.character(c(nrow(dat), length(ids), length(months), length(fits),
                           Sdiff, Ddiff,
                           sum(vapply(fits, function(f)
                             f$estimation$nobs == nrow(dat), logical(1)))))
  )
  approved <- nrow(dat) == 10138L && length(ids) == 129L &&
    length(months) == 108L && is.finite(Sdiff) && Sdiff <= 1e-12 &&
    Ddiff == 0L && all(vapply(fits, function(f)
      f$estimation$nobs == nrow(dat), logical(1))) &&
    identical(as.integer(support), c(6858L, 386L, 312L, 2582L))
  result <- list(status = if (approved) "PASS" else "DIVERGENT",
                 approved = approved, diagnostics = diagnostics,
                 coefficients = coefficients, support = support,
                 wald = wald, effects = effect, fits = fits,
                 input_paths = paths)
  if (!is.logical(write_files) || length(write_files) != 1L || is.na(write_files)) {
    stop("`write_files` must be TRUE or FALSE.", call. = FALSE)
  }
  if (write_files) {
    if (is.null(output_dir)) {
      output_dir <- file.path(dirname(replication_root), "spdid_auditorias",
                              "I7_03_WORKFLOW_20261207_v01")
    }
    if (!is.character(output_dir) || length(output_dir) != 1L ||
        is.na(output_dir) || !nzchar(trimws(output_dir))) {
      stop("Set a valid independent `output_dir`.", call. = FALSE)
    }
    # Refuse source-tree output BEFORE any directory creation.
    src_root <- normalizePath(replication_root, winslash = "/", mustWork = TRUE)
    tentative <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
    if (identical(tolower(tentative), tolower(src_root)) ||
        startsWith(tolower(paste0(tentative, "/")),
                   tolower(paste0(src_root, "/")))) {
      stop("Output must be outside the read-only JRS source repository.",
           call. = FALSE)
    }
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    output_dir <- normalizePath(output_dir, mustWork = TRUE)
    target <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
    if (identical(tolower(target), tolower(src_root)) ||
        startsWith(tolower(paste0(target, "/")),
                   tolower(paste0(src_root, "/")))) {
      stop("Output resolves inside the read-only JRS source repository.",
           call. = FALSE)
    }
    utils::write.csv(diagnostics, file.path(output_dir, "I7_03_DIAGNOSTICS.csv"),
                     row.names = FALSE)
    utils::write.csv(coefficients, file.path(output_dir, "I7_03_COEFFICIENTS.csv"),
                     row.names = FALSE)
    utils::write.csv(data.frame(state = names(support), n = as.integer(support)),
                     file.path(output_dir, "I7_03_SUPPORT.csv"), row.names = FALSE)
    utils::write.csv(wald, file.path(output_dir, "I7_03_WALD.csv"),
                     row.names = FALSE)
    utils::write.csv(effect, file.path(output_dir, "I7_03_CONDITIONAL_EFFECTS.csv"),
                     row.names = FALSE)
    utils::write.csv(data.frame(file = names(paths), path = unname(paths),
                  md5 = unname(tools::md5sum(paths))),
                  file.path(output_dir, "I7_03_INPUT_MD5.csv"), row.names = FALSE)
    capture.output(sessionInfo(),
                   file = file.path(output_dir, "I7_03_SESSION_INFO.txt"))
    result$output_dir <- output_dir
  }
  message("[I7 ULEZ] ", result$status, " | ", nrow(dat),
          " rows | max S difference ", signif(Sdiff, 4L))
  result
}
