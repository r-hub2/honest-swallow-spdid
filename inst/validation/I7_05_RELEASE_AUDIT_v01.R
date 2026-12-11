# LEGACY ONLY: pinned to spdid 0.1.0.9013; not a 0.1.1 release gate.
# Retained verbatim below for historical provenance; do not invoke on 0.1.1.
# Gate I7.05 -- source package and release audit; standalone and non-destructive.
# Requires the user to invoke spdid_i7_release_audit() explicitly.
# It does NOT source the original JRS replication or rewrite I6.05 evidence.

spdid_i7_release_audit <- function(
    package_dir = "G:/Meu Drive/Trabalhos academicos/spdid",
    output_dir = file.path(dirname(package_dir), "spdid_auditorias",
                           "I7_20261207_v01"),
    run_tests = TRUE, run_check = TRUE, run_ulez = TRUE) {
  if (!dir.exists(package_dir)) {
    stop("Missing `package_dir`: ", package_dir, call. = FALSE)
  }
  package_dir <- normalizePath(package_dir, mustWork = TRUE)
  desc_path <- file.path(package_dir, "DESCRIPTION")
  if (!file.exists(desc_path)) stop("DESCRIPTION missing.", call. = FALSE)
  desc <- read.dcf(desc_path, fields = c("Package", "Version", "Authors@R",
                                        "License", "Description"))
  if (desc[1L, "Package"] != "spdid") {
    stop("Unexpected package in release audit.", call. = FALSE)
  }
  # Normalize DCF scalar before strict comparison. Do not discard a mismatch:
  # report what was actually read and from which file.
  version_read <- trimws(as.character(unname(desc[1L, "Version"])))
  if (length(version_read) != 1L || is.na(version_read) ||
      !identical(version_read, "0.1.0.9013")) {
    stop("I7 release audit expects candidate 0.1.0.9013; found '",
         paste(version_read, collapse = ","), "' in: ", desc_path,
         call. = FALSE)
  }
  checks <- list()
  record <- function(id, condition, observed, requirement = "TRUE") {
    good <- isTRUE(condition)
    checks[[length(checks) + 1L]] <<- data.frame(
      check = id, passed = good, observed = as.character(observed),
      requirement = as.character(requirement), stringsAsFactors = FALSE)
    invisible(good)
  }
  if (!is.logical(run_tests) || length(run_tests) != 1L || is.na(run_tests) ||
      !is.logical(run_check) || length(run_check) != 1L || is.na(run_check) ||
      !is.logical(run_ulez) || length(run_ulez) != 1L || is.na(run_ulez)) {
    stop("run_tests/run_check/run_ulez must be scalar logical values.", call. = FALSE)
  }
  candidate_path <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  source_path <- normalizePath(package_dir, winslash = "/", mustWork = TRUE)
  if (identical(tolower(candidate_path), tolower(source_path)) ||
      startsWith(tolower(paste0(candidate_path, "/")),
                 tolower(paste0(source_path, "/")))) {
    stop("Audit output must be outside the package source tree.", call. = FALSE)
  }
  external <- Sys.getenv("SPDID_ULEZ_DATA_DIR", unset = "")
  if (nzchar(external) && dir.exists(external)) {
    jrs_root <- normalizePath(file.path(external, "..", "..", ".."),
                              winslash = "/", mustWork = TRUE)
    if (identical(tolower(candidate_path), tolower(jrs_root)) ||
        startsWith(tolower(paste0(candidate_path, "/")),
                   tolower(paste0(jrs_root, "/")))) {
      stop("Audit outputs must not enter the read-only JRS replica.", call. = FALSE)
    }
  }
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  output_dir <- normalizePath(output_dir, mustWork = TRUE)
  if (identical(normalizePath(package_dir, winslash = "/"),
                normalizePath(output_dir, winslash = "/")) ||
      startsWith(tolower(paste0(normalizePath(output_dir, winslash = "/"), "/")),
                 tolower(paste0(normalizePath(package_dir, winslash = "/"), "/")))) {
    stop("Audit output resolved inside the package source tree.", call. = FALSE)
  }

  # I7.01 Frozen regression/algorithm code, NAMESPACE and old documentation.
  frozen_path <- file.path(package_dir, "inst", "validation",
                           "I7_FROZEN_CODE_HASHES.csv")
  frozen <- utils::read.csv(frozen_path, stringsAsFactors = FALSE)
  required_cols <- c("relative_path", "md5_baseline", "sha256_baseline")
  stopifnot(all(required_cols %in% names(frozen)))
  files <- file.path(package_dir, frozen$relative_path)
  available <- file.exists(files)
  actual_md5 <- rep(NA_character_, length(files))
  actual_md5[available] <- unname(tools::md5sum(files[available]))
  frozen$exists <- available
  frozen$md5_candidate <- actual_md5
  frozen$identical_to_homologated_baseline <- available &
    !is.na(actual_md5) & actual_md5 == frozen$md5_baseline
  utils::write.csv(frozen, file.path(output_dir, "I7_01_FROZEN_HASHES.csv"),
                   row.names = FALSE)
  record("I7.01_FROZEN_CORE", all(frozen$identical_to_homologated_baseline),
         paste(sum(frozen$identical_to_homologated_baseline), nrow(frozen), sep = "/"),
         "all frozen files byte-identical")

  required_docs <- c("README.md", "NEWS.md", "DESCRIPTION", "NAMESPACE",
    "inst/validation/I7_RELEASE_BLOCKERS.md",
    "inst/validation/I7_ATTRIBUTION_AND_PROVENANCE.md",
    "inst/validation/README_I7_WORKFLOWS.md",
    "inst/validation/I7_02_SYNTHETIC_WORKFLOW.R",
    "inst/validation/I7_03_WORKFLOW_ULEZ_ESTATICA.R",
    "inst/validation/I7_FROZEN_CODE_HASHES.csv")
  record("I7.02_DOCUMENTATION", all(file.exists(file.path(package_dir, required_docs))),
         paste(sum(file.exists(file.path(package_dir, required_docs))),
               length(required_docs), sep = "/"))
  forbidden <- c("laqn_full_monthly_no2_2016_2024.csv",
                 "laqn_station_ulez_assignment.csv",
                 "analysis_panel_full_with_exposures.csv",
                 "static_W_matrices.rds", "static_results.rds",
                 "ulez_2019.gpkg", "ulez_2021.gpkg", "ulez_2023.gpkg")
  packaged_names <- basename(list.files(package_dir, recursive = TRUE))
  record("I7.02_NO_BUNDLED_ULEZ_DATA",
         !any(packaged_names %in% forbidden),
         "No external canonical JRS/ULEZ data bundled")
  workflow_paths <- file.path(package_dir, "inst", "validation",
                              c("I7_02_SYNTHETIC_WORKFLOW.R",
                                "I7_03_WORKFLOW_ULEZ_ESTATICA.R",
                                "I7_05_RELEASE_AUDIT_v01.R"))
  syntax_ok <- all(vapply(workflow_paths, function(p)
    isTRUE(tryCatch({ parse(file = p, encoding = "UTF-8"); TRUE },
                    error = function(e) FALSE)), logical(1)))
  record("I7.02_WORKFLOW_SYNTAX", syntax_ok,
         paste(sum(file.exists(workflow_paths)), length(workflow_paths), sep = "/"))

  # I7.03: Unapproved administrative metadata is independently blocking.
  metadata_blockers <- data.frame(
    field = c("software_license", "maintainer_email", "official_repository"),
    current = c(unname(desc[1L, "License"]),
                "spdid-maintainer@example.invalid", "NOT_DECLARED"),
    approval = rep("PENDING_USER_DECISION", 3L),
    stringsAsFactors = FALSE
  )
  record("I7.03_PENDING_METADATA_IS_DECLARED",
         identical(unname(desc[1L, "License"]), "GPL-3") &&
         grepl("example\\.invalid", desc[1L, "Authors@R"]) &&
         !"URL" %in% colnames(read.dcf(desc_path)),
         "License provisional; maintainer invalid; no official URL")

  # Explicit R and external dependencies, not inferred from the JRS repository.
  package_versions <- function(pkgs) {
    vapply(pkgs, function(nm) {
      if (requireNamespace(nm, quietly = TRUE))
        as.character(utils::packageVersion(nm)) else "NOT_INSTALLED"
    }, character(1))
  }
  pkgs <- c("fixest", "Matrix", "sf", "spdep", "ggplot2", "testthat",
            "rcmdcheck", "pkgload")
  env <- data.frame(package = pkgs, version = package_versions(pkgs))
  utils::write.csv(env, file.path(output_dir, "I7_05_DEPENDENCIES.csv"),
                   row.names = FALSE)
  capture.output({
    print(sessionInfo())
    if (requireNamespace("sf", quietly = TRUE)) {
      print(sf::sf_extSoftVersion())
    }
  }, file = file.path(output_dir, "I7_05_ENVIRONMENT.txt"))

  # Load exactly this source candidate, not any older installed spdid version.
  if (!requireNamespace("pkgload", quietly = TRUE)) {
    record("I7.04_CANDIDATE_LOADED", FALSE, "pkgload not installed")
  } else {
    load_error <- tryCatch({
      pkgload::load_all(package_dir, reset = TRUE)
      NULL
    }, error = function(e) conditionMessage(e))
    loaded_version <- if (is.null(load_error))
      as.character(utils::packageVersion("spdid")) else load_error
    record("I7.04_CANDIDATE_LOADED",
           is.null(load_error) && identical(loaded_version, "0.1.0.9013"),
           loaded_version, "0.1.0.9013")
  }

  if (run_tests) {
    if (!requireNamespace("testthat", quietly = TRUE)) {
      record("I7.04_TESTTHAT", FALSE, "testthat not installed")
    } else {
      test_error <- tryCatch({
        testthat::test_local(package_dir, reporter = "summary")
        NULL
      }, error = function(e) conditionMessage(e))
      record("I7.04_TESTTHAT", is.null(test_error),
             if (is.null(test_error)) "No failures reported" else test_error)
    }
  } else record("I7.04_TESTTHAT", FALSE, "NOT_RUN", "must execute")

  if (run_check) {
    if (!requireNamespace("rcmdcheck", quietly = TRUE)) {
      record("I7.04_R_CMD_CHECK", FALSE, "rcmdcheck not installed")
    } else {
      result <- tryCatch(
        rcmdcheck::rcmdcheck(path = package_dir, args = "--no-manual",
                            error_on = "never"),
        error = function(e) e)
      if (inherits(result, "error")) {
        record("I7.04_R_CMD_CHECK", FALSE, conditionMessage(result))
      } else {
        a <- c(errors = length(result$errors), warnings = length(result$warnings),
               notes = length(result$notes))
        record("I7.04_R_CMD_CHECK", all(a == 0L),
               paste(names(a), as.integer(a), collapse = "; "), "0/0/0")
      }
    }
  } else record("I7.04_R_CMD_CHECK", FALSE, "NOT_RUN", "must execute")

  # I7.04 ULEZ: optional independent *demonstration*, distinct from I6.05.
  ulez_data_dir <- Sys.getenv("SPDID_ULEZ_DATA_DIR", unset = "")
  if (run_ulez) {
    wf <- file.path(package_dir, "inst", "validation",
                    "I7_03_WORKFLOW_ULEZ_ESTATICA.R")
    v <- new.env(parent = globalenv())
    source(wf, local = v, encoding = "UTF-8")
    ulez <- tryCatch(v$spdid_i7_ulez_workflow(
      data_dir = ulez_data_dir, write_files = TRUE), error = function(e) e)
    if (inherits(ulez, "error")) {
      record("I7.04_EXTERNAL_ULEZ", FALSE, conditionMessage(ulez))
    } else {
      record("I7.04_EXTERNAL_ULEZ", isTRUE(ulez$approved),
             ulez$status, "PASS with external inputs")
    }
  } else record("I7.04_EXTERNAL_ULEZ", FALSE, "NOT_RUN", "must execute")

  # Release: need all technical checks and explicit administrative approval.
  complete <- do.call(rbind, checks)
  utils::write.csv(complete, file.path(output_dir, "I7_05_CHECKS.csv"),
                   row.names = FALSE)
  utils::write.csv(metadata_blockers,
                   file.path(output_dir, "I7_05_ADMIN_BLOCKERS.csv"),
                   row.names = FALSE)
  technical_pass <- all(complete$passed)
  public_release_allowed <- FALSE  # Always blocked until decisions are supplied.
  status <- if (technical_pass) "TECHNICAL_PASS_PUBLIC_RELEASE_BLOCKED" else
                               "TECHNICAL_REVIEW_OPEN_PUBLIC_RELEASE_BLOCKED"
  summary <- data.frame(metric = c("package_version", "checks_pass", "checks_total",
                                   "technical_pass", "public_release_allowed",
                                   "status"),
    value = as.character(c(unname(desc[1L, "Version"]), sum(complete$passed),
                           nrow(complete), technical_pass,
                           public_release_allowed, status)))
  utils::write.csv(summary, file.path(output_dir, "I7_05_SUMMARY.csv"),
                   row.names = FALSE)
  print(summary, row.names = FALSE)
  print(complete, row.names = FALSE)
  cat("\n[I7] ", status, " | ", output_dir, "\n", sep = "")
  invisible(list(status = status, technical_pass = technical_pass,
                 public_release_allowed = public_release_allowed,
                 summary = summary, checks = complete,
                 administrative_blockers = metadata_blockers,
                 output_dir = output_dir))
}
