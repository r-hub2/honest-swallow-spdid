# Gate I6.05 - reproducao estatica ULEZ pelo pacote spdid 0.1.0.9012.
# O repositorio JRS e um benchmark SOMENTE LEITURA. Nunca source() nele.
# JRS: DOI 10.1111/jors.70105. Nenhuma matriz alternativa e estimada.
# Tolerancias fixadas ANTES da leitura e das comparacoes.

options(stringsAsFactors = FALSE)
TOL <- list(exposure = 1e-12, coefficient = 1e-8, se = 1e-8,
            pvalue = 1e-8, gof = 1e-8, event_mean = 1e-10)
EXPOSURE_EPS <- 1e-10  # Codigo JRS R/00_config.R; nao e criterio de W.
EXPECTED <- list(rows = 10138L, stations = 129L, months = 108L,
                 pretrend_station_cells = c(`D0/S0` = 27L, `D0/S1` = 18L,
                                            `D1/S0` = 17L, `D1/S1` = 67L))

pacote <- "G:/Meu Drive/Trabalhos academicos/spdid"
replicacao <- "G:/Meu Drive/Trabalhos academicos/spdid_reproducao_ULEZ_JRS"
saida <- file.path(dirname(pacote), "spdid_auditorias", "I6_20261207_v01")
dir.create(saida, recursive = TRUE, showWarnings = FALSE)
stopifnot(dir.exists(pacote), dir.exists(replicacao),
          requireNamespace("pkgload", quietly = TRUE),
          requireNamespace("fixest", quietly = TRUE),
          requireNamespace("ggplot2", quietly = TRUE))
pkgload::load_all(pacote, reset = TRUE)
stopifnot(as.character(utils::packageVersion("spdid")) == "0.1.0.9012")

path_panel <- file.path(replicacao, "data/derived/analysis_panel_full_with_exposures.csv")
path_w <- file.path(replicacao, "data/derived/static_W_matrices.rds")
path_ass <- file.path(replicacao, "data/processed/london_ulez_air/laqn_station_ulez_assignment.csv")
path_static <- file.path(replicacao, "data/derived/static_results.rds")
path_code <- file.path(replicacao, "R/02_static_results.R")
path_config <- file.path(replicacao, "R/00_config.R")
path_manifest <- file.path(replicacao, "outputs/manifest.csv")
path_bench_tex <- file.path(replicacao, "outputs/tables/table_ulez_no_restricted_unrestricted.tex")
path_support_tex <- file.path(replicacao, "outputs/tables/table_ulez_support_protocol.tex")
path_diag_tex <- file.path(replicacao, "outputs/tables/table_ulez_design_diagnostics.tex")
insumos <- c(panel = path_panel, matrix_3km = path_w, assignment = path_ass,
             jrs_static = path_static, jrs_code = path_code,
             jrs_config = path_config, jrs_manifest = path_manifest,
             jrs_benchmark_table = path_bench_tex,
             jrs_support_table = path_support_tex,
             jrs_diagnostics_table = path_diag_tex)
if (!all(file.exists(insumos))) {
  stop("Arquivos canonicos ausentes: ", paste(names(insumos)[!file.exists(insumos)],
                                               collapse = ", "))
}

# Resultado incremental: nao parar antes de exportar as divergencias numericas.
checks <- list()
check <- function(id, condition, measured, limit = "identidade") {
  good <- isTRUE(condition)
  checks[[length(checks) + 1L]] <<- data.frame(
    check = id, approved = good, observed = as.character(measured),
    tolerance_or_contract = as.character(limit), stringsAsFactors = FALSE)
  invisible(good)
}
maxabs <- function(x) if (length(x)) max(abs(as.numeric(x))) else 0
fmt <- function(x, n) vapply(as.numeric(x), function(z)
  formatC(z, digits = n, format = "f"), character(1))
pct <- function(x) 100 * expm1(x)
star <- function(p) if (p < .01) "***" else if (p < .05) "**" else
                    if (p < .10) "*" else ""
norm_names <- function(x) {
  out <- tolower(gsub("[^[:alnum:]]+", "_", x))
  gsub("^_|_$", "", out)
}
read_ref_csv <- function(p) {
  x <- utils::read.csv(p, check.names = FALSE)
  names(x) <- norm_names(names(x))
  x
}
logical01 <- function(x) {
  if (is.logical(x)) return(as.integer(x))
  y <- tolower(trimws(as.character(x)))
  z <- rep(NA_integer_, length(y))
  z[y %in% c("1", "true", "t", "yes", "y", "sim")] <- 1L
  z[y %in% c("0", "false", "f", "no", "n", "nao", "n\u00e3o")] <- 0L
  z
}
key <- function(x) paste(x$code, as.character(x$month), sep = "\r")

# I6.01: inventario, separado em escopo integral, parcial e nao exigido.
manifest <- read_ref_csv(path_manifest)
stopifnot(all(c("type", "file", "path") %in% names(manifest)),
          nrow(manifest) == 24L, !anyDuplicated(manifest$file))
validated_tables <- c("table_ulez_no_restricted_unrestricted.tex",
                      "table_ulez_design_diagnostics.tex")
partial_tables <- c("table_ulez_support_protocol.tex") # Apenas 3km.
validated_figures <- c("fig_ulez_benchmark_restricted_unrestricted.png",
                       "fig_ulez_benchmark_pretrend_cells_with_D1S0.png",
                       "Figure_S1.pdf") # comparar os dados, NAO pixels.
inventory <- manifest
inventory$scope <- ifelse(inventory$file %in% validated_tables,
                          "benchmark_numerico_integral",
                   ifelse(inventory$file %in% partial_tables,
                          "somente_linha_3km",
                   ifelse(inventory$file %in% validated_figures,
                          "dados_da_figura_e_metadados",
                   ifelse(inventory$file == "table_ulez_protocol_implementation.tex",
                          "inventario_documental",
                          "fora_escopo_I6_MVP_3km"))))
inventory$original_exists <- file.exists(file.path(replicacao, inventory$path))
utils::write.csv(inventory, file.path(saida, "I6_01_INVENTARIO_JRS.csv"), row.names = FALSE)
required_inventory <- inventory$scope != "fora_escopo_I6_MVP_3km"
check("I6.01_integridade_do_manifesto", all(inventory$original_exists),
      paste(sum(inventory$original_exists), "/", nrow(inventory)))
check("I6.01_escopo_explicito", all(c(validated_tables, partial_tables,
                                     validated_figures) %in% manifest$file),
      "benchmark, suporte 3km, diagnosticos FE-only e figuras estaticas")

# Reconstituir o calendario de fontes separado da amostra do desfecho.
ref <- read_ref_csv(path_panel)
required <- c("code", "month", "d_active", "s_bench", "log_y", "no2")
stopifnot(all(required %in% names(ref)))
ref$code <- toupper(trimws(as.character(ref$code)))
ref$month <- as.Date(ref$month)
ref$d_active <- as.integer(ref$d_active)
ref$s_bench <- as.numeric(ref$s_bench)
ref$log_y <- as.numeric(ref$log_y)
stopifnot(!anyNA(ref$code), !anyNA(ref$month),
          !anyDuplicated(key(ref)))
keep <- is.finite(ref$log_y) & !is.na(ref$d_active)
dat <- ref[keep, , drop = FALSE]
dat <- dat[order(dat$code, dat$month), , drop = FALSE]
stopifnot(all(is.finite(dat$s_bench)), !anyDuplicated(key(dat)))
ids <- sort(unique(dat$code))
months <- sort(unique(dat$month))
ass <- read_ref_csv(path_ass)
stopifnot(all(c("code", "inside_ulez_2019", "inside_ulez_2021",
                "inside_ulez_2023") %in% names(ass)))
ass$code <- toupper(trimws(as.character(ass$code)))
stopifnot(!anyDuplicated(ass$code))
a <- ass[match(ids, ass$code), , drop = FALSE]
for (nm in c("inside_ulez_2019", "inside_ulez_2021", "inside_ulez_2023"))
  a[[nm]] <- logical01(a[[nm]])
stopifnot(!anyNA(a[, c("code", "inside_ulez_2019",
                         "inside_ulez_2021", "inside_ulez_2023")]))
T1 <- as.Date("2019-05-01")
T2 <- as.Date("2021-11-01")
T3 <- as.Date("2023-09-01")
Dmat <- 1L * ((outer(a$inside_ulez_2019, months >= T1, `*`) +
               outer(a$inside_ulez_2021, months >= T2, `*`) +
               outer(a$inside_ulez_2023, months >= T3, `*`)) > 0)
dimnames(Dmat) <- list(ids, as.character(months))
calendar <- data.frame(source_id = rep(ids, times = length(months)),
                       period = rep(months, each = length(ids)),
                       D = as.integer(as.vector(Dmat)))
W_list <- readRDS(path_w)
stopifnot("bench_0_3km" %in% names(W_list))
W <- W_list$bench_0_3km
stopifnot(setequal(rownames(W), ids), setequal(colnames(W), ids))
W <- W[ids, ids, drop = FALSE]
map <- spdid::exposure_map(W = W, receiver_ids = ids,
                           source_ids = ids, normalization = "none",
                           mechanism = "JRS benchmark fixed 3 km",
                           justification = "Benchmark explicit; no W selection")
base_design <- spdid::exposure_design(dat, unit = "code", time = "month",
                                      treatment = "d_active")
design <- spdid::add_exposure(base_design, map,
                              source_treatment = calendar,
                              exposure_threshold = EXPOSURE_EPS)
st <- design$exposure$states$data
stopifnot(nrow(st) == nrow(dat))
Sdiff <- maxabs(st$S - dat$s_bench)
check("I6.00_n_observacoes", nrow(dat) == EXPECTED$rows, nrow(dat), EXPECTED$rows)
check("I6.00_n_estacoes", length(ids) == EXPECTED$stations,
      length(ids), EXPECTED$stations)
check("I6.00_n_meses", length(months) == EXPECTED$months,
      length(months), EXPECTED$months)
check("I6.00_exposicao_JRS", Sdiff <= TOL$exposure, Sdiff, TOL$exposure)
check("I6.00_tratamento_JRS", all(st$D == dat$d_active),
      sum(st$D != dat$d_active), 0)

# I6.02: three explicit static models, inference and complete GOF.
canonical <- readRDS(path_static)
stopifnot(is.list(canonical), is.list(canonical$benchmark_models),
          all(c("no_exposure", "restricted", "unrestricted") %in%
                names(canonical$benchmark_models)),
          is.data.frame(canonical$panel), is.data.frame(canonical$event_means))
jrs_panel <- as.data.frame(canonical$panel)
names(jrs_panel) <- norm_names(names(jrs_panel))
jrs_panel$code <- toupper(trimws(as.character(jrs_panel$code)))
jrs_panel$month <- as.Date(jrs_panel$month)
jrs_panel <- jrs_panel[order(jrs_panel$code, jrs_panel$month), , drop = FALSE]
check("I6.02_amostra_JRS", identical(key(dat), key(jrs_panel)),
      paste(nrow(dat), nrow(jrs_panel), sep = "/"))

models <- c("no_exposure", "restricted", "unrestricted")
fits <- stats::setNames(lapply(models, function(m) {
  x <- spdid::estimate_exposure(design, outcome = "log_y", model = m,
                                fixed_effects = c("code", "month"))
  spdid::exposure_inference(x, cluster = "code", ci_method = "jrs_1.96")
}), models)
terms_jrs <- list(no_exposure = c(D = "d_active"),
                  restricted = c(D = "d_active", S = "s_bench"),
                  unrestricted = c(D = "d_active", DS = "ds_bench", US = "us_bench"))
coef_data <- list()
gof_data <- list()
for (m in models) {
  fit <- fits[[m]]
  orig <- canonical$benchmark_models[[m]]
  mapping <- terms_jrs[[m]]
  tab <- fit$inference$coefficients
  tab <- tab[match(names(mapping), tab$term), , drop = FALSE]
  stopifnot(!anyNA(tab$term))
  ct <- as.matrix(fixest::coeftable(orig))
  bb <- stats::coef(orig)
  row <- data.frame(model = m, term = names(mapping),
                    estimate = tab$estimate,
                    estimate_reference = as.numeric(bb[unname(mapping)]),
                    se = tab$std_error,
                    se_reference = as.numeric(ct[unname(mapping), 2L]),
                    p = tab$p_value,
                    p_reference = as.numeric(ct[unname(mapping), 4L]))
  row$effect_pct <- pct(row$estimate)
  row$se_delta_pct <- 100 * exp(row$estimate) * row$se
  row$low_pct <- pct(row$estimate - 1.96 * row$se)
  row$high_pct <- pct(row$estimate + 1.96 * row$se)
  row$cell <- paste0(fmt(row$effect_pct, 2L),
                     vapply(row$p, star, character(1)), " (",
                     fmt(row$se_delta_pct, 2L), ")")
  coef_data[[m]] <- row
  gof_data[[m]] <- data.frame(model = m,
     n_pkg = fit$estimation$nobs, n_jrs = stats::nobs(orig),
     sample_match = identical(paste(fit$estimation$sample_keys$unit_id,
                                    fit$estimation$sample_keys$period, sep = "\r"), key(dat)),
     bic_pkg = as.numeric(stats::BIC(fit$estimation$model_object)),
     bic_jrs = as.numeric(stats::BIC(orig)),
     wr2_pkg = as.numeric(fixest::fitstat(fit$estimation$model_object, "wr2")),
     wr2_jrs = as.numeric(fixest::fitstat(orig, "wr2")))
}
coef_data <- do.call(rbind, coef_data)
gof_data <- do.call(rbind, gof_data)
rownames(coef_data) <- NULL
rownames(gof_data) <- NULL
coef_err <- max(maxabs(coef_data$estimate - coef_data$estimate_reference),
                maxabs(coef_data$se - coef_data$se_reference),
                maxabs(coef_data$p - coef_data$p_reference))
gof_err <- max(maxabs(gof_data$bic_pkg - gof_data$bic_jrs),
               maxabs(gof_data$wr2_pkg - gof_data$wr2_jrs))
check("I6.02_coef_SE_p_JRS", coef_err <= TOL$coefficient,
      coef_err, TOL$coefficient)
check("I6.02_gof_JRS", gof_err <= TOL$gof, gof_err, TOL$gof)
check("I6.02_3_amostras", all(gof_data$sample_match) &&
      all(gof_data$n_pkg == gof_data$n_jrs) &&
      all(gof_data$n_pkg == EXPECTED$rows),
      paste(gof_data$n_pkg, collapse = ","))

wald <- spdid::exposure_tests(fits$unrestricted)$inference$tests$equal_exposure_slopes
j <- canonical$benchmark_models$unrestricted
bj <- stats::coef(j)
Vj <- stats::vcov(j)
wald_ref <- unname(bj["ds_bench"] - bj["us_bench"])
wald_se <- sqrt(unname(Vj["ds_bench", "ds_bench"] + Vj["us_bench", "us_bench"] -
                        2 * Vj["ds_bench", "us_bench"]))
wald_p <- 2 * stats::pt(abs(wald_ref / wald_se), df = length(ids) - 1L,
                         lower.tail = FALSE)
wald_max <- max(abs(wald$contrast - wald_ref),
                abs(wald$std_error - wald_se),
                abs(wald$p_value - wald_p))
check("I6.02_wald_JRS", wald_max <= TOL$pvalue, wald_max, TOL$pvalue)

# Exact reconciliation against PRINTED canonical benchmark table.
cell <- function(m, term) {
  z <- coef_data[coef_data$model == m & coef_data$term == term, "cell"]
  stopifnot(length(z) == 1L)
  z
}
bic <- function(m) gof_data$bic_pkg[match(m, gof_data$model)]
wr2 <- function(m) gof_data$wr2_pkg[match(m, gof_data$model)]
tex <- trimws(readLines(path_bench_tex, warn = FALSE, encoding = "UTF-8"))
expected_rows <- c(
  paste0("$\\beta^d D_{it}$ & ", cell("no_exposure", "D"), " & ",
         cell("restricted", "D"), " & ", cell("unrestricted", "D"), " \\\\"),
  paste0("$\\beta^r S_{it}$ &  & ", cell("restricted", "S"), " &  \\\\"),
  paste0("$\\beta^t D_{it}S_{it}$ &  &  & ", cell("unrestricted", "DS"), " \\\\"),
  paste0("$\\beta^u(1-D_{it})S_{it}$ &  &  & ", cell("unrestricted", "US"), " \\\\"),
  paste0("Observations & ", paste(gof_data$n_pkg, collapse = " & "), " \\\\"),
  paste0("Within $R^2$ & ", paste(fmt(gof_data$wr2_pkg, 3), collapse = " & "), " \\\\"),
  paste0("BIC & ", paste(fmt(gof_data$bic_pkg, 1), collapse = " & "), " \\\\"),
  paste0("$H_0:\\beta^t=\\beta^u$ p-value &  &  & ", fmt(wald$p_value, 3), " \\\\"),
  paste0("$\\Delta$BIC: restricted $-$ unrestricted &  & ",
         fmt(bic("restricted") - bic("unrestricted"), 1), " &  \\\\"
  ))
tex_matches <- expected_rows %in% tex
utils::write.csv(data.frame(expected_row = expected_rows,
                             found_canonical = tex_matches),
                 file.path(saida, "I6_02_AUDITORIA_TEX.csv"), row.names = FALSE)
check("I6.02_tabela_publicada", all(tex_matches),
      paste(sum(tex_matches), "/", length(tex_matches)))
check("I6.02_efeitos_fixos_impressos",
      all(c("Station FE & Yes & Yes & Yes \\\\",
            "Month FE & Yes & Yes & Yes \\\\") %in% tex),
      "station FE + month FE in 3 models")

# I6.03: descriptive support, FE-only display, FULL FWL kept distinct.
support <- spdid::diagnose_support(design, level = "raw")
raw <- support$raw$by_state
support_counts <- stats::setNames(raw$observations, raw$state)
stopifnot(all(c("00", "01", "10", "11") %in% names(support_counts)))
jrs_support_row <- canonical$support[
    canonical$support$matrix_name == "bench_0_3km", , drop = FALSE]
stopifnot(nrow(jrs_support_row) == 1L)
ref_counts <- unlist(jrs_support_row[1, c("d0_s0", "d0_s1", "d1_s0", "d1_s1")],
                     use.names = FALSE)
count_diff <- maxabs(unname(support_counts[c("00", "01", "10", "11")]) -
                     as.numeric(ref_counts))
check("I6.03_suporte_3km", count_diff == 0, count_diff, 0)
line_support <- trimws(readLines(path_support_tex, warn = FALSE))
expected_support_line <- paste0("Threshold 0--3 km & ",
  paste(as.integer(support_counts[c("00", "01", "10", "11")]),
        collapse = " & "), " \\\\")
check("I6.03_linha_suporte_publicada", expected_support_line %in% line_support,
      expected_support_line)

# Important: JRS table uses FE-ONLY residuals before correlations/VIF.
# FWL support from I3 is a DIFFERENT projection conditioning on all regressors.
rdata <- data.frame(code = dat$code, month = dat$month,
                    D = as.numeric(st$D),
                    DS = as.numeric(st$D * st$S),
                    US = as.numeric((1 - st$D) * st$S))
resid_FE <- lapply(c("D", "DS", "US"), function(nm) {
  eq <- stats::as.formula(paste0(nm, " ~ 1 | code + month"))
  as.numeric(stats::residuals(fixest::feols(eq, data = rdata,
                                           warn = FALSE, notes = FALSE)))
})
names(resid_FE) <- c("D", "DS", "US")
Rfe <- as.data.frame(resid_FE)
corr <- c(stats::cor(Rfe$D, Rfe$DS), stats::cor(Rfe$D, Rfe$US),
          stats::cor(Rfe$DS, Rfe$US))
vif <- c(1 / (1 - summary(stats::lm(D ~ DS + US, data = Rfe))$r.squared),
         1 / (1 - summary(stats::lm(DS ~ D + US, data = Rfe))$r.squared),
         1 / (1 - summary(stats::lm(US ~ D + DS, data = Rfe))$r.squared))
diag_tex <- trimws(readLines(path_diag_tex, warn = FALSE))
extract_field <- function(lines, token) {
  sel <- lines[grepl(token, lines, fixed = TRUE)]
  as.character(vapply(strsplit(sel, " & ", fixed = TRUE),
                      function(x) if(length(x)>=2) x[2] else NA_character_,
                      character(1)))
}
pub_corr <- extract_field(diag_tex, "\\mathrm{corr}")
pub_vif <- extract_field(diag_tex, "\\mathrm{VIF}")
check("I6.03_corr_FE_only_publicada", length(pub_corr) == 3L &&
       identical(unname(fmt(corr, 3)), pub_corr),
      paste(fmt(corr, 3), collapse = ","),
      paste(pub_corr, collapse = ","))
check("I6.03_vif_FE_only_publicada", length(pub_vif) == 3L &&
       identical(unname(fmt(vif, 2)), pub_vif),
      paste(fmt(vif, 2), collapse = ","),
      paste(pub_vif, collapse = ","))
utils::write.csv(data.frame(term = c("D", "DS", "US"),
                             VIF_FE_only = vif),
                 file.path(saida, "I6_03_VIF_FE_ONLY.csv"), row.names = FALSE)
utils::write.csv(data.frame(pair = c("D_DS", "D_US", "DS_US"),
                             correlation_FE_only = corr),
                 file.path(saida, "I6_03_CORR_FE_ONLY.csv"), row.names = FALSE)
# This is for reporting only, I3 independently validated identifying support.
full_fwl <- spdid::diagnose_support(design, level = "effective",
             specification = list(model = "unrestricted",
                    fixed_effects = c("code", "month"), outcome = "log_y"))
utils::write.csv(full_fwl$effective$summary,
                 file.path(saida, "I6_03_SUPORTE_FWL_COMPLETO_NEFF.csv"),
                 row.names = FALSE)
check("I6.03_FWL_completo_identificado",
      nrow(full_fwl$effective$summary) == 3L &&
      all(full_fwl$effective$summary$identified),
      paste(signif(full_fwl$effective$summary$N_eff, 6), collapse = ","))

# I6.04: Station-to-future-cell classification and pretrend figure DATA.
# Classification is fixed by first observed D>0 or E>0; not a current cell.
station_ids <- split(seq_len(nrow(dat)), dat$code)
station_cells <- vapply(station_ids, function(ii) {
  active <- which(st$D[ii] == 1L | st$E[ii] == 1L)
  if (!length(active)) return("D0/S0")
  first <- ii[active[1]]
  paste0("D", st$D[first], "/S", st$E[first])
}, character(1))
counts_stations <- table(factor(station_cells, levels = names(EXPECTED$pretrend_station_cells)))
check("I6.04_celulas_futuras_estacoes",
      identical(as.integer(counts_stations),
                as.integer(EXPECTED$pretrend_station_cells)),
      paste(as.integer(counts_stations), collapse = ","),
      paste(EXPECTED$pretrend_station_cells, collapse = ","))

pm <- dat[dat$month >= as.Date("2016-01-01") &
          dat$month <= as.Date("2020-03-01"), , drop = FALSE]
pm$cell <- unname(station_cells[pm$code])
pm$event_month <- (as.integer(format(pm$month, "%Y")) - 2019L) * 12L +
                  (as.integer(format(pm$month, "%m")) - 4L)
pm <- pm[pm$event_month >= -36L & pm$event_month <= 11L, , drop = FALSE]
event <- stats::aggregate(log_y ~ event_month + month + cell,
                          data = pm, FUN = mean)
event_n <- stats::aggregate(log_y ~ event_month + month + cell,
                            data = pm, FUN = length)
event$n <- event_n$log_y
names(event)[names(event) == "log_y"] <- "mean_log_no2"
event <- event[order(event$event_month, event$cell), , drop = FALSE]
canon_event <- as.data.frame(canonical$event_means)
canon_event$month <- as.Date(canon_event$month)
event$cell <- as.character(event$cell)
canon_event$cell <- as.character(canon_event$cell)
event_key <- function(x) paste(x$event_month, x$month, x$cell, sep = "|")
ord <- match(event_key(event), event_key(canon_event))
event_keys_match <- !anyNA(ord) && nrow(event) == nrow(canon_event) &&
                    !anyDuplicated(event_key(event)) &&
                    !anyDuplicated(event_key(canon_event))
event_diff <- if (event_keys_match)
  maxabs(event$mean_log_no2 - canon_event$mean_log_no2[ord]) else Inf
n_mismatch <- if (event_keys_match)
  sum(event$n != canon_event$n[ord]) else NA_integer_
check("I6.04_painel_medias_evento_chaves", event_keys_match,
      paste(nrow(event), nrow(canon_event), sep = "/"))
check("I6.04_painel_medias_evento_valores",
      event_diff <= TOL$event_mean, event_diff, TOL$event_mean)
check("I6.04_painel_medias_evento_n", isTRUE(n_mismatch == 0L),
      n_mismatch, 0)
utils::write.csv(data.frame(code = names(station_cells), future_cell = station_cells),
                 file.path(saida, "I6_04_CELULAS_FUTURAS_ESTACOES.csv"), row.names = FALSE)
utils::write.csv(event, file.path(saida, "I6_04_DADOS_FIG_PRETRENDS.csv"), row.names = FALSE)

# Graphics are NEW independent renderings: audit is numerical/source-data,
# not pixel equality (fonts, devices, backends and antialiasing can differ).
bench_plot <- coef_data[
   (coef_data$model == "restricted" & coef_data$term == "S") |
   (coef_data$model == "unrestricted" & coef_data$term %in% c("DS", "US")), ]
bench_plot$parameter <- ifelse(bench_plot$model == "restricted",
                               "Restricted: beta_r",
                        ifelse(bench_plot$term == "DS", "Unrestricted: beta_t",
                               "Unrestricted: beta_u"))
bench_plot$parameter <- factor(bench_plot$parameter,
 levels = c("Restricted: beta_r", "Unrestricted: beta_t", "Unrestricted: beta_u"))
utils::write.csv(bench_plot, file.path(saida, "I6_04_DADOS_FIG_BENCHMARK.csv"),
                 row.names = FALSE)

p1 <- ggplot2::ggplot(bench_plot, ggplot2::aes(x = effect_pct, y = parameter)) +
 ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
 ggplot2::geom_errorbar(ggplot2::aes(xmin = low_pct, xmax = high_pct),
                        orientation = "y", width = .15) +
 ggplot2::geom_point() + ggplot2::theme_minimal(base_size = 11) +
 ggplot2::labs(x = "Effect, percent", y = NULL,
  title = "Benchmark: restricted and unrestricted exposure",
  subtitle = "Fixed, binary 0-3 km threshold")
ggplot2::ggsave(file.path(saida, "I6_04_FIG_BENCHMARK_SPDID.png"),
                p1, width = 7.5, height = 3.8, dpi = 300, bg = "white")

labels <- c(`D0/S0` = "D0/S0: untreated, unexposed",
            `D0/S1` = "D0/S1: untreated, exposed",
            `D1/S0` = "D1/S0: treated, unexposed",
            `D1/S1` = "D1/S1: treated, exposed")
event$cell_label <- factor(unname(labels[event$cell]), levels = unname(labels))
p2 <- ggplot2::ggplot(event,
  ggplot2::aes(x = event_month, y = mean_log_no2,
               group = cell_label, linetype = cell_label, shape = cell_label)) +
 ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
 ggplot2::geom_line(linewidth = .55) + ggplot2::geom_point(size = 1.7) +
 ggplot2::labs(x = "Months relative to central ULEZ start", y = "Mean log(NO2)",
               linetype = "Future cell", shape = "Future cell") +
 ggplot2::theme_minimal(base_size = 11) +
 ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave(file.path(saida, "I6_04_FIG_PRETRENDS_SPDID.png"),
                p2, width = 14.17, height = 8.66, dpi = 300, bg = "white")
p3 <- ggplot2::ggplot(event, ggplot2::aes(x = event_month,
    y = mean_log_no2, group = cell_label)) +
 ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
 ggplot2::geom_line(linewidth = .55) + ggplot2::geom_point(size = 1.4) +
 ggplot2::facet_wrap(~cell_label, scales = "free_y", ncol = 2) +
 ggplot2::labs(x = "Months relative to central ULEZ start", y = "Mean log(NO2)") +
 ggplot2::theme_minimal(base_size = 11)
ggplot2::ggsave(file.path(saida, "I6_04_FIG_PRETRENDS_SUPLEMENTAR_SPDID.pdf"),
                p3, width = 6.292, height = 4.722)

# Compact independently generated results table (numeric CSV is primary).
lookup <- function(m, t) {
  rr <- coef_data[coef_data$model == m & coef_data$term == t, , drop = FALSE]
  if (nrow(rr) == 0L) return("")
  rr$cell[1]
}
model_table <- data.frame(
  component = c("D", "S (restricted)", "DS", "US", "N", "Within R2", "BIC"),
  no_exposure = c(lookup("no_exposure", "D"), "", "", "",
                  gof_data$n_pkg[1], fmt(wr2("no_exposure"), 3), fmt(bic("no_exposure"), 1)),
  restricted = c(lookup("restricted", "D"), lookup("restricted", "S"), "", "",
                 gof_data$n_pkg[2], fmt(wr2("restricted"), 3), fmt(bic("restricted"), 1)),
  unrestricted = c(lookup("unrestricted", "D"), "", lookup("unrestricted", "DS"),
                   lookup("unrestricted", "US"), gof_data$n_pkg[3],
                   fmt(wr2("unrestricted"), 3), fmt(bic("unrestricted"), 1)))
utils::write.csv(model_table,
                 file.path(saida, "I6_02_TABELA_TRES_MODELOS_SPDID.csv"),
                 row.names = FALSE)
utils::write.csv(coef_data, file.path(saida, "I6_02_COEFICIENTES_ESCALAS.csv"), row.names = FALSE)
utils::write.csv(gof_data, file.path(saida, "I6_02_AJUSTE_MODELOS.csv"), row.names = FALSE)
utils::write.csv(data.frame(state = names(support_counts),
                            station_months = unname(support_counts)),
                 file.path(saida, "I6_03_SUPORTE_3KM.csv"), row.names = FALSE)

# I6.05: preservation of reproducible evidence, tolerances, provenance.
final_checks <- do.call(rbind, checks)
utils::write.csv(final_checks, file.path(saida, "I6_05_CHECKS.csv"), row.names = FALSE)
utils::write.csv(data.frame(file = names(insumos), path = unname(insumos),
                             md5 = unname(tools::md5sum(insumos))),
                 file.path(saida, "I6_05_PROVENIENCIA_MD5.csv"), row.names = FALSE)
utils::write.csv(data.frame(tolerance = names(TOL), value = unlist(TOL)),
                 file.path(saida, "I6_05_TOLERANCIAS.csv"), row.names = FALSE)
capture.output(sessionInfo(), file = file.path(saida, "I6_05_AMBIENTE_R.txt"))
all_pass <- all(final_checks$approved)
summary <- data.frame(metric = c("spdid_version", "checks_pass", "checks_total",
                                 "models", "observations", "stations", "months",
                                 "max_diff_S", "max_diff_coef_SE_p", "max_diff_GOF",
                                 "max_diff_event_means", "approved"),
  value = as.character(c(as.character(utils::packageVersion("spdid")),
       sum(final_checks$approved), nrow(final_checks), length(models),
       nrow(dat), length(ids), length(months), Sdiff, coef_err, gof_err,
       event_diff, all_pass)))
utils::write.csv(summary, file.path(saida, "I6_05_MANIFESTO.csv"), row.names = FALSE)
print(summary, row.names = FALSE)
print(final_checks, row.names = FALSE)
cat("\n[I6] ", if (all_pass) "APROVADO" else "DIVERGENTE",
    " | resultados em ", saida, "\n", sep = "")
if (!all_pass) stop("I6 nao homologado: confira I6_05_CHECKS.csv e artefatos.")
