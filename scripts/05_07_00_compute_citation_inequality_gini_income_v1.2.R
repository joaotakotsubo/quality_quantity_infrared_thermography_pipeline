#!/usr/bin/env Rscript
############################################################
# 05_07_00_compute_citation_inequality_gini_income_v1.3.3.3.R
#
# Objetivo:
#   Medir desigualdade (Gini/Lorenz) da distribuição de citações em nível país,
#   estratificada por World Bank income groups (4 níveis e bloco binário), com
#   full e fractional counting, para 1980–2025.
#
# Melhorias v1.3.3.3 (qualidade de dados e auditabilidade):
#   (1) Diagnóstico ampliado de papers sem país:
#       - TableS55 (papers sem país na janela) mantida
#       - Novos WARN/FAIL: share_papers_sem_pais e share_citacoes_sem_pais (params.yml)
#   (2) Income mapping robusto:
#       - Aceita income_group_4/income_bloc_2 OU income_code/income_label com derivação
#       - Second-pass join por ISO3 (se disponível em ambos)
#   (3) Diagnóstico ampliado de income UNKNOWN:
#       - TableS56_income_unknown_countries_gini.csv (lista e massa de TC)
#       - Reporta n e shares (países e citações) no checks
#   (4) Hard checks adicionais:
#       - citations_harmonized < 0 => hard fail
#       - Lorenz totals vs group totals (consistência)
#
# Inputs:
#   - 01_config/params.yml
#   - 02_intermediate/article_citations_primary_field.csv
#   - 02_intermediate/paper_country_long.csv
#   - 00_raw/worldbank/country_income_clean.csv (ou params: income.file_path)
#
# Outputs:
#   (02_intermediate)
#     - country_citations_full_fractional_for_gini.csv
#     - TableS49_income_mapping_diagnostics_gini.csv
#     - TableS50_missing_citations_diagnostics_gini.csv
#     - TableS53_temporal_window_diagnostics_gini.csv
#     - TableS54_zero_citation_countries_diagnostics_gini.csv
#     - TableS55_papers_without_countries_in_window_gini.csv
#     - TableS56_income_unknown_countries_gini.csv
#
#   (03_outputs/tables)
#     - TableS44_gini_citations_by_income_group4_full.csv
#     - TableS45_gini_citations_by_income_group4_fractional.csv
#     - TableS46_lorenz_points_income_group4_full.csv
#     - TableS47_lorenz_points_income_group4_fractional.csv
#     - TableS48_gini_global_full_fractional.csv
#     - TableS51_gini_citations_by_income_bloc2_full.csv
#     - TableS52_gini_citations_by_income_bloc2_fractional.csv
#
#   (03_outputs/figures)
#     - Figure7_lorenz_citations_income_group4_full.png (+ caption)
#     - FigureS3_lorenz_citations_income_group4_fractional.png (+ caption)
#
# Auditoria:
#   - 04_audit/logs/<script_id>.log
#   - 04_audit/reports/<script_id>_checks.txt
#   - 04_audit/hashes/hashes_sha256.csv (ATUALIZADO conforme instrução do chat)
#     * schema mínimo: file, sha256, computed_at
#     * compat legacy: filepath_relativo -> file
#     * preserva colunas extras existentes no ledger
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Dependências
# ----------------------------
install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) install.packages(missing, dependencies = TRUE)
}
install_if_missing(c("fs","yaml","readr","dplyr","stringr","tibble","digest","ggplot2"))

suppressPackageStartupMessages({
  library(fs); library(yaml); library(readr)
  library(dplyr); library(stringr); library(tibble); library(digest)
  library(ggplot2)
})

# ----------------------------
# 1) Projeto + paths
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = "")
if (!nzchar(project_root)) project_root <- getwd()
project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)

script_id <- "05_07_00_compute_citation_inequality_gini_income_v1.3.3.3"
run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")

paths <- list(
  params_yml = file.path(project_root, "01_config", "params.yml"),
  in_cit     = file.path(project_root, "02_intermediate", "article_citations_primary_field.csv"),
  in_pc      = file.path(project_root, "02_intermediate", "paper_country_long.csv"),
  in_income_default = file.path(project_root, "00_raw", "worldbank", "country_income_clean.csv"),
  
  out_country_tc = file.path(project_root, "02_intermediate", "country_citations_full_fractional_for_gini.csv"),
  out_map_diag   = file.path(project_root, "02_intermediate", "TableS49_income_mapping_diagnostics_gini.csv"),
  out_miss_cit   = file.path(project_root, "02_intermediate", "TableS50_missing_citations_diagnostics_gini.csv"),
  out_time_diag  = file.path(project_root, "02_intermediate", "TableS53_temporal_window_diagnostics_gini.csv"),
  out_zero_diag  = file.path(project_root, "02_intermediate", "TableS54_zero_citation_countries_diagnostics_gini.csv"),
  out_no_country = file.path(project_root, "02_intermediate", "TableS55_papers_without_countries_in_window_gini.csv"),
  out_unknown_income = file.path(project_root, "02_intermediate", "TableS56_income_unknown_countries_gini.csv"),
  
  out_gini_g4_full = file.path(project_root, "03_outputs", "tables", "TableS44_gini_citations_by_income_group4_full.csv"),
  out_gini_g4_frac = file.path(project_root, "03_outputs", "tables", "TableS45_gini_citations_by_income_group4_fractional.csv"),
  out_lorenz_full  = file.path(project_root, "03_outputs", "tables", "TableS46_lorenz_points_income_group4_full.csv"),
  out_lorenz_frac  = file.path(project_root, "03_outputs", "tables", "TableS47_lorenz_points_income_group4_fractional.csv"),
  out_gini_global  = file.path(project_root, "03_outputs", "tables", "TableS48_gini_global_full_fractional.csv"),
  out_gini_b2_full = file.path(project_root, "03_outputs", "tables", "TableS51_gini_citations_by_income_bloc2_full.csv"),
  out_gini_b2_frac = file.path(project_root, "03_outputs", "tables", "TableS52_gini_citations_by_income_bloc2_fractional.csv"),
  
  fig_full     = file.path(project_root, "03_outputs", "figures", "Figure7_lorenz_citations_income_group4_full.png"),
  fig_full_cap = file.path(project_root, "03_outputs", "figures", "Figure7_lorenz_citations_income_group4_full_caption.txt"),
  fig_frac     = file.path(project_root, "03_outputs", "figures", "FigureS3_lorenz_citations_income_group4_fractional.png"),
  fig_frac_cap = file.path(project_root, "03_outputs", "figures", "FigureS3_lorenz_citations_income_group4_fractional_caption.txt"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  hashes_file   = file.path(project_root, "04_audit", "hashes", "hashes_sha256.csv"),
  
  log_file    = file.path(project_root, "04_audit", "logs", paste0(script_id, ".log")),
  checks_file = file.path(project_root, "04_audit", "reports", paste0(script_id, "_checks.txt"))
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(file.path(project_root, "02_intermediate"))
ensure_dir(file.path(project_root, "03_outputs", "tables"))
ensure_dir(file.path(project_root, "03_outputs", "figures"))
ensure_dir(paths$audit_logs); ensure_dir(paths$audit_reports); ensure_dir(paths$audit_hashes)

writeLines(character(), paths$log_file, useBytes = TRUE)
writeLines(character(), paths$checks_file, useBytes = TRUE)

log_msg <- function(...) {
  msg <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "][", run_id, "] ", paste0(..., collapse = ""))
  cat(msg, "\n")
  cat(msg, "\n", file = paths$log_file, append = TRUE)
}
stop_logged <- function(message) { log_msg("CRITICAL FAIL: ", message); stop(message, call. = FALSE) }
assert_true <- function(cond, msg) if (!isTRUE(cond)) stop_logged(msg)

write_report_section <- function(title, lines) {
  hdr <- c("",
           paste0("==== ", title, " ===="),
           paste0("Timestamp: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
           paste0("RunID: ", run_id))
  cat(paste0(hdr, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
  cat(paste0(lines, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
}

# ----------------------------
# 2) Hash registry (CONFORME INSTRUÇÃO DO CHAT)
#   - schema mínimo: file, sha256, computed_at
#   - compat: filepath_relativo -> file
#   - leitura robusta: tudo como character
#   - preserva colunas extras existentes
# ----------------------------
sha256_file <- function(p) digest(file = p, algo = "sha256", serialize = FALSE)

normalize_rel <- function(files, project_root) {
  files <- unique(files[file.exists(files)])
  if (length(files) == 0) return(character(0))
  files_abs <- normalizePath(files, winslash = "/", mustWork = TRUE)
  root_abs  <- normalizePath(project_root, winslash = "/", mustWork = TRUE)
  rel <- fs::path_rel(files_abs, start = root_abs)
  rel <- gsub("\\\\", "/", rel)
  rel
}

read_hash_ledger <- function(hash_csv) {
  if (!file.exists(hash_csv)) return(NULL)
  readr::read_csv(
    hash_csv,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
}

coerce_ledger_min_schema <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(df)
  
  # compat: filepath_relativo -> file
  if (!("file" %in% names(df)) && ("filepath_relativo" %in% names(df))) {
    df$file <- df$filepath_relativo
  }
  
  # garante colunas mínimas
  if (!("file" %in% names(df))) df$file <- NA_character_
  if (!("sha256" %in% names(df))) df$sha256 <- NA_character_
  if (!("computed_at" %in% names(df))) df$computed_at <- NA_character_
  
  df$file <- gsub("\\\\", "/", as.character(df$file))
  df$sha256 <- as.character(df$sha256)
  df$computed_at <- as.character(df$computed_at)
  
  df
}

add_missing_cols <- function(df, cols, fill = NA_character_) {
  for (cn in cols) if (!(cn %in% names(df))) df[[cn]] <- fill
  df
}

update_hashes <- function(files, hash_csv, project_root) {
  files <- unique(files[file.exists(files)])
  if (length(files) == 0) stop_logged("update_hashes: nenhum arquivo existente para hashear.")
  
  files_abs <- normalizePath(files, winslash = "/", mustWork = TRUE)
  rel <- normalize_rel(files_abs, project_root)
  
  df_new <- tibble::tibble(
    file = as.character(rel),
    sha256 = vapply(files_abs, sha256_file, character(1)),
    computed_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  ) %>% dplyr::arrange(file)
  
  df_old_raw <- read_hash_ledger(hash_csv)
  
  # se não existe ledger ainda, cria com schema mínimo
  if (is.null(df_old_raw) || nrow(df_old_raw) == 0) {
    readr::write_csv(df_new, hash_csv)
    assert_true(file.exists(hash_csv), "Falha ao criar hashes_sha256.csv.")
    return(invisible(df_new))
  }
  
  df_old_min <- coerce_ledger_min_schema(df_old_raw)
  
  req <- c("file", "sha256", "computed_at")
  extra_cols <- setdiff(names(df_old_raw), req)
  
  if (length(extra_cols) > 0) {
    df_new_ext <- add_missing_cols(df_new, extra_cols, fill = NA_character_) %>%
      dplyr::select(dplyr::all_of(c(req, extra_cols)))
    
    df_old_ext <- df_old_raw
    if (!("file" %in% names(df_old_ext)) && ("filepath_relativo" %in% names(df_old_ext))) {
      df_old_ext$file <- df_old_ext$filepath_relativo
    }
    df_old_ext <- add_missing_cols(df_old_ext, c("sha256", "computed_at"), fill = NA_character_)
    df_old_ext$file <- gsub("\\\\", "/", as.character(df_old_ext$file))
    df_old_ext$sha256 <- as.character(df_old_ext$sha256)
    df_old_ext$computed_at <- as.character(df_old_ext$computed_at)
    
    # remove entradas antigas dos mesmos arquivos e adiciona as novas
    df_out <- df_old_ext %>%
      dplyr::filter(!(file %in% df_new$file)) %>%
      dplyr::bind_rows(df_new_ext) %>%
      dplyr::arrange(file, computed_at)
  } else {
    df_out <- df_old_min %>%
      dplyr::select(dplyr::all_of(req)) %>%
      dplyr::filter(!(file %in% df_new$file)) %>%
      dplyr::bind_rows(df_new) %>%
      dplyr::arrange(file, computed_at)
  }
  
  # mantém o último registro por file
  df_out <- df_out[!duplicated(df_out$file, fromLast = TRUE), ]
  
  readr::write_csv(df_out, hash_csv)
  assert_true(file.exists(hash_csv), "Falha ao atualizar hashes_sha256.csv.")
  invisible(df_out)
}

# ----------------------------
# 3) Params
# ----------------------------
get_param <- function(x, dotted_key, default = NULL) {
  parts <- strsplit(dotted_key, "\\.", fixed = FALSE)[[1]]
  cur <- x
  for (p in parts) {
    if (is.list(cur) && !is.null(cur[[p]])) cur <- cur[[p]] else return(default)
  }
  cur
}

log_msg("Script: ", script_id)
log_msg("Project root: ", project_root)

assert_true(fs::file_exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
params <- yaml::read_yaml(paths$params_yml)

eps <- suppressWarnings(as.numeric(get_param(params, "numerics.eps", default = 1e-10)))
if (!is.finite(eps) || eps <= 0) eps <- 1e-10

# thresholds (WARN/FAIL) — opcionais
no_country_warn <- suppressWarnings(as.numeric(get_param(params, "inequality.no_country_papers_warn_threshold", default = NA)))
no_country_fail <- suppressWarnings(as.numeric(get_param(params, "inequality.no_country_papers_fail_threshold", default = NA)))

no_country_cit_warn <- suppressWarnings(as.numeric(get_param(params, "inequality.no_country_citations_warn_threshold", default = NA)))
no_country_cit_fail <- suppressWarnings(as.numeric(get_param(params, "inequality.no_country_citations_fail_threshold", default = NA)))

unknown_income_warn <- suppressWarnings(as.numeric(get_param(params, "inequality.unknown_income_country_share_warn_threshold", default = NA)))
unknown_income_fail <- suppressWarnings(as.numeric(get_param(params, "inequality.unknown_income_country_share_fail_threshold", default = NA)))
unknown_income_cit_warn <- suppressWarnings(as.numeric(get_param(params, "inequality.unknown_income_citations_share_warn_threshold", default = NA)))
unknown_income_cit_fail <- suppressWarnings(as.numeric(get_param(params, "inequality.unknown_income_citations_share_fail_threshold", default = NA)))

# income path (aceita absoluto/relativo)
income_path_param <- get_param(params, "income.file_path", default = NULL)
if (is.null(income_path_param) || !nzchar(income_path_param)) {
  income_path <- paths$in_income_default
} else {
  # se for absoluto, usa direto; se for relativo, resolve no root
  if (fs::path_is_absolute(income_path_param)) {
    income_path <- income_path_param
  } else {
    income_path <- file.path(project_root, income_path_param)
  }
}
assert_true(fs::file_exists(income_path), paste0("Income mapping não encontrado: ", income_path))

assert_true(fs::file_exists(paths$in_cit), paste0("Input não encontrado: ", paths$in_cit))
assert_true(fs::file_exists(paths$in_pc),  paste0("Input não encontrado: ", paths$in_pc))

write_report_section("INPUTS", c(
  paste0("article_citations_primary_field: ", fs::path_rel(paths$in_cit, start = project_root)),
  paste0("paper_country_long: ", fs::path_rel(paths$in_pc, start = project_root)),
  paste0("country_income_clean (selected): ", fs::path_rel(income_path, start = project_root)),
  paste0("params_yml: ", fs::path_rel(paths$params_yml, start = project_root)),
  paste0("numerics.eps: ", format(eps, scientific = TRUE))
))

# ----------------------------
# 4) Ler arquivos
# ----------------------------
C0 <- readr::read_csv(paths$in_cit, show_col_types = FALSE)
names(C0) <- tolower(names(C0))

PC0 <- readr::read_csv(paths$in_pc, show_col_types = FALSE)
names(PC0) <- tolower(names(PC0))

INC0 <- readr::read_csv(income_path, show_col_types = FALSE)
names(INC0) <- tolower(names(INC0))

# ----------------------------
# 5) Checagens mínimas + schemas robustos
# ----------------------------
assert_true(all(c("paper_id","citations_harmonized") %in% names(C0)),
            "article_citations_primary_field sem colunas mínimas: paper_id, citations_harmonized")

C0$citations_harmonized <- suppressWarnings(as.numeric(C0$citations_harmonized))
assert_true(!any(is.na(C0$citations_harmonized)), "citations_harmonized contém NA (hard fail).")
assert_true(!any(C0$citations_harmonized < -eps), "citations_harmonized negativo detectado (hard fail).")

pc_wfull_col <- if ("w_full" %in% names(PC0)) "w_full" else if ("weight_full" %in% names(PC0)) "weight_full" else NA_character_
pc_wfrac_col <- if ("w_fractional" %in% names(PC0)) "w_fractional" else if ("weight_fractional" %in% names(PC0)) "weight_fractional" else NA_character_

missing_pc <- c()
if (!("paper_id" %in% names(PC0))) missing_pc <- c(missing_pc, "paper_id")
if (!("country" %in% names(PC0))) missing_pc <- c(missing_pc, "country")
if (is.na(pc_wfull_col)) missing_pc <- c(missing_pc, "w_full|weight_full")
if (is.na(pc_wfrac_col)) missing_pc <- c(missing_pc, "w_fractional|weight_fractional")
assert_true(length(missing_pc) == 0,
            paste0("paper_country_long sem colunas mínimas: ", paste(missing_pc, collapse = ", ")))

pc_has_iso3 <- "iso3" %in% names(PC0)

inc_has_country <- "country" %in% names(INC0)
inc_has_g4 <- "income_group_4" %in% names(INC0)
inc_has_b2 <- "income_bloc_2" %in% names(INC0)
inc_has_code <- "income_code" %in% names(INC0)
inc_has_label <- "income_label" %in% names(INC0)
inc_has_iso3 <- "iso3" %in% names(INC0)

assert_true(inc_has_country, "country_income_clean.csv sem coluna mínima: country")
assert_true((inc_has_g4 & inc_has_b2) | (inc_has_code | inc_has_label),
            "country_income_clean.csv precisa ter (income_group_4 & income_bloc_2) OU (income_code e/ou income_label) para derivação (hard fail).")

# ----------------------------
# 6) Filtro temporal 1980–2025
# ----------------------------
if (!("in_analysis_window" %in% names(C0))) {
  if ("year" %in% names(C0)) {
    yr <- suppressWarnings(as.integer(C0$year))
    C0$in_analysis_window <- (yr >= 1980L & yr <= 2025L)
  } else {
    stop_logged("article_citations_primary_field não tem in_analysis_window nem year (hard fail).")
  }
}
C0$in_analysis_window <- as.logical(C0$in_analysis_window)
C0$in_analysis_window[is.na(C0$in_analysis_window)] <- FALSE

n_before <- nrow(C0)
C_win <- C0 %>% filter(in_analysis_window)
assert_true(nrow(C_win) > 0, "Após filtro temporal, tabela de citações ficou vazia (hard fail).")

# ----------------------------
# 7) PC na janela e diagnóstico papers sem país
# ----------------------------
PC_win <- PC0 %>%
  transmute(
    paper_id = as.character(paper_id),
    country  = str_squish(as.character(country)),
    iso3     = if (pc_has_iso3) toupper(str_squish(as.character(iso3))) else NA_character_,
    w_full = suppressWarnings(as.numeric(.data[[pc_wfull_col]])),
    w_fractional = suppressWarnings(as.numeric(.data[[pc_wfrac_col]]))
  ) %>%
  filter(paper_id %in% C_win$paper_id)

assert_true(nrow(PC_win) > 0, "paper_country_long ficou vazio após filtrar por papers do window (hard fail).")
assert_true(all(PC_win$w_full == 1, na.rm = TRUE), "w_full/weight_full != 1 detectado (hard fail).")
assert_true(all(is.na(PC_win$w_fractional) | (PC_win$w_fractional > 0 & PC_win$w_fractional <= 1)),
            "w_fractional/weight_fractional fora de (0,1] detectado (hard fail).")

papers_with_country <- unique(PC_win$paper_id)
papers_all_win <- unique(as.character(C_win$paper_id))
papers_without_country <- setdiff(papers_all_win, papers_with_country)

no_country_tbl <- C_win %>%
  transmute(
    paper_id = as.character(paper_id),
    year = if ("year" %in% names(C_win)) suppressWarnings(as.integer(year)) else NA_integer_,
    citations_harmonized = as.numeric(citations_harmonized)
  ) %>%
  filter(paper_id %in% papers_without_country) %>%
  arrange(desc(citations_harmonized), paper_id)

readr::write_csv(no_country_tbl, paths$out_no_country)

share_no_country <- ifelse(length(papers_all_win) > 0, length(papers_without_country) / length(papers_all_win), NA_real_)
sum_cit_no_country <- sum(no_country_tbl$citations_harmonized, na.rm = TRUE)

sum_cit_window_total <- sum(C_win$citations_harmonized, na.rm = TRUE)
share_cit_no_country <- ifelse(sum_cit_window_total > 0, sum_cit_no_country / sum_cit_window_total, NA_real_)

if (!is.na(no_country_warn) && is.finite(share_no_country) && share_no_country > no_country_warn) {
  log_msg("WARNING: share_papers_without_country_in_window (", share_no_country, ") > warn_threshold (", no_country_warn, ").")
}
if (!is.na(no_country_fail) && is.finite(share_no_country)) {
  assert_true(share_no_country <= no_country_fail,
              paste0("FAIL: share_papers_without_country_in_window (", share_no_country, ") > fail_threshold (", no_country_fail, ")."))
}

if (!is.na(no_country_cit_warn) && is.finite(share_cit_no_country) && share_cit_no_country > no_country_cit_warn) {
  log_msg("WARNING: share_citations_without_country_in_window (", share_cit_no_country, ") > warn_threshold (", no_country_cit_warn, ").")
}
if (!is.na(no_country_cit_fail) && is.finite(share_cit_no_country)) {
  assert_true(share_cit_no_country <= no_country_cit_fail,
              paste0("FAIL: share_citations_without_country_in_window (", share_cit_no_country, ") > fail_threshold (", no_country_cit_fail, ")."))
}

C_in <- C_win %>%
  transmute(
    paper_id = as.character(paper_id),
    citations_harmonized = as.numeric(citations_harmonized)
  ) %>%
  filter(paper_id %in% papers_with_country)

assert_true(nrow(C_in) > 0, "Nenhum paper com país após interseção (hard fail).")

time_diag <- tibble(
  metric = c("n_citations_records_before_filter",
             "n_citations_records_after_filter",
             "n_papers_in_window_total",
             "n_papers_in_window_with_country",
             "n_papers_in_window_without_country",
             "share_papers_without_country_in_window",
             "sum_citations_papers_without_country_in_window",
             "share_citations_papers_without_country_in_window"),
  value = c(n_before,
            nrow(C_win),
            length(papers_all_win),
            length(papers_with_country),
            length(papers_without_country),
            share_no_country,
            sum_cit_no_country,
            share_cit_no_country)
)
readr::write_csv(time_diag, paths$out_time_diag)

# ----------------------------
# 8) Join PC x C_in + checks
# ----------------------------
PC_C <- PC_win %>% left_join(C_in, by = "paper_id")
n_miss_cit <- sum(is.na(PC_C$citations_harmonized))
miss_cit <- tibble(
  metric = c("n_rows_PC_C", "n_missing_citations_rows", "share_missing"),
  value = c(nrow(PC_C), n_miss_cit, ifelse(nrow(PC_C) > 0, n_miss_cit / nrow(PC_C), NA_real_))
)
readr::write_csv(miss_cit, paths$out_miss_cit)
assert_true(n_miss_cit == 0, "Missing citations after enforced window+country join (hard fail).")

sum_wfrac_by_paper <- PC_C %>%
  group_by(paper_id) %>%
  summarise(sum_wfrac = sum(w_fractional, na.rm = TRUE), .groups = "drop")
max_abs_diff_wfrac <- max(abs(sum_wfrac_by_paper$sum_wfrac - 1), na.rm = TRUE)
assert_true(max_abs_diff_wfrac < 1e-8,
            paste0("Falha: soma de w_fractional por paper != 1 (max_abs_diff=", format(max_abs_diff_wfrac, scientific = TRUE), ")."))

PC_C <- PC_C %>%
  mutate(
    TC_full_row = w_full * citations_harmonized,
    TC_frac_row = w_fractional * citations_harmonized
  )

country_tc <- PC_C %>%
  group_by(country, iso3) %>%
  summarise(
    TP_full = sum(w_full, na.rm = TRUE),
    TP_fractional = sum(w_fractional, na.rm = TRUE),
    TC_full = sum(TC_full_row, na.rm = TRUE),
    TC_fractional = sum(TC_frac_row, na.rm = TRUE),
    n_papers = n_distinct(paper_id),
    .groups = "drop"
  )

cit_sum_in <- sum(C_in$citations_harmonized, na.rm = TRUE)
diff_tc <- abs(sum(country_tc$TC_fractional) - cit_sum_in)
assert_true(diff_tc <= 1e-6,
            paste0("Sanity falhou: sum(TC_fractional) != sum(citations_paper) para papers COM PAÍS. diff=", diff_tc))

# ----------------------------
# 9) Income mapping robusto (+ second-pass por ISO3)
# ----------------------------
INC <- INC0 %>%
  transmute(
    country = str_squish(as.character(country)),
    iso3 = if (inc_has_iso3) toupper(str_squish(as.character(iso3))) else NA_character_,
    income_code  = if (inc_has_code) toupper(str_squish(as.character(income_code))) else NA_character_,
    income_label = if (inc_has_label) str_squish(as.character(income_label)) else NA_character_,
    income_group_4 = if (inc_has_g4) str_squish(as.character(income_group_4)) else NA_character_,
    income_bloc_2  = if (inc_has_b2) str_squish(as.character(income_bloc_2)) else NA_character_
  ) %>%
  filter(!is.na(country) & nzchar(country)) %>%
  distinct(country, .keep_all = TRUE)

need_derive_g4 <- all(is.na(INC$income_group_4) | !nzchar(INC$income_group_4))
need_derive_b2 <- all(is.na(INC$income_bloc_2)  | !nzchar(INC$income_bloc_2))

if (need_derive_g4 || need_derive_b2) {
  INC <- INC %>%
    mutate(
      income_group_4 = case_when(
        !is.na(income_group_4) & nzchar(income_group_4) ~ income_group_4,
        !is.na(income_label) & nzchar(income_label) ~ income_label,
        income_code == "H"  ~ "High income",
        income_code == "UM" ~ "Upper-middle income",
        income_code == "LM" ~ "Lower-middle income",
        income_code == "L"  ~ "Low income",
        TRUE ~ NA_character_
      ),
      income_bloc_2 = case_when(
        !is.na(income_bloc_2) & nzchar(income_bloc_2) ~ income_bloc_2,
        income_code == "H" ~ "High",
        str_detect(tolower(income_group_4), "^high") ~ "High",
        !is.na(income_group_4) & nzchar(income_group_4) ~ "Low_Middle",
        TRUE ~ NA_character_
      )
    )
}

allowed_g4 <- c("High income","Upper-middle income","Lower-middle income","Low income")
allowed_b2 <- c("High","Low_Middle")

INC <- INC %>%
  mutate(
    income_group_4 = str_squish(income_group_4),
    income_bloc_2  = str_squish(income_bloc_2),
    is_nc = (income_code == "NC") |
      str_detect(tolower(income_label), "^not classified") |
      str_detect(tolower(income_group_4), "^not classified"),
    income_group_4 = ifelse(is_nc, "UNKNOWN", income_group_4),
    income_bloc_2  = ifelse(is_nc, "UNKNOWN", income_bloc_2),
    income_group_4 = ifelse(is.na(income_group_4) | !nzchar(income_group_4), "UNKNOWN", income_group_4),
    income_bloc_2  = ifelse(is.na(income_bloc_2)  | !nzchar(income_bloc_2),  "UNKNOWN", income_bloc_2),
    income_group_4 = ifelse(income_group_4 %in% allowed_g4, income_group_4, "UNKNOWN"),
    income_bloc_2  = ifelse(income_bloc_2  %in% allowed_b2, income_bloc_2, "UNKNOWN")
  ) %>%
  select(country, iso3, income_group_4, income_bloc_2) %>%
  distinct(country, .keep_all = TRUE)

country_tc2 <- country_tc %>%
  left_join(INC %>% select(country, income_group_4, income_bloc_2), by = "country")

if (pc_has_iso3 && inc_has_iso3) {
  inc_iso3_map <- INC %>%
    filter(!is.na(iso3) & nzchar(iso3)) %>%
    select(iso3, income_group_4, income_bloc_2) %>%
    distinct(iso3, .keep_all = TRUE)
  
  country_tc2 <- country_tc2 %>%
    left_join(inc_iso3_map, by = "iso3", suffix = c("", "_iso3")) %>%
    mutate(
      income_group_4 = ifelse(is.na(income_group_4) | income_group_4 == "UNKNOWN",
                              income_group_4_iso3, income_group_4),
      income_bloc_2  = ifelse(is.na(income_bloc_2)  | income_bloc_2 == "UNKNOWN",
                              income_bloc_2_iso3, income_bloc_2),
      income_group_4 = ifelse(is.na(income_group_4) | !nzchar(income_group_4), "UNKNOWN", income_group_4),
      income_bloc_2  = ifelse(is.na(income_bloc_2)  | !nzchar(income_bloc_2),  "UNKNOWN", income_bloc_2)
    ) %>%
    select(-income_group_4_iso3, -income_bloc_2_iso3)
}

country_tc2 <- country_tc2 %>%
  mutate(
    income_group_4 = ifelse(is.na(income_group_4) | !nzchar(income_group_4), "UNKNOWN", income_group_4),
    income_bloc_2  = ifelse(is.na(income_bloc_2)  | !nzchar(income_bloc_2),  "UNKNOWN", income_bloc_2)
  )

map_diag <- country_tc2 %>%
  mutate(unmapped = income_group_4 == "UNKNOWN" | income_bloc_2 == "UNKNOWN") %>%
  summarise(
    n_countries_total = n(),
    n_unmapped = sum(unmapped),
    share_unmapped = mean(unmapped),
    tc_full_total = sum(TC_full, na.rm = TRUE),
    tc_full_unmapped = sum(TC_full[unmapped], na.rm = TRUE),
    share_tc_full_unmapped = ifelse(sum(TC_full, na.rm = TRUE) > 0, tc_full_unmapped / sum(TC_full, na.rm = TRUE), NA_real_),
    .groups = "drop"
  )
readr::write_csv(map_diag, paths$out_map_diag)

unknown_tbl <- country_tc2 %>%
  filter(income_group_4 == "UNKNOWN" | income_bloc_2 == "UNKNOWN") %>%
  arrange(desc(TC_full), country) %>%
  select(country, iso3, TP_full, TC_full, TP_fractional, TC_fractional, income_group_4, income_bloc_2, n_papers)
readr::write_csv(unknown_tbl, paths$out_unknown_income)

unknown_country_share <- map_diag$share_unmapped[1]
unknown_cit_share <- map_diag$share_tc_full_unmapped[1]

if (!is.na(unknown_income_warn) && is.finite(unknown_country_share) && unknown_country_share > unknown_income_warn) {
  log_msg("WARNING: share_unknown_income_countries (", unknown_country_share, ") > warn_threshold (", unknown_income_warn, ").")
}
if (!is.na(unknown_income_fail) && is.finite(unknown_country_share)) {
  assert_true(unknown_country_share <= unknown_income_fail,
              paste0("FAIL: share_unknown_income_countries (", unknown_country_share, ") > fail_threshold (", unknown_income_fail, ")."))
}

if (!is.na(unknown_income_cit_warn) && is.finite(unknown_cit_share) && unknown_cit_share > unknown_income_cit_warn) {
  log_msg("WARNING: share_TC_full_unknown_income (", unknown_cit_share, ") > warn_threshold (", unknown_income_cit_warn, ").")
}
if (!is.na(unknown_income_cit_fail) && is.finite(unknown_cit_share)) {
  assert_true(unknown_cit_share <= unknown_income_cit_fail,
              paste0("FAIL: share_TC_full_unknown_income (", unknown_cit_share, ") > fail_threshold (", unknown_income_cit_fail, ")."))
}

readr::write_csv(country_tc2, paths$out_country_tc)

# ----------------------------
# 10) Diagnóstico TC==0
# ----------------------------
zero_diag <- country_tc2 %>%
  filter(TC_full <= eps) %>%
  arrange(country) %>%
  select(country, iso3, income_group_4, income_bloc_2, TP_full, TC_full, TP_fractional, TC_fractional, n_papers)
readr::write_csv(zero_diag, paths$out_zero_diag)

# ----------------------------
# 11) Helpers Gini/Lorenz
# ----------------------------
gini_coef <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x) & !is.na(x)]
  x <- x[x >= 0]
  n <- length(x)
  if (n == 0) return(NA_real_)
  if (all(x == 0)) return(0)
  xs <- sort(x)
  i <- seq_len(n)
  G <- (2 * sum(i * xs) / (n * sum(xs))) - ((n + 1) / n)
  max(0, min(1, as.numeric(G)))
}

lorenz_points <- function(x, group_label, scheme_label) {
  x <- as.numeric(x)
  x <- x[is.finite(x) & !is.na(x)]
  x <- x[x >= 0]
  n <- length(x)
  if (n == 0) return(tibble(group = group_label, scheme = scheme_label, p = numeric(0), L = numeric(0), n_units = 0L, total = 0))
  xs <- sort(x)
  total <- sum(xs)
  cum_x <- c(0, cumsum(xs))
  p <- (0:n) / n
  L <- if (total > 0) cum_x / total else rep(0, length(cum_x))
  tibble(group = group_label, scheme = scheme_label, p = p, L = L, n_units = n, total = total)
}

check_lorenz_invariants <- function(df, label, eps) {
  if (nrow(df) == 0) return(invisible(TRUE))
  assert_true(all(df$p >= -eps & df$p <= 1 + eps), paste0("Lorenz p fora de [0,1] em ", label))
  assert_true(all(df$L >= -eps & df$L <= 1 + eps), paste0("Lorenz L fora de [0,1] em ", label))
  assert_true(all(diff(df$p) >= -eps), paste0("Lorenz p não-monotônico em ", label))
  assert_true(all(diff(df$L) >= -eps), paste0("Lorenz L não-monotônico em ", label))
  assert_true(abs(df$p[1] - 0) <= eps, paste0("Lorenz p[1]!=0 em ", label))
  assert_true(abs(df$L[1] - 0) <= eps, paste0("Lorenz L[1]!=0 em ", label))
  assert_true(abs(df$p[nrow(df)] - 1) <= eps, paste0("Lorenz p[last]!=1 em ", label))
  if (df$total[1] > 0) assert_true(abs(df$L[nrow(df)] - 1) <= 1e-6, paste0("Lorenz L[last]!=1 em ", label))
  invisible(TRUE)
}

# ----------------------------
# 12) Estratificações (exclui UNKNOWN; inclui zeros)
# ----------------------------
country_g4 <- country_tc2 %>% filter(income_group_4 != "UNKNOWN")
assert_true(setequal(sort(unique(country_g4$income_group_4)), sort(allowed_g4)),
            paste0("income_group_4 após exclusão de UNKNOWN não contém exatamente 4 grupos. Encontrado: ",
                   paste(sort(unique(country_g4$income_group_4)), collapse = "; ")))

gini_g4_full <- country_g4 %>%
  group_by(income_group_4) %>%
  summarise(n_countries = n(), TC_total = sum(TC_full), gini_TC = gini_coef(TC_full), .groups = "drop") %>%
  mutate(income_group_4 = factor(income_group_4, levels = allowed_g4)) %>% arrange(income_group_4)

gini_g4_frac <- country_g4 %>%
  group_by(income_group_4) %>%
  summarise(n_countries = n(), TC_total = sum(TC_fractional), gini_TC = gini_coef(TC_fractional), .groups = "drop") %>%
  mutate(income_group_4 = factor(income_group_4, levels = allowed_g4)) %>% arrange(income_group_4)

readr::write_csv(gini_g4_full, paths$out_gini_g4_full)
readr::write_csv(gini_g4_frac, paths$out_gini_g4_frac)

lorenz_g4_full <- bind_rows(lapply(allowed_g4, function(g) {
  x <- country_g4 %>% filter(income_group_4 == g) %>% pull(TC_full)
  lorenz_points(x, group_label = g, scheme_label = "full")
}))
lorenz_g4_frac <- bind_rows(lapply(allowed_g4, function(g) {
  x <- country_g4 %>% filter(income_group_4 == g) %>% pull(TC_fractional)
  lorenz_points(x, group_label = g, scheme_label = "fractional")
}))

for (g in allowed_g4) check_lorenz_invariants(lorenz_g4_full %>% filter(group == g), paste0("g4 full: ", g), eps)
for (g in allowed_g4) check_lorenz_invariants(lorenz_g4_frac %>% filter(group == g), paste0("g4 frac: ", g), eps)

lorenz_n_full <- lorenz_g4_full %>% group_by(group) %>% summarise(n_units = max(n_units), total = max(total), .groups = "drop")
lorenz_n_frac <- lorenz_g4_frac %>% group_by(group) %>% summarise(n_units = max(n_units), total = max(total), .groups = "drop")

chk_full <- lorenz_n_full %>%
  left_join(gini_g4_full %>% transmute(group = as.character(income_group_4), n_countries, TC_total), by = "group") %>%
  mutate(diff_n = n_units - n_countries, diff_total = abs(total - TC_total))

chk_frac <- lorenz_n_frac %>%
  left_join(gini_g4_frac %>% transmute(group = as.character(income_group_4), n_countries, TC_total), by = "group") %>%
  mutate(diff_n = n_units - n_countries, diff_total = abs(total - TC_total))

assert_true(all(chk_full$diff_n == 0), "Hard-check falhou: Lorenz n_units != n_countries (full).")
assert_true(all(chk_frac$diff_n == 0), "Hard-check falhou: Lorenz n_units != n_countries (fractional).")
assert_true(all(chk_full$diff_total <= 1e-6), "Hard-check falhou: total Lorenz != TC_total do grupo (full).")
assert_true(all(chk_frac$diff_total <= 1e-6), "Hard-check falhou: total Lorenz != TC_total do grupo (fractional).")

readr::write_csv(lorenz_g4_full, paths$out_lorenz_full)
readr::write_csv(lorenz_g4_frac, paths$out_lorenz_frac)

country_b2 <- country_tc2 %>% filter(income_bloc_2 != "UNKNOWN")
assert_true(setequal(sort(unique(country_b2$income_bloc_2)), sort(allowed_b2)),
            paste0("income_bloc_2 após exclusão de UNKNOWN não contém {High, Low_Middle}. Encontrado: ",
                   paste(sort(unique(country_b2$income_bloc_2)), collapse = "; ")))

gini_b2_full <- country_b2 %>%
  group_by(income_bloc_2) %>%
  summarise(n_countries = n(), TC_total = sum(TC_full), gini_TC = gini_coef(TC_full), .groups = "drop") %>%
  mutate(income_bloc_2 = factor(income_bloc_2, levels = allowed_b2)) %>% arrange(income_bloc_2)

gini_b2_frac <- country_b2 %>%
  group_by(income_bloc_2) %>%
  summarise(n_countries = n(), TC_total = sum(TC_fractional), gini_TC = gini_coef(TC_fractional), .groups = "drop") %>%
  mutate(income_bloc_2 = factor(income_bloc_2, levels = allowed_b2)) %>% arrange(income_bloc_2)

readr::write_csv(gini_b2_full, paths$out_gini_b2_full)
readr::write_csv(gini_b2_frac, paths$out_gini_b2_frac)

gini_global <- tibble(
  scheme = c("full","fractional"),
  n_countries = c(nrow(country_tc2), nrow(country_tc2)),
  TC_total = c(sum(country_tc2$TC_full), sum(country_tc2$TC_fractional)),
  gini_TC = c(gini_coef(country_tc2$TC_full), gini_coef(country_tc2$TC_fractional))
)
readr::write_csv(gini_global, paths$out_gini_global)

# ----------------------------
# 13) Figuras + captions
# ----------------------------
title_full <- "Lorenz curves of country-level total citations by World Bank income group\n(full counting), 1980–2025"
title_frac <- "Lorenz curves of country-level total citations by World Bank income group\n(fractional counting), 1980–2025"

p_full <- ggplot(lorenz_g4_full, aes(x = p, y = L, group = group, color = group)) +
  geom_line(linewidth = 0.7) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  labs(x = "Cumulative share of countries", y = "Cumulative share of citations",
       title = title_full, color = "Income group") +
  theme_minimal(base_size = 11)

p_frac <- ggplot(lorenz_g4_frac, aes(x = p, y = L, group = group, color = group)) +
  geom_line(linewidth = 0.7) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  labs(x = "Cumulative share of countries", y = "Cumulative share of citations",
       title = title_frac, color = "Income group") +
  theme_minimal(base_size = 11)

ggsave(paths$fig_full, plot = p_full, width = 7.0, height = 5.0, dpi = 300)
ggsave(paths$fig_frac, plot = p_frac, width = 7.0, height = 5.0, dpi = 300)

cap_full <- paste(
  "Figure 7. Lorenz curves of country-level total citations by World Bank income group (full counting), 1980–2025.",
  "Units are countries derived from papers with at least one identified country in the analysis window.",
  "Lorenz curves include countries with zero citations within each income group; countries with income UNKNOWN are excluded from group-specific curves.",
  "Papers without identifiable countries are reported separately (TableS55) and are not allocable to countries/income groups.",
  "The dashed line indicates perfect equality."
)
cap_frac <- paste(
  "Figure S3. Lorenz curves of country-level total citations by World Bank income group (fractional counting), 1980–2025.",
  "Units are countries derived from papers with at least one identified country in the analysis window.",
  "Lorenz curves include countries with zero citations within each income group; countries with income UNKNOWN are excluded from group-specific curves.",
  "Papers without identifiable countries are reported separately (TableS55) and are not allocable to countries/income groups.",
  "The dashed line indicates perfect equality."
)
writeLines(cap_full, paths$fig_full_cap, useBytes = TRUE)
writeLines(cap_frac, paths$fig_frac_cap, useBytes = TRUE)

# ----------------------------
# 14) Checks report (inclui UNKNOWN e shares)
# ----------------------------
n_unknown_income_countries <- nrow(unknown_tbl)
tc_unknown_full <- sum(unknown_tbl$TC_full, na.rm = TRUE)
tc_total_full <- sum(country_tc2$TC_full, na.rm = TRUE)
share_tc_unknown_full <- ifelse(tc_total_full > 0, tc_unknown_full / tc_total_full, NA_real_)

write_report_section("SUMMARY", c(
  paste0("paper_country_long weight columns used: ", pc_wfull_col, " / ", pc_wfrac_col),
  paste0("ISO3 available (PC / Income): ", pc_has_iso3, " / ", inc_has_iso3),
  paste0("N citations records after filter (window): ", nrow(C_win)),
  paste0("N papers in window total: ", length(papers_all_win)),
  paste0("N papers in window with country: ", length(papers_with_country)),
  paste0("N papers in window without country: ", length(papers_without_country)),
  paste0("Share papers without country: ", round(share_no_country, 8)),
  paste0("Share citations without country: ", round(share_cit_no_country, 8)),
  paste0("Sanity diff (fractional allocated - citations sum, papers with country): ", format(diff_tc, scientific = TRUE)),
  paste0("Max abs diff sum(w_fractional)-1 by paper: ", format(max_abs_diff_wfrac, scientific = TRUE)),
  "",
  paste0("Income UNKNOWN countries: ", n_unknown_income_countries, " / ", nrow(country_tc2),
         " (share=", round(ifelse(nrow(country_tc2)>0, n_unknown_income_countries/nrow(country_tc2), NA_real_), 8), ")"),
  paste0("TC_full UNKNOWN: ", round(tc_unknown_full, 3),
         " / ", round(tc_total_full, 3),
         " (share=", round(share_tc_unknown_full, 8), ")"),
  "",
  "Gini global:",
  paste(capture.output(print(gini_global, n = Inf)), collapse = "\n")
))

# ----------------------------
# 15) Hashes SHA256 (schema mínimo + verificação forte)
# ----------------------------
hash_targets <- unique(c(
  paths$params_yml, paths$in_cit, paths$in_pc, income_path,
  paths$out_country_tc, paths$out_map_diag, paths$out_miss_cit, paths$out_time_diag,
  paths$out_zero_diag, paths$out_no_country, paths$out_unknown_income,
  paths$out_gini_g4_full, paths$out_gini_g4_frac, paths$out_lorenz_full, paths$out_lorenz_frac,
  paths$out_gini_global, paths$out_gini_b2_full, paths$out_gini_b2_frac,
  paths$fig_full, paths$fig_full_cap, paths$fig_frac, paths$fig_frac_cap,
  paths$log_file, paths$checks_file
))
hash_targets <- unique(hash_targets[file.exists(hash_targets)])
update_hashes(hash_targets, paths$hashes_file, project_root)

# verificação forte: outputs críticos presentes no ledger (coluna "file")
H_raw <- read_hash_ledger(paths$hashes_file)
assert_true(!is.null(H_raw) && nrow(H_raw) > 0, "hashes_sha256.csv não pôde ser lido após update_hashes.")
H2 <- coerce_ledger_min_schema(H_raw)

crit_rel <- gsub("\\\\", "/", fs::path_rel(hash_targets, start = project_root))
missing_hash <- setdiff(crit_rel, H2$file)
assert_true(length(missing_hash) == 0,
            paste0("hashes_sha256.csv NÃO contém outputs críticos: ",
                   paste(missing_hash, collapse = " | "),
                   " (hard fail)."))

log_msg("UPDATED: ", fs::path_rel(paths$hashes_file, start = project_root))
log_msg("OK: ", script_id, " concluído.")
