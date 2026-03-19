############################################################
# 05_02_00_compute_field_year_reference_sets_v1.0.1.R
#
# Objetivo:
#   Construir os conjuntos de referência (field-year) para
#   normalização de citações no corpus (1980–2025),
#   gerando:
#     - E_fy  = média de citations_harmonized por (field_id_primary, year)
#     - p90_fy = percentil 90 de citations_harmonized por (field_id_primary, year)
#
# Ajustes v1.0.1 (ZERO risco semântico para outputs analíticos):
#   - install_if_missing respeita SCIENT_AUDIT_NO_INSTALL=1
#   - Hash ledger robusto: backup + leitura tolerante + dedup por relpath
#   - Compatibilidade de schema do hashes: aceita legado e canônico (filepath_relativo/file_relpath/file)
#   - Mantém união de colunas existentes ao escrever hashes_sha256.csv
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Dependências (respeitar SCIENT_AUDIT_NO_INSTALL)
# ----------------------------
install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) == 0) return(invisible(TRUE))
  
  no_install <- Sys.getenv("SCIENT_AUDIT_NO_INSTALL", unset = "0") == "1"
  if (no_install) {
    stop(
      paste0(
        "Pacotes ausentes: ", paste(missing, collapse = ", "),
        "\nInstalação automática desabilitada (SCIENT_AUDIT_NO_INSTALL=1)."
      ),
      call. = FALSE
    )
  }
  install.packages(missing, dependencies = TRUE)
  invisible(TRUE)
}

install_if_missing(c("fs","yaml","readr","dplyr","stringr","digest","tibble"))
library(fs); library(yaml); library(readr)
library(dplyr); library(stringr); library(digest); library(tibble)

# ----------------------------
# 1) Projeto + paths
# ----------------------------
# Mantém default original; permite override por env sem alterar a semântica quando unset.
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT",
                           unset = "/Users/joaoalbertoribeiro/Desktop/Scient_Audit")

paths <- list(
  params_yml = file.path(project_root, "01_config", "params.yml"),
  
  in_article = file.path(project_root, "02_intermediate", "article_citations_primary_field.csv"),
  
  out_refsets   = file.path(project_root, "02_intermediate", "field_year_reference_sets.csv"),
  out_diag      = file.path(project_root, "02_intermediate", "TableS23_field_year_cell_diagnostics.csv"),
  out_small     = file.path(project_root, "02_intermediate", "TableS24_small_cells_field_year_reference_sets.csv"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  hashes_file   = file.path(project_root, "04_audit", "hashes", "hashes_sha256.csv"),
  hashes_backups = file.path(project_root, "04_audit", "hashes", "backups"),
  
  log_file    = file.path(project_root, "04_audit", "logs", "05_02_00_compute_field_year_reference_sets_v1.0.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "05_02_00_compute_field_year_reference_sets_v1.0_checks.txt")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(file.path(project_root, "02_intermediate"))
ensure_dir(paths$audit_logs); ensure_dir(paths$audit_reports); ensure_dir(paths$audit_hashes)
ensure_dir(paths$hashes_backups)

writeLines(character(), paths$log_file, useBytes = TRUE)
writeLines(character(), paths$checks_file, useBytes = TRUE)

run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")
script_id <- "05_02_00_compute_field_year_reference_sets_v1.0.1"

log_msg <- function(...) {
  msg <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "][", run_id, "][", script_id, "] ",
                paste0(..., collapse = ""))
  cat(msg, "\n")
  cat(msg, "\n", file = paths$log_file, append = TRUE)
}
stop_logged <- function(message) { log_msg("CRITICAL FAIL: ", message); stop(message, call. = FALSE) }
assert_true <- function(cond, msg) if (!isTRUE(cond)) stop_logged(msg)

write_report_section <- function(title, lines) {
  hdr <- c("",
           paste0("==== ", title, " ===="),
           paste0("Timestamp: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
           paste0("RunID: ", run_id),
           paste0("Script: ", script_id))
  cat(paste0(hdr, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
  cat(paste0(lines, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
}

sha256_file <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

rbind_align_cols <- function(a, b) {
  stopifnot(is.data.frame(a), is.data.frame(b))
  cols <- union(names(a), names(b))
  add_missing <- function(df, cols_all) {
    miss <- setdiff(cols_all, names(df))
    if (length(miss) > 0) for (m in miss) df[[m]] <- NA
    df[, cols_all, drop = FALSE]
  }
  a2 <- add_missing(a, cols); b2 <- add_missing(b, cols)
  for (cn in cols) {
    if (is.factor(a2[[cn]])) a2[[cn]] <- as.character(a2[[cn]])
    if (is.factor(b2[[cn]])) b2[[cn]] <- as.character(b2[[cn]])
  }
  rbind(a2, b2)
}

safe_backup_hashes <- function(hashes_path, backups_dir, run_id, script_id) {
  if (!fs::file_exists(hashes_path)) return(invisible(FALSE))
  
  safe_id <- gsub("[^A-Za-z0-9_\\-]", "_", script_id)
  base <- paste0("hashes_sha256_", run_id, "_", safe_id, ".csv")
  dest <- file.path(backups_dir, base)
  
  i <- 0L
  while (fs::file_exists(dest) && i < 50L) {
    i <- i + 1L
    dest <- file.path(backups_dir, paste0(tools::file_path_sans_ext(base), "_", i, ".csv"))
  }
  
  ok <- TRUE
  tryCatch({
    fs::file_copy(hashes_path, dest, overwrite = FALSE)
  }, error = function(e) {
    ok <<- FALSE
    log_msg("WARNING: Não foi possível criar backup de hashes: ", conditionMessage(e))
  })
  invisible(ok)
}

safe_read_hash_registry <- function(hashes_path) {
  if (!fs::file_exists(hashes_path)) return(data.frame())
  
  old <- suppressWarnings(readr::read_csv(
    hashes_path,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  ))
  if (!is.data.frame(old)) old <- data.frame()
  
  # tolerar esquemas: filepath_relativo / file_relpath / file
  key_col <- NA_character_
  for (cand in c("file_relpath", "filepath_relativo", "file")) {
    if (cand %in% names(old)) { key_col <- cand; break }
  }
  if (is.na(key_col)) {
    # criar uma coluna vazia para permitir merge; será preenchido por df_new
    old$file_relpath <- NA_character_
    key_col <- "file_relpath"
  }
  
  list(df = old, key_col = key_col)
}

update_hashes_protected_dual_schema <- function(root, files, hashes_path, script_id, run_id) {
  files <- unique(files[file.exists(files)])
  if (length(files) == 0) return(invisible(NULL))
  
  info <- fs::file_info(files)
  rel <- fs::path_rel(files, start = root)
  rel <- gsub("\\\\", "/", rel)
  
  df_new <- data.frame(
    file_relpath = rel,
    filepath_relativo = rel,  # compat legado
    file = rel,               # compat mínimo
    sha256 = vapply(files, sha256_file, FUN.VALUE = character(1)),
    bytes  = as.character(info$size),
    mtime  = as.character(info$modification_time),
    computed_at = as.character(Sys.time()),
    script = script_id,
    run_id = run_id,
    stringsAsFactors = FALSE
  )
  
  if (fs::file_exists(hashes_path)) {
    safe_backup_hashes(hashes_path, paths$hashes_backups, run_id, script_id)
    
    read_obj <- safe_read_hash_registry(hashes_path)
    old <- read_obj$df
    key_col <- read_obj$key_col
    
    # garantir key para old (se estiver vazia)
    if (!("file_relpath" %in% names(old))) old$file_relpath <- NA_character_
    if (!("filepath_relativo" %in% names(old))) old$filepath_relativo <- NA_character_
    if (!("file" %in% names(old))) old$file <- NA_character_
    
    # construir chave canônica para dedup (preferir file_relpath, depois filepath_relativo, depois file)
    old$key__ <- old$file_relpath
    old$key__[is.na(old$key__) | !nzchar(old$key__)] <- old$filepath_relativo[is.na(old$key__) | !nzchar(old$key__)]
    old$key__[is.na(old$key__) | !nzchar(old$key__)] <- old$file[is.na(old$key__) | !nzchar(old$key__)]
    
    df_new$key__ <- df_new$file_relpath
    
    merged <- rbind_align_cols(old, df_new)
    
    merged$computed_at <- as.character(merged$computed_at)
    # recomputar key__ no merged
    if (!("key__" %in% names(merged))) merged$key__ <- NA_character_
    merged$key__[is.na(merged$key__) | !nzchar(merged$key__)] <- merged$file_relpath[is.na(merged$key__) | !nzchar(merged$key__)]
    merged$key__[is.na(merged$key__) | !nzchar(merged$key__)] <- merged$filepath_relativo[is.na(merged$key__) | !nzchar(merged$key__)]
    merged$key__[is.na(merged$key__) | !nzchar(merged$key__)] <- merged$file[is.na(merged$key__) | !nzchar(merged$key__)]
    
    # ordenar e manter último por chave
    merged <- merged[order(merged$key__, merged$computed_at), , drop = FALSE]
    merged <- merged[!duplicated(merged$key__, fromLast = TRUE), , drop = FALSE]
    
    # manter colunas originais + novas; remover key__ antes de salvar
    merged$key__ <- NULL
    
    readr::write_csv(merged, hashes_path)
  } else {
    readr::write_csv(df_new, hashes_path)
  }
  
  assert_true(fs::file_exists(hashes_path), "Falha ao atualizar hashes_sha256.csv.")
  invisible(TRUE)
}

get_param <- function(x, dotted_key, default = NULL) {
  parts <- strsplit(dotted_key, "\\.", fixed = FALSE)[[1]]
  cur <- x
  for (p in parts) {
    if (is.list(cur) && !is.null(cur[[p]])) cur <- cur[[p]] else return(default)
  }
  cur
}

# ----------------------------
# 2) Validar inputs + carregar params
# ----------------------------
log_msg("Script start")

assert_true(fs::file_exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
params <- yaml::read_yaml(paths$params_yml)

year_min <- suppressWarnings(as.integer(get_param(params, "analysis_year_min", default = 1980)))
year_max <- suppressWarnings(as.integer(get_param(params, "analysis_year_max", default = 2025)))
assert_true(is.finite(year_min) && is.finite(year_max) && year_min <= year_max,
            "analysis_year_min/max inválidos.")

# limiar apenas para diagnóstico (não altera cálculo)
min_cell_size_diag <- suppressWarnings(as.integer(get_param(params, "mncs.min_cell_size_diagnostic", default = 30)))
if (!is.finite(min_cell_size_diag) || min_cell_size_diag < 1) min_cell_size_diag <- 30L

assert_true(fs::file_exists(paths$in_article),
            paste0("article_citations_primary_field.csv não encontrado: ", paths$in_article))

write_report_section("INPUTS & PARAMETERS", c(
  paste0("article_citations_primary_field: ", fs::path_rel(paths$in_article, start = project_root)),
  paste0("analysis_year_min: ", year_min),
  paste0("analysis_year_max: ", year_max),
  paste0("mncs.min_cell_size_diagnostic: ", min_cell_size_diag),
  paste0("quantile_type_p90: 7")
))

# ----------------------------
# 3) Ler e validar esquema
# ----------------------------
A <- readr::read_csv(paths$in_article, show_col_types = FALSE)
assert_true(is.data.frame(A) && nrow(A) > 0, "article_citations_primary_field inválido/0 linhas.")

req_cols <- c("paper_id","year","citations_harmonized","field_id_primary")
missing_cols <- setdiff(req_cols, names(A))
assert_true(length(missing_cols) == 0,
            paste0("Input deve conter colunas mínimas: ", paste(req_cols, collapse = ", "),
                   ". Faltando: ", paste(missing_cols, collapse = ", ")))

A2 <- A %>%
  transmute(
    paper_id = as.character(paper_id),
    year = suppressWarnings(as.integer(year)),
    field_id_primary = as.character(field_id_primary),
    citations_harmonized = suppressWarnings(as.numeric(citations_harmonized))
  )

assert_true(!anyNA(A2$paper_id) && all(nzchar(A2$paper_id)), "paper_id vazio/NA detectado no input.")
assert_true(nrow(A2) == n_distinct(A2$paper_id), "Input deve ter 1 linha por paper_id (violação de unicidade).")

A2 <- A2 %>%
  mutate(
    in_window_by_year = !is.na(year) & year >= year_min & year <= year_max,
    has_primary_field = !is.na(field_id_primary) & nzchar(str_squish(field_id_primary)),
    eligible = in_window_by_year & has_primary_field
  )

n_total <- nrow(A2)
n_out_window <- sum(!A2$in_window_by_year)
n_no_field <- sum(A2$in_window_by_year & !A2$has_primary_field)
n_eligible <- sum(A2$eligible)

assert_true(n_eligible > 0, "Nenhum paper elegível (in-window e com field_id_primary) para construir reference sets.")

write_report_section("ELIGIBILITY COUNTS", c(
  paste0("n_total_papers: ", n_total),
  paste0("n_outside_window_by_year: ", n_out_window),
  paste0("n_in_window_but_missing_primary_field: ", n_no_field),
  paste0("n_eligible_for_reference_sets: ", n_eligible)
))

E <- A2 %>%
  filter(eligible) %>%
  mutate(field_id_primary = str_squish(field_id_primary))

# Mantém hard-check original (espera-se que esteja limpo pelo script anterior)
assert_true(all(is.finite(E$citations_harmonized)), "citations_harmonized contém NA/Inf no conjunto elegível (hard fail).")
assert_true(all(E$citations_harmonized >= 0), "citations_harmonized < 0 detectado (hard fail).")

# ----------------------------
# 4) Construir reference sets (field-year)
# ----------------------------
q90_type <- 7

refsets <- E %>%
  group_by(field_id_primary, year) %>%
  summarise(
    n_papers_cell = n(),
    E_fy = mean(citations_harmonized),
    p90_fy = as.numeric(stats::quantile(citations_harmonized, probs = 0.90, type = q90_type, names = FALSE)),
    .groups = "drop"
  ) %>%
  arrange(field_id_primary, year)

assert_true(nrow(refsets) == n_distinct(paste(refsets$field_id_primary, refsets$year, sep = "||")),
            "Duplicatas detectadas em (field_id_primary, year) em refsets (hard fail).")
assert_true(sum(refsets$n_papers_cell) == n_eligible,
            "Cobertura inconsistente: soma n_papers_cell != n_eligible (hard fail).")

bad_E <- refsets %>% filter(!is.finite(E_fy) | E_fy < 0)
assert_true(nrow(bad_E) == 0, "E_fy inválido (NA/Inf/<0) detectado (hard fail).")

# ----------------------------
# 5) Tabelas diagnósticas suplementares
# ----------------------------
diag <- E %>%
  group_by(field_id_primary, year) %>%
  summarise(
    n_papers_cell = n(),
    mean_cit = mean(citations_harmonized),
    median_cit = median(citations_harmonized),
    sd_cit = stats::sd(citations_harmonized),
    iqr_cit = stats::IQR(citations_harmonized),
    min_cit = min(citations_harmonized),
    max_cit = max(citations_harmonized),
    share_zero_cit = mean(citations_harmonized == 0),
    p90_cit = as.numeric(stats::quantile(citations_harmonized, probs = 0.90, type = q90_type, names = FALSE)),
    flag_small_cell = n() < min_cell_size_diag,
    .groups = "drop"
  ) %>%
  arrange(desc(flag_small_cell), n_papers_cell, field_id_primary, year)

small_cells <- diag %>%
  filter(flag_small_cell) %>%
  arrange(n_papers_cell, field_id_primary, year)

# ----------------------------
# 6) Escrever outputs
# ----------------------------
readr::write_csv(refsets, paths$out_refsets)
readr::write_csv(diag, paths$out_diag)
readr::write_csv(small_cells, paths$out_small)

assert_true(fs::file_exists(paths$out_refsets), "Falha: field_year_reference_sets.csv não foi criado.")
assert_true(fs::file_exists(paths$out_diag), "Falha: TableS23_field_year_cell_diagnostics.csv não foi criado.")
assert_true(fs::file_exists(paths$out_small), "Falha: TableS24_small_cells_field_year_reference_sets.csv não foi criado.")

# ----------------------------
# 7) Report (checks.txt)
# ----------------------------
size_summary <- diag %>%
  summarise(
    n_cells = n(),
    min_n = min(n_papers_cell),
    p25_n = as.numeric(stats::quantile(n_papers_cell, 0.25, type = q90_type, names = FALSE)),
    median_n = median(n_papers_cell),
    p75_n = as.numeric(stats::quantile(n_papers_cell, 0.75, type = q90_type, names = FALSE)),
    max_n = max(n_papers_cell),
    n_small_cells = sum(flag_small_cell),
    share_small_cells = mean(flag_small_cell),
    .groups = "drop"
  )

write_report_section("REFERENCE SETS SUMMARY", c(
  paste0("n_eligible_papers: ", n_eligible),
  paste0("n_cells_field_year: ", size_summary$n_cells),
  paste0("cell_size_min: ", size_summary$min_n),
  paste0("cell_size_p25: ", size_summary$p25_n),
  paste0("cell_size_median: ", size_summary$median_n),
  paste0("cell_size_p75: ", size_summary$p75_n),
  paste0("cell_size_max: ", size_summary$max_n),
  paste0("n_small_cells (n < ", min_cell_size_diag, "): ", size_summary$n_small_cells),
  paste0("share_small_cells: ", round(size_summary$share_small_cells, 6)),
  "",
  paste0("WROTE: ", fs::path_rel(paths$out_refsets, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_diag, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_small, start = project_root))
))

assert_true(fs::file_exists(paths$checks_file), "Falha: checks_file não foi criado.")

# ----------------------------
# 8) Hashes SHA256 + verificação forte
# ----------------------------
hash_targets <- unique(c(
  paths$params_yml,
  paths$in_article,
  paths$out_refsets,
  paths$out_diag,
  paths$out_small,
  paths$log_file,
  paths$checks_file
))
hash_targets <- unique(hash_targets[file.exists(hash_targets)])

update_hashes_protected_dual_schema(project_root, hash_targets, paths$hashes_file, script_id, run_id)

# Verificação forte: hashes contém os outputs críticos (aceita schema legado/canônico)
assert_true(fs::file_exists(paths$hashes_file), "hashes_sha256.csv não existe após update_hashes (hard fail).")
H0 <- suppressWarnings(readr::read_csv(paths$hashes_file,
                                       col_types = readr::cols(.default = readr::col_character()),
                                       show_col_types = FALSE))
key_col <- if ("file_relpath" %in% names(H0)) "file_relpath" else if ("filepath_relativo" %in% names(H0)) "filepath_relativo" else if ("file" %in% names(H0)) "file" else NA_character_
assert_true(!is.na(key_col), "hashes_sha256.csv não contém nenhuma coluna de caminho (file_relpath/filepath_relativo/file).")

critical_files <- c(
  fs::path_rel(paths$out_refsets, start = project_root),
  fs::path_rel(paths$out_diag, start = project_root),
  fs::path_rel(paths$out_small, start = project_root),
  fs::path_rel(paths$checks_file, start = project_root)
)

missing_in_hashes <- setdiff(critical_files, H0[[key_col]])
assert_true(length(missing_in_hashes) == 0,
            paste0("hashes_sha256.csv NÃO contém outputs críticos: ",
                   paste(missing_in_hashes, collapse = " | "),
                   " (hard fail)."))

log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: ", script_id, " concluído.")
