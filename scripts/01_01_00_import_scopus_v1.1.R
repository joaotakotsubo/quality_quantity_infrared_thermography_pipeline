############################################################
# 01_01_00_import_scopus_v1.1.4.R
#
# FIX (audit/repro):
# - Hash registry atualizado para o schema canônico:
#     timestamp_utc, file_relpath, sha256, bytes, mtime_utc, script_id
# - NÃO tenta ajustar fuso em logs/checks (Sys.time() puro)
# - sessionInfo gravado em 04_audit/session/
#
# Objetivo:
# - Importar scopus_export.csv e scopus_list.csv (00_raw/scopus)
# - Salvar RDS + tabelas de auditoria (overview + parsing problems + presença de colunas)
# - Gerar logs + checks + sessionInfo + hashes SHA256 (rastro reprodutível)
#
# NÃO faz: joins, dedup, filtros, inferências.
############################################################

options(stringsAsFactors = FALSE)
SCRIPT_ID <- "01_01_00_import_scopus_v1.1.4"

# ----------------------------
# 0) Dependências
# ----------------------------
required_pkgs <- c("fs", "yaml", "readr", "digest")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing packages: ", paste(missing_pkgs, collapse = ", "),
       "\nInstall and re-run. Hard fail.", call. = FALSE)
}
library(fs)
library(yaml)
library(readr)
library(digest)

# ----------------------------
# 1) Project root (parametrizado)
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = "")
if (!nzchar(project_root)) project_root <- "/Users/joaoalbertoribeiro/Desktop/Scient_Audit"
project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)

p <- function(...) file.path(project_root, ...)

# ----------------------------
# 2) Diretórios + paths padrão
# ----------------------------
dir_needed <- c(
  p("02_intermediate"),
  p("04_audit","logs"),
  p("04_audit","reports"),
  p("04_audit","hashes"),
  p("04_audit","hashes","backups"),
  p("04_audit","session")
)
invisible(lapply(dir_needed, function(d) if (!dir.exists(d)) dir.create(d, recursive=TRUE, showWarnings=FALSE)))

params_path <- p("01_config","params.yml")

log_path    <- p("04_audit","logs",    paste0(SCRIPT_ID, ".log"))
checks_path <- p("04_audit","reports", paste0(SCRIPT_ID, "_checks.txt"))
sess_path   <- p("04_audit","session", paste0(SCRIPT_ID, "_sessionInfo.txt"))
hash_registry_path <- p("04_audit","hashes","hashes_sha256.csv")

# zera log/checks a cada execução
writeLines(character(), log_path, useBytes = TRUE)
writeLines(character(), checks_path, useBytes = TRUE)

log_msg <- function(...) {
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")   # sem mexer em fuso
  msg <- paste0("[", ts, "] ", paste0(..., collapse=""))
  cat(msg, "\n")
  cat(msg, "\n", file=log_path, append=TRUE)
}
write_checks <- function(lines) writeLines(lines, con=checks_path, useBytes=TRUE)

stop_logged <- function(message) { log_msg("CRITICAL FAIL: ", message); stop(message, call.=FALSE) }
assert_true  <- function(cond, msg) if (!isTRUE(cond)) stop_logged(msg)

log_msg("Starting ", SCRIPT_ID)
log_msg("Project root: ", project_root)

# ----------------------------
# 3) Ler params.yml (schema atual: inputs.*)
# ----------------------------
assert_true(file.exists(params_path), paste0("params.yml not found: ", params_path))
params <- tryCatch(yaml::read_yaml(params_path),
                   error = function(e) stop_logged(paste0("Failed reading params.yml: ", conditionMessage(e))))

get_param <- function(x, dotted_key) {
  parts <- strsplit(dotted_key, "\\.", fixed = FALSE)[[1]]
  cur <- x
  for (pp in parts) {
    if (is.list(cur) && !is.null(cur[[pp]])) cur <- cur[[pp]] else return(NULL)
  }
  cur
}

scopus_export_rel <- get_param(params, "inputs.scopus_export_csv")
scopus_list_rel   <- get_param(params, "inputs.scopus_list_csv")

assert_true(is.character(scopus_export_rel) && nzchar(scopus_export_rel), "params: inputs.scopus_export_csv ausente/vazio.")
assert_true(is.character(scopus_list_rel) && nzchar(scopus_list_rel),     "params: inputs.scopus_list_csv ausente/vazio.")

scopus_export_path <- normalizePath(file.path(project_root, scopus_export_rel), winslash = "/", mustWork = FALSE)
scopus_list_path   <- normalizePath(file.path(project_root, scopus_list_rel),   winslash = "/", mustWork = FALSE)

assert_true(file.exists(scopus_export_path), paste0("Scopus export não encontrado: ", scopus_export_path))
assert_true(file.exists(scopus_list_path),   paste0("Scopus list não encontrado: ", scopus_list_path))

log_msg("scopus_export_path: ", scopus_export_path)
log_msg("scopus_list_path: ", scopus_list_path)

# ----------------------------
# 4) Importar (capturando parsing problems)
# ----------------------------
read_csv_auditable <- function(path) {
  df <- tryCatch(
    readr::read_csv(path, show_col_types = FALSE, progress = FALSE, guess_max = 10000),
    error = function(e) stop_logged(paste0("Falha ao ler CSV: ", path, " | ", conditionMessage(e)))
  )
  prob <- readr::problems(df)
  if (is.null(prob) || nrow(prob) == 0) {
    prob <- data.frame(
      row = integer(),
      col = character(),
      expected = character(),
      actual = character(),
      file = character(),
      stringsAsFactors = FALSE
    )
  } else {
    prob <- as.data.frame(prob, stringsAsFactors = FALSE)
  }
  list(df = df, problems = prob)
}

res_export <- read_csv_auditable(scopus_export_path)
res_list   <- read_csv_auditable(scopus_list_path)

sc_export <- res_export$df
sc_list   <- res_list$df

assert_true(is.data.frame(sc_export) && nrow(sc_export) > 0, "scopus_export importado com 0 linhas.")
assert_true(is.data.frame(sc_list)   && nrow(sc_list) > 0,   "scopus_list importado com 0 linhas.")

# ----------------------------
# 5) Outputs (RDS + auditoria)
# ----------------------------
out_export_rds <- p("02_intermediate","scopus_export_imported.rds")
out_list_rds   <- p("02_intermediate","scopus_list_imported.rds")
saveRDS(sc_export, out_export_rds)
saveRDS(sc_list,   out_list_rds)

out_prob_export <- p("02_intermediate","TableS1_scopus_export_parsing_problems.csv")
out_prob_list   <- p("02_intermediate","TableS1_scopus_list_parsing_problems.csv")
readr::write_csv(res_export$problems, out_prob_export, na = "")
readr::write_csv(res_list$problems,   out_prob_list,   na = "")

n_prob_export <- nrow(res_export$problems)
n_prob_list   <- nrow(res_list$problems)

overview <- data.frame(
  dataset = c("scopus_export", "scopus_list"),
  n_rows = c(nrow(sc_export), nrow(sc_list)),
  n_cols = c(ncol(sc_export), ncol(sc_list)),
  n_parsing_problems = c(n_prob_export, n_prob_list),
  bytes_input = c(fs::file_info(scopus_export_path)$size, fs::file_info(scopus_list_path)$size),
  stringsAsFactors = FALSE
)
out_overview <- p("02_intermediate","TableS1_scopus_import_overview.csv")
readr::write_csv(overview, out_overview, na = "")

required_scopus_fields <- c(
  "EID", "Title", "Year", "Source title", "Document Type", "Cited by",
  "DOI", "Affiliations", "Authors with affiliations", "Abstract", "Author Keywords"
)
presence <- data.frame(
  field = required_scopus_fields,
  present_in_scopus_export = required_scopus_fields %in% names(sc_export),
  stringsAsFactors = FALSE
)
out_presence <- p("02_intermediate","TableS1_scopus_export_columns_presence.csv")
readr::write_csv(presence, out_presence, na = "")

# checks críticos de outputs
assert_true(file.exists(out_export_rds), "Falha: scopus_export_imported.rds não foi criado.")
assert_true(file.exists(out_list_rds),   "Falha: scopus_list_imported.rds não foi criado.")
assert_true(file.exists(out_overview),   "Falha: TableS1_scopus_import_overview.csv não foi criado.")
assert_true(file.exists(out_prob_export),"Falha: TableS1_scopus_export_parsing_problems.csv não foi criado.")
assert_true(file.exists(out_prob_list),  "Falha: TableS1_scopus_list_parsing_problems.csv não foi criado.")
assert_true(file.exists(out_presence),   "Falha: TableS1_scopus_export_columns_presence.csv não foi criado.")

# ----------------------------
# 6) Checks report + sessionInfo
# ----------------------------
checks <- c(
  paste0("SCRIPT_ID: ", SCRIPT_ID),
  paste0("PROJECT_ROOT: ", project_root),
  "",
  "INPUTS:",
  paste0(" - params.yml: ", params_path),
  paste0(" - scopus_export: ", scopus_export_path),
  paste0(" - scopus_list:   ", scopus_list_path),
  "",
  "IMPORT SUMMARY:",
  paste0(" - scopus_export: n_rows=", nrow(sc_export), " | n_cols=", ncol(sc_export), " | parsing_problems=", n_prob_export),
  paste0(" - scopus_list:   n_rows=", nrow(sc_list),   " | n_cols=", ncol(sc_list),   " | parsing_problems=", n_prob_list),
  "",
  "MINIMAL FIELD PRESENCE (scopus_export):",
  paste(capture.output(print(presence, row.names=FALSE)), collapse="\n"),
  "",
  "OUTPUTS (02_intermediate):",
  paste0(" - ", out_export_rds),
  paste0(" - ", out_list_rds),
  paste0(" - ", out_overview),
  paste0(" - ", out_prob_export),
  paste0(" - ", out_prob_list),
  paste0(" - ", out_presence),
  "",
  "HARD CHECKS: OK"
)
write_checks(checks)
writeLines(capture.output(sessionInfo()), con=sess_path, useBytes=TRUE)

# ----------------------------
# 7) Hash registry (schema canônico)
# ----------------------------
sha256_file <- function(path){
  assert_true(file.exists(path), paste0("Hash target missing: ", path))
  digest(file=path, algo="sha256", serialize=FALSE)
}

update_hash_registry <- function(files_abs, registry_path){
  files_abs <- normalizePath(files_abs, winslash="/", mustWork=FALSE)
  files_abs <- files_abs[file.exists(files_abs)]
  if (length(files_abs)==0) return(invisible(NULL))
  
  # backup
  if (file.exists(registry_path)) {
    tsb <- format(as.POSIXct(Sys.time(), tz="UTC"), "%Y%m%dT%H%M%SZ", tz="UTC")
    backup_path <- file.path(dirname(registry_path), "backups", paste0("hashes_sha256_backup_", tsb, ".csv"))
    ok <- file.copy(registry_path, backup_path, overwrite = FALSE)
    if (isTRUE(ok)) log_msg("Backed up hash registry to: ", backup_path)
  }
  
  # relpath
  escape_root <- gsub("([\\^\\$\\.|\\+\\(\\)\\[\\]\\{\\}\\\\])","\\\\\\1", project_root)
  relpath <- function(f) sub(paste0("^", escape_root, "/?"), "", f)
  
  now_utc <- format(as.POSIXct(Sys.time(), tz="UTC"), "%Y-%m-%dT%H:%M:%SZ", tz="UTC")
  
  df_new <- data.frame(
    timestamp_utc = now_utc,
    file_relpath  = vapply(files_abs, relpath, character(1)),
    sha256        = vapply(files_abs, sha256_file, character(1)),
    bytes         = as.character(vapply(files_abs, function(f) as.numeric(file.info(f)$size), numeric(1))),
    mtime_utc     = vapply(files_abs, function(f){
      mt <- file.info(f)$mtime
      format(as.POSIXct(mt, tz="UTC"), "%Y-%m-%dT%H:%M:%SZ", tz="UTC")
    }, character(1)),
    script_id     = SCRIPT_ID,
    stringsAsFactors = FALSE
  )
  
  if (file.exists(registry_path)){
    df_old <- suppressMessages(readr::read_csv(
      registry_path,
      show_col_types = FALSE,
      col_types = readr::cols(.default = readr::col_character())
    ))
    needed <- colnames(df_new)
    for (cc in setdiff(needed, colnames(df_old))) df_old[[cc]] <- NA_character_
    df_old <- df_old[, needed]
    df_old <- df_old[!(df_old$file_relpath %in% df_new$file_relpath), , drop=FALSE]
    df_out <- dplyr::bind_rows(df_old, df_new)
  } else {
    df_out <- df_new
  }
  
  readr::write_csv(df_out, registry_path, na = "")
  invisible(df_new)
}

files_to_hash <- c(
  params_path,
  scopus_export_path, scopus_list_path,
  out_export_rds, out_list_rds, out_overview, out_prob_export, out_prob_list, out_presence,
  log_path, checks_path, sess_path
)

update_hash_registry(files_to_hash, hash_registry_path)
log_msg("Updated hashes registry: ", hash_registry_path)

log_msg("Completed ", SCRIPT_ID)
