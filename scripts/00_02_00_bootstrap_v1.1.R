############################################################
# 00_02_00_bootstrap_v1.1.R
#
# v1.1.1 (hash registry + timezone robust):
#   - Hash registry no schema canônico:
#       timestamp_utc, file_relpath, sha256, bytes, mtime_utc, script_id
#   - Backup automático do hashes_sha256.csv antes de atualizar
#   - Logs/checks em horário local (São Paulo) com fallback seguro (-3h)
#   - UTC como fonte de verdade para auditoria (hash registry)
#
# Objetivo:
#   - Validar/garantir estrutura de diretórios (não recria RAW)
#   - Garantir/normalizar 01_config/params.yml (mínimo canônico para iniciar imports)
#   - Validar inputs staged em 00_raw/**
#   - (Opcional) Validar manifesto do setup (TableS0_raw_copy_manifest.csv), se existir
#   - Registrar sessionInfo em 04_audit/session/
#   - Gerar manifest humano (file_manifest)
#   - Atualizar hash registry (incluindo manifest)
#   - Gerar logs e checks
############################################################

options(stringsAsFactors = FALSE)
SCRIPT_ID <- "00_02_00_bootstrap_v1.1.1"

# ==========================================================
# 0) CONFIGURAÇÃO DO PROJETO (EDITAR SE NECESSÁRIO)
# ==========================================================
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = "")
allow_getwd_fallback <- FALSE

overwrite_params_yml <- FALSE
autofix_invalid_params <- TRUE
validate_raw_copy_manifest_if_present <- TRUE

# Timezone: preferir TZ nomeado; fallback determinístico por offset
TZ_LOCAL <- Sys.getenv("SCIENT_AUDIT_TZ_LOCAL", unset = "America/Sao_Paulo")
TZ_OFFSET_HOURS <- suppressWarnings(as.numeric(Sys.getenv("SCIENT_AUDIT_TZ_OFFSET_HOURS", unset = "-3")))
if (!is.finite(TZ_OFFSET_HOURS)) TZ_OFFSET_HOURS <- -3
TZ_UTC <- "UTC"

# ==========================================================
# 1) DEPENDÊNCIAS (hard fail — auditável)
# ==========================================================
required_pkgs <- c("fs", "yaml", "readr", "digest", "dplyr", "lubridate")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing packages: ", paste(missing_pkgs, collapse=", "),
       "\nInstall and re-run. Hard fail.", call. = FALSE)
}

library(fs)
library(yaml)
library(readr)
library(digest)
library(dplyr)
library(lubridate)

# ==========================================================
# 2) HELPERS: TEMPO (ROBUSTO)
# ==========================================================
now_utc_posix <- function() {
  as.POSIXct(format(Sys.time(), tz = TZ_UTC, usetz = TRUE), tz = TZ_UTC)
}
fmt_utc <- function(t, fmt = "%Y-%m-%dT%H:%M:%SZ") format(t, format = fmt, tz = TZ_UTC)

safe_local_time <- function(t_utc, tz_name = TZ_LOCAL, offset_hours = TZ_OFFSET_HOURS) {
  local_try <- tryCatch({
    t_loc <- as.POSIXct(format(t_utc, tz = tz_name, usetz = TRUE), tz = tz_name)
    if (is.na(t_loc)) stop("TZ conversion produced NA")
    off <- as.numeric(difftime(t_loc, t_utc, units = "hours"))
    list(ok = TRUE, t = t_loc, method = paste0("tz_name:", tz_name), offset_hours = off)
  }, error = function(e) {
    list(ok = FALSE, t = NA, method = paste0("tz_name_failed:", tz_name), offset_hours = NA_real_)
  })
  
  if (isTRUE(local_try$ok) && is.finite(local_try$offset_hours)) {
    if (abs(local_try$offset_hours - offset_hours) <= 1.0) return(local_try)
  }
  
  t_fallback <- t_utc + as.difftime(offset_hours, units = "hours")
  list(ok = TRUE, t = t_fallback,
       method = paste0("fixed_offset:", sprintf("%+.0f", offset_hours)),
       offset_hours = offset_hours)
}

now_local_str <- function(fmt = "%Y-%m-%d %H:%M:%S") {
  t_utc <- now_utc_posix()
  loc <- safe_local_time(t_utc)
  paste0(format(loc$t, format = fmt, tz = TZ_UTC), " (", loc$method, ")")
}

now_utc_str <- function(fmt = "%Y-%m-%dT%H:%M:%SZ") fmt_utc(now_utc_posix(), fmt)

run_id <- now_utc_str("%Y%m%dT%H%M%SZ")

# ==========================================================
# 3) PROJECT ROOT (derivado)
# ==========================================================
if (!nzchar(project_root)) {
  if (isTRUE(allow_getwd_fallback)) {
    project_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  } else {
    stop("project_root vazio. Defina SCIENT_AUDIT_PROJECT_ROOT ou ajuste project_root no script.", call. = FALSE)
  }
}
project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)
if (!dir.exists(project_root)) stop(paste0("project_root não existe: ", project_root), call. = FALSE)
if (file.access(project_root, 2) != 0) stop(paste0("Sem permissão de escrita em project_root: ", project_root), call. = FALSE)

p <- function(...) file.path(project_root, ...)

# ==========================================================
# 4) PATHS (framework)
# ==========================================================
paths <- list(
  raw_scopus    = p("00_raw", "scopus"),
  raw_wos       = p("00_raw", "wos"),
  raw_worldbank = p("00_raw", "worldbank"),
  
  config        = p("01_config"),
  intermediate  = p("02_intermediate"),
  
  out_tables    = p("03_outputs", "tables"),
  out_figures   = p("03_outputs", "figures"),
  out_networks  = p("03_outputs", "networks"),
  out_vosviewer = p("03_outputs", "vosviewer"),
  
  audit_logs    = p("04_audit", "logs"),
  audit_reports = p("04_audit", "reports"),
  audit_hashes  = p("04_audit", "hashes"),
  audit_backups = p("04_audit", "hashes", "backups"),
  audit_session = p("04_audit", "session"),
  
  params_yml = p("01_config", "params.yml"),
  
  log_file      = p("04_audit", "logs",    paste0(SCRIPT_ID, ".log")),
  checks_file   = p("04_audit", "reports", paste0(SCRIPT_ID, "_checks.txt")),
  manifest_file = p("04_audit", "reports", paste0(SCRIPT_ID, "_file_manifest.txt")),
  hashes_file   = p("04_audit", "hashes",  "hashes_sha256.csv"),
  session_file  = p("04_audit", "session", paste0(SCRIPT_ID, "_sessionInfo.txt")),
  
  raw_copy_manifest = p("02_intermediate", "TableS0_raw_copy_manifest.csv")
)

dir_tree <- c(
  paths$raw_scopus, paths$raw_wos, paths$raw_worldbank,
  paths$config, paths$intermediate,
  paths$out_tables, paths$out_figures, paths$out_networks, paths$out_vosviewer,
  paths$audit_logs, paths$audit_reports, paths$audit_hashes, paths$audit_backups, paths$audit_session
)

# ==========================================================
# 5) FUNÇÕES UTILITÁRIAS (LOG, ASSERT, REPORT)
# ==========================================================
ensure_dir <- function(d) if (!fs::dir_exists(d)) fs::dir_create(d, recurse = TRUE)
invisible(lapply(dir_tree, ensure_dir))

log_con <- file(paths$log_file, open = "wt", encoding = "UTF-8")
on.exit({ try(close(log_con), silent = TRUE) }, add = TRUE)

log_msg <- function(...) {
  msg <- paste0("[", now_local_str(), "] ", paste0(..., collapse = ""))
  cat(msg, "\n")
  cat(msg, "\n", file = log_con, append = TRUE)
}

stop_logged <- function(message) {
  log_msg("CRITICAL FAIL: ", message)
  stop(message, call. = FALSE)
}

assert_true <- function(condition, message) if (!isTRUE(condition)) stop_logged(message)

write_checks <- function(lines) {
  writeLines(lines, con = paths$checks_file, useBytes = TRUE)
}

write_report_section <- function(title, lines, acc) {
  c(acc,
    "",
    paste0("==== ", title, " ===="),
    paste0("Timestamp(local): ", now_local_str()),
    paste0("Timestamp(utc):   ", now_utc_str(), " UTC"),
    paste0("RunID: ", run_id),
    lines)
}

sha256_file <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

# ==========================================================
# 6) PARAM HELPERS (robustos)
# ==========================================================
`%||%` <- function(a, b) if (!is.null(a)) a else b

get_param <- function(x, dotted_key) {
  parts <- strsplit(dotted_key, "\\.")[[1]]
  cur <- x
  for (pp in parts) {
    if (is.list(cur) && !is.null(cur[[pp]])) cur <- cur[[pp]] else return(NULL)
  }
  cur
}

set_param <- function(x, dotted_key, value) {
  parts <- strsplit(dotted_key, "\\.")[[1]]
  cur <- x
  ref <- cur
  # cria caminho iterativamente
  for (i in seq_along(parts)) {
    k <- parts[i]
    if (i == length(parts)) {
      ref[[k]] <- value
    } else {
      if (is.null(ref[[k]]) || !is.list(ref[[k]])) ref[[k]] <- list()
      ref <- ref[[k]]
    }
  }
  cur
}

missing_required_keys <- function(p, keys) {
  out <- character(0)
  for (k in keys) if (is.null(get_param(p, k))) out <- c(out, k)
  out
}

backup_params_yml <- function() {
  if (fs::file_exists(paths$params_yml)) {
    bkp <- file.path(paths$audit_reports, paste0("00_02_00_params_backup_", run_id, ".yml"))
    fs::file_copy(paths$params_yml, bkp, overwrite = FALSE)
    log_msg("BACKUP params.yml -> ", bkp)
    bkp
  } else {
    NA_character_
  }
}

write_params_yml <- function(pobj) {
  writeLines(yaml::as.yaml(pobj), con = paths$params_yml, useBytes = TRUE)
  assert_true(fs::file_exists(paths$params_yml), paste0("Falha ao escrever params.yml: ", paths$params_yml))
  log_msg("WROTE params.yml: ", paths$params_yml)
}

read_params_safe <- function() {
  tryCatch(yaml::read_yaml(paths$params_yml),
           error = function(e) stop_logged(paste0("Falha ao ler params.yml: ", conditionMessage(e))))
}

# ==========================================================
# 7) HASH REGISTRY (schema canônico)
# ==========================================================
sha256_registry_update <- function(files_abs, registry_path) {
  files_abs <- normalizePath(files_abs, winslash = "/", mustWork = FALSE)
  files_abs <- files_abs[file.exists(files_abs)]
  if (length(files_abs) == 0) return(invisible(NULL))
  
  ensure_dir(dirname(registry_path))
  ensure_dir(paths$audit_backups)
  
  if (file.exists(registry_path)) {
    tsb <- now_utc_str("%Y%m%dT%H%M%SZ")
    backup_path <- file.path(paths$audit_backups, paste0("hashes_sha256_backup_", tsb, ".csv"))
    ok <- file.copy(registry_path, backup_path, overwrite = FALSE)
    if (isTRUE(ok)) log_msg("Backed up hash registry to: ", backup_path)
  }
  
  escape_root <- gsub("([\\^\\$\\.|\\+\\(\\)\\[\\]\\{\\}\\\\])","\\\\\\1", project_root)
  relpath <- function(f) sub(paste0("^", escape_root, "/?"), "", f)
  
  info <- file.info(files_abs)
  
  df_new <- data.frame(
    timestamp_utc = as.character(now_utc_str()),
    file_relpath  = vapply(files_abs, relpath, character(1)),
    sha256        = vapply(files_abs, sha256_file, character(1)),
    bytes         = as.character(as.numeric(info$size)),
    mtime_utc     = vapply(files_abs, function(f){
      mt <- file.info(f)$mtime
      as.character(format(with_tz(mt, tzone="UTC"), "%Y-%m-%dT%H:%M:%SZ"))
    }, character(1)),
    script_id     = SCRIPT_ID,
    stringsAsFactors = FALSE
  )
  
  needed <- c("timestamp_utc","file_relpath","sha256","bytes","mtime_utc","script_id")
  
  if (file.exists(registry_path)) {
    df_old <- suppressMessages(readr::read_csv(
      registry_path,
      show_col_types = FALSE,
      col_types = readr::cols(.default = readr::col_character())
    ))
    for (cc in setdiff(needed, names(df_old))) df_old[[cc]] <- NA_character_
    df_old <- df_old[, needed, drop = FALSE]
    df_old <- df_old[!(df_old$file_relpath %in% df_new$file_relpath), , drop = FALSE]
    df_out <- dplyr::bind_rows(df_old, df_new)
  } else {
    df_out <- df_new
  }
  
  df_out <- df_out[, needed, drop = FALSE]
  readr::write_csv(df_out, registry_path, na = "")
  invisible(df_new)
}

# ==========================================================
# 8) START
# ==========================================================
checks_acc <- character(0)

log_msg("Starting ", SCRIPT_ID)
log_msg("project_root: ", project_root)
log_msg("RunID(UTC): ", run_id)
log_msg("Time now (local): ", now_local_str(), " | (utc): ", now_utc_str())
log_msg("TZ_LOCAL preference: ", TZ_LOCAL, " | fixed offset hours: ", TZ_OFFSET_HOURS)
log_msg("Sys.timezone(): ", Sys.timezone(), " | Sys.getenv('TZ'): ", Sys.getenv("TZ"))
log_msg("overwrite_params_yml: ", overwrite_params_yml)
log_msg("autofix_invalid_params: ", autofix_invalid_params)
log_msg("validate_raw_copy_manifest_if_present: ", validate_raw_copy_manifest_if_present)

missing_dirs <- dir_tree[!vapply(dir_tree, fs::dir_exists, logical(1))]
assert_true(length(missing_dirs) == 0,
            paste0("Diretórios não criados/existentes: ", paste(missing_dirs, collapse = ", ")))

checks_acc <- write_report_section(
  "CHECKS - Directory structure",
  c(
    paste0("project_root: ", project_root),
    paste0("N directories expected: ", length(dir_tree)),
    paste0("N directories missing: ", length(missing_dirs)),
    if (length(missing_dirs) > 0) paste0("Missing: ", paste(missing_dirs, collapse = " | ")) else "OK: all directories exist."
  ),
  checks_acc
)

# ==========================================================
# 9) PARAMS.YML mínimo canônico (sem destruir configs existentes)
# ==========================================================
ensure_dir(paths$config)

params_min_template <- list(
  project_root = project_root,
  created_at_local = now_local_str("%Y-%m-%d %H:%M:%S"),
  created_at_utc   = now_utc_str(),
  notes = "Minimum params for bootstrap and ingestion. Analytic settings aligned to Data and Methods.",
  period = list(analytic_start = 1980, analytic_end = 2025, retain_out_of_period_records = TRUE),
  inclusion = list(
    doc_types = list(
      wos = c("Article", "Review"),
      scopus_doctype = c("ar", "re"),
      scopus_note_article_in_press = TRUE
    )
  ),
  inputs = list(
    scopus_export_csv = "00_raw/scopus/scopus_export.csv",
    scopus_list_csv   = "00_raw/scopus/scopus_list.csv",
    wos_txt_dir       = "00_raw/wos",
    worldbank_country_income = "00_raw/worldbank/country_income_clean.csv"
  ),
  reproducibility = list(set_seed = TRUE, seed = 12345)
)

required_keys <- c(
  "period.analytic_start", "period.analytic_end", "period.retain_out_of_period_records",
  "inputs.scopus_export_csv", "inputs.scopus_list_csv",
  "inputs.wos_txt_dir", "inputs.worldbank_country_income",
  "inclusion.doc_types.wos", "inclusion.doc_types.scopus_doctype"
)

if (!fs::file_exists(paths$params_yml)) {
  write_params_yml(params_min_template)
  checks_acc <- write_report_section("OUTPUTS - params.yml",
                                     c(paste0("WROTE (new): ", fs::path_rel(paths$params_yml, start = project_root))),
                                     checks_acc)
} else if (isTRUE(overwrite_params_yml)) {
  bkp <- backup_params_yml()
  write_params_yml(params_min_template)
  checks_acc <- write_report_section("OUTPUTS - params.yml",
                                     c(paste0("BACKUP: ", fs::path_rel(bkp, start = project_root)),
                                       paste0("WROTE (overwrite): ", fs::path_rel(paths$params_yml, start = project_root))),
                                     checks_acc)
} else {
  log_msg("params.yml existe. overwrite_params_yml=FALSE -> validar/patch se necessário.")
}

params <- read_params_safe()

head_lines <- tryCatch(readLines(paths$params_yml, warn = FALSE, n = 180), error = function(e) character())
checks_acc <- write_report_section("DIAGNOSTIC - params.yml (first 180 lines)", head_lines, checks_acc)

miss <- missing_required_keys(params, required_keys)
if (length(miss) > 0) {
  log_msg("DIAGNOSTIC: params.yml faltando chaves mínimas: ", paste(miss, collapse = ", "))
  if (isTRUE(autofix_invalid_params)) {
    bkp <- backup_params_yml()
    patched <- params
    for (k in miss) {
      v <- get_param(params_min_template, k)
      assert_true(!is.null(v), paste0("Erro interno: template não possui a chave mínima ", k))
      patched <- set_param(patched, k, v)
    }
    if (is.null(patched$project_root)) patched$project_root <- project_root
    write_params_yml(patched)
    params <- read_params_safe()
    
    miss2 <- missing_required_keys(params, required_keys)
    assert_true(length(miss2) == 0,
                paste0("Falha crítica: após patch, params.yml ainda faltando chaves: ", paste(miss2, collapse = ", ")))
    
    checks_acc <- write_report_section("AUDIT - params.yml patched",
                                       c(paste0("BACKUP: ", fs::path_rel(bkp, start = project_root)),
                                         "PATCH APPLIED (only missing minimum keys added):",
                                         paste0(" - ", miss)),
                                       checks_acc)
  } else {
    stop_logged(paste0("params.yml faltando chaves mínimas: ", paste(miss, collapse = ", "),
                       ". Corrija manualmente ou habilite autofix_invalid_params=TRUE."))
  }
}

analytic_start <- as.integer(get_param(params, "period.analytic_start"))
analytic_end   <- as.integer(get_param(params, "period.analytic_end"))
retain_oop     <- get_param(params, "period.retain_out_of_period_records")

assert_true(analytic_start == 1980 && analytic_end == 2025,
            paste0("params.yml: período analítico deve ser 1980–2025. Encontrado: ",
                   analytic_start, "–", analytic_end, "."))

scopus_export_rel <- get_param(params, "inputs.scopus_export_csv")
scopus_list_rel   <- get_param(params, "inputs.scopus_list_csv")
wos_dir_rel       <- get_param(params, "inputs.wos_txt_dir")
wb_rel            <- get_param(params, "inputs.worldbank_country_income")

scopus_export_path <- normalizePath(file.path(project_root, scopus_export_rel), winslash = "/", mustWork = FALSE)
scopus_list_path   <- normalizePath(file.path(project_root, scopus_list_rel),   winslash = "/", mustWork = FALSE)
wos_dir_path       <- normalizePath(file.path(project_root, wos_dir_rel),       winslash = "/", mustWork = FALSE)
wb_path            <- normalizePath(file.path(project_root, wb_rel),            winslash = "/", mustWork = FALSE)

assert_true(fs::file_exists(scopus_export_path), paste0("Input Scopus export não encontrado: ", scopus_export_path))
assert_true(fs::file_exists(scopus_list_path),   paste0("Input Scopus list não encontrado: ", scopus_list_path))
assert_true(fs::dir_exists(wos_dir_path),        paste0("Diretório WoS não encontrado: ", wos_dir_path))
assert_true(fs::file_exists(wb_path),            paste0("Input WorldBank não encontrado: ", wb_path))

# arquivos não podem ter 0 bytes
assert_true(fs::file_info(scopus_export_path)$size > 0, "Scopus export com 0 bytes.")
assert_true(fs::file_info(scopus_list_path)$size > 0,   "Scopus list com 0 bytes.")
assert_true(fs::file_info(wb_path)$size > 0,            "WorldBank input com 0 bytes.")

wos_files <- fs::dir_ls(wos_dir_path, recurse = FALSE, type = "file", glob = "*.txt")
assert_true(length(wos_files) > 0, paste0("Diretório WoS sem arquivos .txt: ", wos_dir_path))
assert_true(all(fs::file_info(wos_files)$size > 0), "Pelo menos um arquivo WoS .txt está com 0 bytes.")

checks_acc <- write_report_section(
  "CHECKS - params.yml validation",
  c(
    "OK: params.yml lido e validado (mínimo canônico para iniciar imports).",
    paste0("period analytic: ", analytic_start, "–", analytic_end),
    paste0("retain_out_of_period_records: ", retain_oop),
    paste0("inputs.scopus_export_csv: ", scopus_export_rel),
    paste0("inputs.scopus_list_csv:   ", scopus_list_rel),
    paste0("inputs.wos_txt_dir:       ", wos_dir_rel, " (", length(wos_files), " .txt)"),
    paste0("inputs.worldbank_country_income: ", wb_rel)
  ),
  checks_acc
)

# ==========================================================
# 10) (OPCIONAL) validar manifesto do setup (TableS0...)
# ==========================================================
if (isTRUE(validate_raw_copy_manifest_if_present) && fs::file_exists(paths$raw_copy_manifest)) {
  log_msg("Validando manifesto do setup: ", paths$raw_copy_manifest)
  man <- suppressWarnings(readr::read_csv(paths$raw_copy_manifest, show_col_types = FALSE))
  needed_cols <- c("filename", "src", "dst", "status", "bytes_dst")
  miss_cols <- setdiff(needed_cols, names(man))
  assert_true(length(miss_cols) == 0,
              paste0("Manifesto TableS0_raw_copy_manifest.csv sem colunas esperadas: ",
                     paste(miss_cols, collapse = ", ")))
  
  dst_exists <- fs::file_exists(man$dst)
  dst_bytes  <- suppressWarnings(fs::file_info(man$dst)$size)
  n_missing_dst <- sum(!dst_exists, na.rm = TRUE)
  n_zero_bytes  <- sum(dst_exists & (is.na(dst_bytes) | dst_bytes <= 0), na.rm = TRUE)
  
  assert_true(n_missing_dst == 0,
              paste0("Manifesto indica destinos ausentes: N=", n_missing_dst,
                     ". Ex.: ", paste(head(man$dst[!dst_exists], 3), collapse = " | ")))
  assert_true(n_zero_bytes == 0,
              paste0("Manifesto indica destinos com bytes <= 0: N=", n_zero_bytes,
                     ". Ex.: ", paste(head(man$dst[dst_exists & (is.na(dst_bytes) | dst_bytes <= 0)], 3), collapse = " | ")))
  
  checks_acc <- write_report_section(
    "CHECKS - TableS0_raw_copy_manifest (setup)",
    c(
      paste0("Manifest present: ", fs::path_rel(paths$raw_copy_manifest, start = project_root)),
      paste0("N rows: ", nrow(man)),
      paste0("N dst missing: ", n_missing_dst),
      paste0("N dst zero-bytes: ", n_zero_bytes),
      "OK: manifesto consistente com staged RAW."
    ),
    checks_acc
  )
} else {
  checks_acc <- write_report_section(
    "CHECKS - TableS0_raw_copy_manifest (setup)",
    c(if (fs::file_exists(paths$raw_copy_manifest)) {
      "Manifest exists but validation disabled (validate_raw_copy_manifest_if_present=FALSE)."
    } else {
      "Manifest not found (ok)."
    }),
    checks_acc
  )
}

# ==========================================================
# 11) sessionInfo (audit)
# ==========================================================
session_lines <- c(
  paste0("SCRIPT_ID: ", SCRIPT_ID),
  paste0("Captured at (local): ", now_local_str()),
  paste0("Captured at (utc):   ", now_utc_str(), " UTC"),
  paste0("RunID: ", run_id),
  paste0("project_root: ", project_root),
  "",
  capture.output(sessionInfo())
)
writeLines(session_lines, con = paths$session_file, useBytes = TRUE)
assert_true(fs::file_exists(paths$session_file), "Falha ao escrever sessionInfo do bootstrap.")

checks_acc <- write_report_section("OUTPUTS - session",
                                   c(paste0("WROTE: ", fs::path_rel(paths$session_file, start = project_root))),
                                   checks_acc)

# ==========================================================
# 12) manifest humano (ANTES DO HASHING)
# ==========================================================
manifest_lines <- c(
  "file_manifest",
  paste0("SCRIPT_ID: ", SCRIPT_ID),
  paste0("Generated at (local): ", now_local_str()),
  paste0("Generated at (utc):   ", now_utc_str(), " UTC"),
  paste0("RunID: ", run_id),
  "",
  "Resolved inputs:",
  paste0(" - scopus_export: ", fs::path_rel(scopus_export_path, start = project_root)),
  paste0(" - scopus_list:   ", fs::path_rel(scopus_list_path, start = project_root)),
  paste0(" - worldbank:     ", fs::path_rel(wb_path, start = project_root)),
  paste0(" - wos dir:       ", fs::path_rel(wos_dir_path, start = project_root)),
  paste0(" - wos txt files: ", length(wos_files))
)
writeLines(manifest_lines, con = paths$manifest_file, useBytes = TRUE)
assert_true(fs::file_exists(paths$manifest_file), "Falha ao escrever manifest_file do bootstrap.")

checks_acc <- write_report_section("OUTPUTS - file manifest",
                                   c(paste0("WROTE: ", fs::path_rel(paths$manifest_file, start = project_root))),
                                   checks_acc)

# ==========================================================
# 13) Hash registry (schema canônico; inclui outputs do bootstrap)
# ==========================================================
raw_files <- fs::dir_ls(p("00_raw"), recurse = TRUE, type = "file")
assert_true(length(raw_files) > 0, "Nenhum arquivo detectado em 00_raw/** (hashes não podem ser calculados).")

config_files <- fs::dir_ls(paths$config, recurse = TRUE, type = "file")

hash_targets <- unique(c(
  raw_files,
  config_files,
  if (fs::file_exists(paths$raw_copy_manifest)) paths$raw_copy_manifest else character(0),
  paths$params_yml,
  paths$session_file,
  paths$log_file,
  paths$checks_file,
  paths$manifest_file
))

df_new <- sha256_registry_update(hash_targets, paths$hashes_file)
assert_true(fs::file_exists(paths$hashes_file), "Falha ao escrever/atualizar hashes_sha256.csv")

checks_acc <- write_report_section(
  "OUTPUTS - hashes",
  c(
    paste0("N hashed targets (this run): ", if (is.null(df_new)) 0 else nrow(df_new)),
    paste0("UPDATED: ", fs::path_rel(paths$hashes_file, start = project_root))
  ),
  checks_acc
)

# ==========================================================
# 14) SUMMARY FINAL
# ==========================================================
checks_acc <- write_report_section(
  "SUMMARY",
  c(
    "OK: Bootstrap concluído (sem módulos analíticos).",
    paste0("params.yml: ", fs::path_rel(paths$params_yml, start = project_root)),
    paste0("WoS txt count: ", length(wos_files)),
    paste0("Session file: ", fs::path_rel(paths$session_file, start = project_root)),
    paste0("Manifest file: ", fs::path_rel(paths$manifest_file, start = project_root)),
    paste0("Hashes file: ", fs::path_rel(paths$hashes_file, start = project_root)),
    paste0("Log file: ", fs::path_rel(paths$log_file, start = project_root)),
    paste0("Checks file: ", fs::path_rel(paths$checks_file, start = project_root))
  ),
  checks_acc
)

write_checks(checks_acc)
log_msg("WROTE checks: ", paths$checks_file)
log_msg("Completed ", SCRIPT_ID)
