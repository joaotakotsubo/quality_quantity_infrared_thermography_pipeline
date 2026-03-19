############################################################
# 01_02_00_import_wos_v1.1.1.R  (artefatos mantidos como v1.1)
#
# OBJETIVO (inalterado):
#   - Importar WoS Core Collection (.txt em 00_raw/wos/)
#   - Converter para data.frame (bibliometrix::convert2df)
#   - Concatenar lotes (rbind robusto)
#   - Auditoria: overview por arquivo + presença de colunas críticas
#   - (Opcional) Cross-check readFiles()+convert2df() NÃO-CRÍTICO
#   - Atualizar hashes SHA256 (COM PROTEÇÃO DE SCHEMA/LEGADO)
#
# IMPORTANTE (conforme pedido):
#   - NÃO mexe na “estrutura analítica” já validada.
#   - A mudança é focada no REGISTRO DE HASHES: aceitar schema legado/variantes
#     sem quebrar, padronizando internamente antes de escrever.
#   - Timestamp do LOG/CHECKS fica “como sempre” (Sys.time() local, sem ajustes).
############################################################

options(stringsAsFactors = FALSE)

# ==========================================================
# 0) Identidade (apenas auditoria)
# ==========================================================
SCRIPT_ID <- "01_02_00_import_wos_v1.1"
RUN_ID <- format(Sys.time(), "%Y%m%d_%H%M%S")

# ==========================================================
# 1) Dependências (com proteção opcional contra install surpresa)
# ==========================================================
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
install_if_missing(c("fs", "yaml", "readr", "digest", "dplyr", "stringr", "bibliometrix"))

library(fs)
library(yaml)
library(readr)
library(digest)
library(dplyr)
library(stringr)
library(bibliometrix)

# ==========================================================
# 2) Config local
# ==========================================================
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = "/Users/joaoalbertoribeiro/Desktop/Scient_Audit")

# Cross-check alinhado ao Methods (NÃO crítico)
do_readFiles_crosscheck <- TRUE

# ==========================================================
# 3) Paths
# ==========================================================
project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)

paths <- list(
  params_yml    = file.path(project_root, "01_config", "params.yml"),
  intermediate  = file.path(project_root, "02_intermediate"),
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  audit_hashes_backups = file.path(project_root, "04_audit", "hashes", "backups"),
  
  # artefatos MANTIDOS como v1.1 (para não quebrar pipeline)
  log_file    = file.path(project_root, "04_audit", "logs",    "01_02_00_import_wos_v1.1.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "01_02_00_import_wos_v1.1_checks.txt"),
  hashes_file = file.path(project_root, "04_audit", "hashes",  "hashes_sha256.csv")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)

ensure_dir(paths$intermediate)
ensure_dir(paths$audit_logs)
ensure_dir(paths$audit_reports)
ensure_dir(paths$audit_hashes)
ensure_dir(paths$audit_hashes_backups)

# zera log/checks a cada execução
writeLines(character(), paths$log_file, useBytes = TRUE)
writeLines(character(), paths$checks_file, useBytes = TRUE)

# ==========================================================
# 4) Logging + helpers
# ==========================================================
ts <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")  # manter “como estava antes”
log_msg <- function(...) {
  msg <- paste0("[", ts(), "] ", paste0(..., collapse = ""))
  cat(msg, "\n")
  cat(msg, "\n", file = paths$log_file, append = TRUE)
}
stop_logged <- function(message) {
  log_msg("CRITICAL FAIL: ", message)
  stop(message, call. = FALSE)
}
assert_true <- function(cond, msg) if (!isTRUE(cond)) stop_logged(msg)

write_report_section <- function(title, lines) {
  hdr <- c(
    "",
    paste0("==== ", title, " ===="),
    paste0("Timestamp: ", ts()),
    paste0("RunID: ", RUN_ID)
  )
  cat(paste0(hdr, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
  cat(paste0(lines, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
}

sha256_file <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

get_param <- function(x, dotted_key) {
  parts <- strsplit(dotted_key, "\\.", fixed = FALSE)[[1]]
  cur <- x
  for (p in parts) {
    if (is.list(cur) && !is.null(cur[[p]])) cur <- cur[[p]] else return(NULL)
  }
  cur
}

rbind_align_cols <- function(a, b) {
  stopifnot(is.data.frame(a), is.data.frame(b))
  cols <- union(names(a), names(b))
  
  add_missing <- function(df, cols_all) {
    miss <- setdiff(cols_all, names(df))
    if (length(miss) > 0) for (m in miss) df[[m]] <- NA
    df[, cols_all, drop = FALSE]
  }
  
  a2 <- add_missing(a, cols)
  b2 <- add_missing(b, cols)
  
  for (cn in cols) {
    if (is.factor(a2[[cn]])) a2[[cn]] <- as.character(a2[[cn]])
    if (is.factor(b2[[cn]])) b2[[cn]] <- as.character(b2[[cn]])
  }
  rbind(a2, b2)
}

# ==========================================================
# 5) PROTEÇÃO: atualização de hash registry aceitando schemas legados
# ==========================================================
normalize_hash_registry <- function(df) {
  if (!is.data.frame(df)) return(data.frame())
  
  nms <- names(df)
  
  # mapeia variantes conhecidas -> canônico
  rename_map <- list(
    file_relpath = c("file_relpath", "filepath_relativo", "filepath_relative", "path_rel", "relpath"),
    sha256       = c("sha256", "hash", "sha", "sha_256"),
    bytes        = c("bytes", "size", "filesize"),
    mtime_utc    = c("mtime_utc", "mtime", "modtime", "modification_time"),
    timestamp_utc= c("timestamp_utc", "computed_at", "computedAt", "timestamp", "time_utc"),
    script_id    = c("script_id", "script", "script_name", "scriptid"),
    run_id       = c("run_id", "runid", "run")
  )
  
  pick_first <- function(cands) {
    hit <- intersect(cands, nms)
    if (length(hit) > 0) hit[1] else NA_character_
  }
  
  out <- df
  
  # renomeia quando necessário
  for (target in names(rename_map)) {
    src <- pick_first(rename_map[[target]])
    if (!is.na(src) && src != target) {
      names(out)[names(out) == src] <- target
    }
  }
  
  # garante colunas mínimas
  required <- c("timestamp_utc","file_relpath","sha256","bytes","mtime_utc","script_id")
  for (rc in required) if (!(rc %in% names(out))) out[[rc]] <- NA
  
  # tipos básicos
  out$file_relpath <- as.character(out$file_relpath)
  out$sha256       <- as.character(out$sha256)
  out$bytes        <- suppressWarnings(as.numeric(out$bytes))
  out$mtime_utc    <- as.character(out$mtime_utc)
  out$timestamp_utc<- as.character(out$timestamp_utc)
  out$script_id    <- as.character(out$script_id)
  if ("run_id" %in% names(out)) out$run_id <- as.character(out$run_id)
  
  out
}

update_hash_registry <- function(hashes_file, new_rows_df, backup_dir, run_id) {
  assert_true(is.data.frame(new_rows_df) && nrow(new_rows_df) > 0, "update_hash_registry: new_rows_df vazio.")
  
  # normaliza novas linhas para canônico
  new_norm <- normalize_hash_registry(new_rows_df)
  
  # se arquivo existe, lê e normaliza; se não, cria do zero
  if (fs::file_exists(hashes_file)) {
    old_raw <- suppressWarnings(readr::read_csv(hashes_file, show_col_types = FALSE))
    old_norm <- normalize_hash_registry(old_raw)
    
    # backup antes de escrever
    bkp <- file.path(backup_dir, paste0("hashes_sha256_backup_", format(Sys.time(), "%Y%m%dT%H%M%SZ"), "_", run_id, ".csv"))
    tryCatch(fs::file_copy(hashes_file, bkp, overwrite = FALSE), error = function(e) NULL)
    
    merged <- rbind_align_cols(old_norm, new_norm)
    
    # dedupe determinístico: por file_relpath, manter “mais recente”
    # (ordem: timestamp_utc, depois mtime_utc, depois ordem)
    merged$.ord <- seq_len(nrow(merged))
    merged$timestamp_utc2 <- suppressWarnings(as.POSIXct(merged$timestamp_utc, tz = "UTC"))
    merged$mtime_utc2     <- suppressWarnings(as.POSIXct(merged$mtime_utc, tz = "UTC"))
    
    merged <- merged %>%
      arrange(file_relpath,
              is.na(timestamp_utc2), timestamp_utc2,
              is.na(mtime_utc2), mtime_utc2,
              .ord)
    
    merged <- merged %>%
      group_by(file_relpath) %>%
      slice_tail(n = 1) %>%
      ungroup() %>%
      select(-.ord, -timestamp_utc2, -mtime_utc2)
    
    readr::write_csv(merged, hashes_file)
  } else {
    readr::write_csv(new_norm, hashes_file)
  }
  
  assert_true(fs::file_exists(hashes_file), "Falha ao escrever hashes_sha256.csv.")
  invisible(TRUE)
}

# ==========================================================
# 6) Início
# ==========================================================
log_msg("Script: ", SCRIPT_ID)
log_msg("project_root: ", project_root)
log_msg("do_readFiles_crosscheck: ", do_readFiles_crosscheck)

assert_true(nzchar(project_root), "project_root vazio.")
assert_true(dir.exists(project_root), paste0("project_root não existe: ", project_root))
assert_true(file.access(project_root, 2) == 0, paste0("Sem permissão de escrita em project_root: ", project_root))

# ==========================================================
# 7) Ler params.yml e localizar WoS
# ==========================================================
assert_true(fs::file_exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
params <- tryCatch(yaml::read_yaml(paths$params_yml), error = function(e) stop_logged(conditionMessage(e)))

wos_rel <- get_param(params, "inputs.wos_txt_dir")
assert_true(is.character(wos_rel) && nzchar(wos_rel), "params: inputs.wos_txt_dir ausente/vazio.")

wos_dir <- normalizePath(file.path(project_root, wos_rel), winslash = "/", mustWork = FALSE)
assert_true(fs::dir_exists(wos_dir), paste0("Diretório WoS não encontrado: ", wos_dir))

wos_files <- sort(fs::dir_ls(wos_dir, recurse = FALSE, type = "file", glob = "*.txt"))
assert_true(length(wos_files) > 0, paste0("Nenhum .txt encontrado em: ", wos_dir))

write_report_section("INPUTS", c(
  paste0("params.yml: ", fs::path_rel(paths$params_yml, start = project_root)),
  paste0("wos_dir: ", fs::path_rel(wos_dir, start = project_root)),
  paste0("n_files: ", length(wos_files)),
  "files:",
  paste0(" - ", fs::path_rel(wos_files, start = project_root))
))

# ==========================================================
# 8) Importar cada arquivo (convert2df) + overview por lote
# ==========================================================
overview <- vector("list", length(wos_files))
wos_all <- NULL

for (i in seq_along(wos_files)) {
  f <- wos_files[i]
  log_msg("Importing [", i, "/", length(wos_files), "]: ", f)
  
  df_i <- tryCatch(
    bibliometrix::convert2df(file = f, dbsource = "wos", format = "plaintext"),
    error = function(e) stop_logged(paste0("Falha convert2df (", fs::path_file(f), "): ", conditionMessage(e)))
  )
  
  assert_true(is.data.frame(df_i), paste0("convert2df não retornou data.frame: ", f))
  assert_true(nrow(df_i) > 0, paste0("Arquivo WoS importado com 0 linhas: ", f))
  
  df_i$.wos_file  <- fs::path_file(f)
  df_i$.wos_batch <- i
  
  if (is.null(wos_all)) wos_all <- df_i else wos_all <- rbind_align_cols(wos_all, df_i)
  
  overview[[i]] <- data.frame(
    wos_file = fs::path_file(f),
    batch = i,
    n_rows = nrow(df_i),
    n_cols = ncol(df_i),
    bytes = fs::file_info(f)$size,
    stringsAsFactors = FALSE
  )
}

overview_df <- bind_rows(overview)
assert_true(!is.null(wos_all) && nrow(wos_all) > 0, "Falha crítica: wos_all vazio após importação.")
log_msg("Imported total rows: ", nrow(wos_all), " | total cols: ", ncol(wos_all))

# ==========================================================
# 9) Auditoria de colunas críticas
# ==========================================================
critical_cols <- c("UT", "DI", "PY", "DT", "SO", "TC", "C1", "WC", "SC", "LA")

presence <- data.frame(
  column = critical_cols,
  present = critical_cols %in% names(wos_all),
  n_nonmissing = vapply(critical_cols, function(cn) {
    if (!(cn %in% names(wos_all))) return(NA_integer_)
    x <- wos_all[[cn]]
    sum(!is.na(x) & nzchar(str_squish(as.character(x))))
  }, FUN.VALUE = integer(1)),
  stringsAsFactors = FALSE
)

assert_true(any(presence$column == "UT" & presence$present), "Falha crítica: coluna UT ausente (WoS unique id).")
assert_true(presence$n_nonmissing[presence$column == "UT"] == nrow(wos_all),
            paste0("Falha crítica: UT não está 100% não-missing (n_nonmissing=",
                   presence$n_nonmissing[presence$column == "UT"], " vs nrow=", nrow(wos_all), ")."))

# ==========================================================
# 10) Cross-check Methods (NÃO-crítico)
# ==========================================================
out_crosscheck <- file.path(paths$intermediate, "TableS2_wos_readFiles_crosscheck.csv")
if (isTRUE(do_readFiles_crosscheck)) {
  log_msg("Cross-check: tentando readFiles()+convert2df() (não-crítico).")
  
  crosscheck_status <- "NOT_RUN"
  crosscheck_note <- ""
  wos_rf <- NULL
  
  # tentativa A: readFiles() + coerção conservadora
  tryA_ok <- FALSE
  tryCatch({
    rf <- bibliometrix::readFiles(wos_files)
    
    rf2 <- rf
    if (is.list(rf2)) rf2 <- unlist(rf2, use.names = FALSE)
    if (length(rf2) > 1) rf2 <- paste(rf2, collapse = "\n")
    rf2 <- as.character(rf2)
    
    wos_rf <- bibliometrix::convert2df(file = rf2, dbsource = "wos", format = "plaintext")
    tryA_ok <- TRUE
  }, error = function(e) {
    crosscheck_note <<- paste0("readFiles()+convert2df failed: ", conditionMessage(e))
    tryA_ok <<- FALSE
  })
  
  # tentativa B: fallback (paths)
  if (!isTRUE(tryA_ok)) {
    tryCatch({
      wos_rf <- bibliometrix::convert2df(file = wos_files, dbsource = "wos", format = "plaintext")
      crosscheck_status <- "FALLBACK_convert2df_filepaths"
      if (nzchar(crosscheck_note)) crosscheck_note <- paste0(crosscheck_note, " | Fallback used: convert2df(file=wos_files).")
    }, error = function(e) {
      crosscheck_status <<- "FAILED"
      crosscheck_note <<- paste0(crosscheck_note, " | Fallback also failed: ", conditionMessage(e))
      wos_rf <<- NULL
    })
  } else {
    crosscheck_status <- "OK_readFiles_literal"
    crosscheck_note <- "readFiles coerced to literal input and accepted by convert2df()."
  }
  
  if (!is.null(wos_rf) && is.data.frame(wos_rf)) {
    n_rows_files <- nrow(wos_all)
    n_rows_rf    <- nrow(wos_rf)
    
    ut_files <- if ("UT" %in% names(wos_all)) sum(!is.na(wos_all$UT) & nzchar(str_squish(as.character(wos_all$UT)))) else NA_integer_
    ut_rf    <- if ("UT" %in% names(wos_rf))  sum(!is.na(wos_rf$UT)  & nzchar(str_squish(as.character(wos_rf$UT))))  else NA_integer_
    
    cc_df <- data.frame(
      metric = c("crosscheck_status", "crosscheck_note",
                 "n_rows_import_per_file", "n_rows_crosscheck", "n_rows_equal",
                 "n_nonmissing_UT_import_per_file", "n_nonmissing_UT_crosscheck", "ut_counts_equal"),
      value  = c(crosscheck_status, crosscheck_note,
                 n_rows_files, n_rows_rf, identical(n_rows_files, n_rows_rf),
                 ut_files, ut_rf, identical(ut_files, ut_rf)),
      stringsAsFactors = FALSE
    )
  } else {
    cc_df <- data.frame(
      metric = c("crosscheck_status", "crosscheck_note"),
      value  = c(crosscheck_status, crosscheck_note),
      stringsAsFactors = FALSE
    )
  }
  
  readr::write_csv(cc_df, out_crosscheck)
  
  write_report_section("CROSSCHECK - Methods alignment (non-critical)", c(
    paste(capture.output(print(cc_df, row.names = FALSE)), collapse = "\n"),
    if ("n_rows_equal" %in% cc_df$metric && any(cc_df$metric == "n_rows_equal") &&
        identical(as.character(cc_df$value[cc_df$metric == "n_rows_equal"][1]), "FALSE")) {
      "WARNING: divergência de contagem entre import por arquivo e cross-check."
    } else {
      "OK/INFO: cross-check registrado (não-crítico para prosseguir)."
    }
  ))
}

# ==========================================================
# 11) Salvar outputs principais
# ==========================================================
out_rds      <- file.path(paths$intermediate, "wos_imported_raw.rds")
out_overview <- file.path(paths$intermediate, "TableS2_wos_import_overview.csv")
out_presence <- file.path(paths$intermediate, "TableS2_wos_columns_presence.csv")

saveRDS(wos_all, out_rds)
readr::write_csv(overview_df, out_overview)
readr::write_csv(presence, out_presence)

write_report_section("OUTPUTS", c(
  paste0("WROTE: ", fs::path_rel(out_rds, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_overview, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_presence, start = project_root)),
  if (isTRUE(do_readFiles_crosscheck) && fs::file_exists(out_crosscheck)) paste0("WROTE: ", fs::path_rel(out_crosscheck, start = project_root)) else "Crosscheck disabled or not written."
))

write_report_section("CHECKS - import summary", c(
  paste0("N files: ", nrow(overview_df)),
  paste0("Total rows: ", nrow(wos_all)),
  paste0("Total cols: ", ncol(wos_all)),
  "",
  "Critical columns presence/non-missing:",
  paste(capture.output(print(presence, row.names = FALSE)), collapse = "\n")
))

assert_true(fs::file_exists(out_rds), "Falha crítica: wos_imported_raw.rds não foi criado.")
assert_true(nrow(overview_df) == length(wos_files), "Falha crítica: overview não cobre todos os arquivos.")
assert_true(fs::file_exists(out_overview), "Falha crítica: TableS2_wos_import_overview.csv não foi criado.")
assert_true(fs::file_exists(out_presence), "Falha crítica: TableS2_wos_columns_presence.csv não foi criado.")

# ==========================================================
# 12) Hashes SHA256 (atualizar com proteção de schema)
# ==========================================================
hash_targets <- unique(c(
  fs::dir_ls(file.path(project_root, "00_raw"), recurse = TRUE, type = "file"),
  fs::dir_ls(file.path(project_root, "01_config"), recurse = TRUE, type = "file"),
  out_rds, out_overview, out_presence,
  if (isTRUE(do_readFiles_crosscheck) && fs::file_exists(out_crosscheck)) out_crosscheck else character(0),
  paths$log_file, paths$checks_file
))

# garante que todos existem antes do hash
missing_ht <- hash_targets[!fs::file_exists(hash_targets)]
assert_true(length(missing_ht) == 0,
            paste0("Falha: targets de hash ausentes: ", paste(missing_ht, collapse = " | ")))

info <- fs::file_info(hash_targets)

# novas linhas no “formato canônico” (mesmo que o arquivo antigo esteja em formato legado)
new_hash_rows <- data.frame(
  timestamp_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),  # manter “como estava”; sem ajuste de fuso
  file_relpath  = fs::path_rel(hash_targets, start = project_root),
  sha256        = vapply(hash_targets, sha256_file, FUN.VALUE = character(1)),
  bytes         = as.numeric(info$size),
  mtime_utc     = as.character(info$modification_time),
  script_id     = SCRIPT_ID,
  run_id        = RUN_ID,
  stringsAsFactors = FALSE
)

update_hash_registry(
  hashes_file = paths$hashes_file,
  new_rows_df = new_hash_rows,
  backup_dir  = paths$audit_hashes_backups,
  run_id      = RUN_ID
)

log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: ", SCRIPT_ID, " concluído. (apenas import + auditoria)")
