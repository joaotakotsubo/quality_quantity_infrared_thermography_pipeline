###############################################################################
# 07_06_00_build_keyword_cluster_glossary_and_labels_v1.0.3.R
#
# Scient_Audit — Thematic structure (keywords): cluster labels + glossary (Results)
#
# Purpose (Results-ready):
# - Criar rótulos interpretáveis para clusters (Louvain) a partir de Table7
# - Permitir overrides manuais via template em 01_config/
# - Gerar tabela “glossário” (Table8) para o manuscrito (Scientometrics)
#
# v1.0.3 (bugfix):
# - FIX: remove EXPRESSÕES em setorder(): agora ordena por nomes de colunas
#        (evita erro "some columns are not in the data.table: [as.integer]")
# - Mantém v1.0.2: truncagem vetorizada + ASCII (remove “…” U+2026)
###############################################################################

options(stringsAsFactors = FALSE)
SCRIPT_ID <- "07_06_00_build_keyword_cluster_glossary_and_labels_v1.0.3"

# ------------------------------- Packages ------------------------------------
required_pkgs <- c("yaml","data.table","dplyr","readr","stringr",
                   "assertthat","digest","lubridate")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing packages: ", paste(missing_pkgs, collapse=", "),
       "\nInstall and re-run. Hard fail.")
}
library(yaml)
library(data.table)
library(dplyr)
library(readr)
library(stringr)
library(assertthat)
library(digest)
library(lubridate)

`%||%` <- function(a,b) if (!is.null(a)) a else b
get_param <- function(params, path_vec, default=NULL){
  node <- params
  for (k in path_vec){
    if (is.null(node) || is.null(node[[k]])) return(default)
    node <- node[[k]]
  }
  node
}

# ------------------------------ Project root ---------------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = "")
if (nchar(project_root)==0) project_root <- getwd()
project_root <- normalizePath(project_root, winslash="/", mustWork=FALSE)
p <- function(...) file.path(project_root, ...)

# ------------------------------ Directories ----------------------------------
dir_needed <- c(
  p("01_config"),
  p("02_intermediate"),
  p("03_outputs","tables"),
  p("04_audit","logs"),
  p("04_audit","reports"),
  p("04_audit","hashes"),
  p("04_audit","hashes","backups"),
  p("04_audit","session")
)
invisible(lapply(dir_needed, function(d) if (!dir.exists(d)) dir.create(d, recursive=TRUE, showWarnings=FALSE)))

# ------------------------ Close stale audit log connections -------------------
muffle_closing_unused_connection <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      msg <- conditionMessage(w)
      if (grepl("closing unused connection", msg, fixed = TRUE)) {
        try(invokeRestart("muffleWarning"), silent = TRUE)
      }
    }
  )
}

close_stale_audit_log_connections <- function(project_root_abs) {
  sc <- try(base::showConnections(all = TRUE), silent = TRUE)
  if (inherits(sc, "try-error") || is.null(sc) || is.null(dim(sc)) || nrow(sc) == 0) return(invisible(0L))
  
  desc <- as.character(sc[, "description"])
  ids  <- suppressWarnings(as.integer(rownames(sc)))
  ok_id <- !is.na(ids)
  
  audit_logs_dir <- normalizePath(file.path(project_root_abs, "04_audit", "logs"),
                                  winslash = "/", mustWork = FALSE)
  audit_logs_dir_esc <- gsub("([\\^\\$\\.|\\+\\(\\)\\[\\]\\{\\}\\\\])","\\\\\\1", audit_logs_dir)
  pat <- paste0("^", audit_logs_dir_esc, "/.*\\.log$")
  
  to_close <- ids[ok_id & !is.na(desc) & grepl(pat, desc)]
  if (length(to_close) == 0) return(invisible(0L))
  
  get_conn <- try(get("getConnection", envir = asNamespace("base")), silent = TRUE)
  if (inherits(get_conn, "try-error") || !is.function(get_conn)) return(invisible(0L))
  
  n_closed <- 0L
  for (i in to_close) {
    cc <- try(get_conn(i), silent = TRUE)
    if (!inherits(cc, "try-error")) {
      suppressWarnings( try(close(cc), silent = TRUE) )
      n_closed <- n_closed + 1L
    }
  }
  invisible(n_closed)
}

# --------------------------------- Logging -----------------------------------
log_path    <- p("04_audit","logs", paste0(SCRIPT_ID, ".log"))
checks_path <- p("04_audit","reports", paste0(SCRIPT_ID, "_checks.txt"))
sess_path   <- p("04_audit","session", paste0(SCRIPT_ID, "_sessionInfo.txt"))

muffle_closing_unused_connection(suppressWarnings({
  n_closed <- close_stale_audit_log_connections(project_root)
}))

if (file.exists(log_path)) file.remove(log_path)

log_msg <- function(...) {
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  msg <- paste0("[", ts, "] ", paste0(..., collapse=""))
  cat(msg, "\n")
  cat(msg, "\n", file = log_path, append = TRUE)
}
write_checks <- function(lines) writeLines(lines, con=checks_path, useBytes=TRUE)

warn_msgs <- character(0)
warn_hook <- function(w){
  m <- conditionMessage(w)
  warn_msgs <<- unique(c(warn_msgs, m))
  log_msg("WARN: ", m)
  invisible(NULL)
}

log_msg("Starting ", SCRIPT_ID)
log_msg("Project root: ", project_root)
if (!is.null(n_closed) && is.numeric(n_closed) && n_closed > 0) {
  log_msg("Closed stale audit log connections: n=", as.integer(n_closed))
}

# ------------------------------ Helpers --------------------------------------
sanitize_label_ascii <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("\u2014", "-", x, fixed = TRUE)   # em dash
  x <- gsub("\u2013", "-", x, fixed = TRUE)   # en dash
  x <- gsub("\u2212", "-", x, fixed = TRUE)   # minus sign
  x <- gsub("\u2026", "...", x, fixed = TRUE) # ellipsis -> ASCII
  x <- gsub("\u2018|\u2019", "'", x, perl = TRUE)
  x <- gsub("\u201C|\u201D", "\"", x, perl = TRUE)
  x
}

trunc_ascii_vec <- function(x, max_chars = 55L) {
  x <- sanitize_label_ascii(x)
  x <- stringr::str_squish(x)
  if (!is.finite(max_chars) || max_chars < 10) return(x)
  stringr::str_trunc(x, width = max_chars, side = "right", ellipsis = "...")
}

top_terms_short_one <- function(s, n_terms = 3L) {
  s <- sanitize_label_ascii(s %||% "")
  parts <- unlist(strsplit(s, ";\\s*", perl = TRUE))
  parts <- parts[nzchar(parts)]
  parts <- parts[1:min(length(parts), n_terms)]
  stringr::str_squish(paste(parts, collapse = ", "))
}

# ------------------------------ Main -----------------------------------------
withCallingHandlers({
  
  # ------------------------------ Params -------------------------------------
  params_path <- p("01_config","params.yml")
  if (!file.exists(params_path)) stop("params.yml not found: ", params_path, "\nHard fail.")
  params <- yaml::read_yaml(params_path)
  
  set_seed_flag <- isTRUE(get_param(params, c("reproducibility","set_seed"), TRUE))
  seed_value <- as.integer(get_param(params, c("reproducibility","seed"), 12345))
  if (set_seed_flag) { set.seed(seed_value); log_msg("Seed set to: ", seed_value) }
  
  csv_delim <- as.character(get_param(params, c("outputs","tables_csv_delim"), ","))
  na_string <- as.character(get_param(params, c("outputs","tables_na_string"), ""))
  
  analytic_start <- as.integer(get_param(params, c("period","analytic_start"), 1980))
  analytic_end   <- as.integer(get_param(params, c("period","analytic_end"), 2025))
  analytic_start <- as.integer(get_param(params, c("main_period_start"), analytic_start))
  analytic_end   <- as.integer(get_param(params, c("main_period_end"), analytic_end))
  
  topK <- as.integer(get_param(params, c("keywords","clusters","glossary_top_k"), 10L))
  if (!is.finite(topK) || topK < 3) topK <- 10L
  
  label_auto_top_terms_n <- as.integer(get_param(params, c("keywords","clusters","label_auto_top_terms_n"), 3L))
  label_auto_max_chars   <- as.integer(get_param(params, c("keywords","clusters","label_auto_max_chars"), 55L))
  if (!is.finite(label_auto_top_terms_n) || label_auto_top_terms_n < 1) label_auto_top_terms_n <- 3L
  if (!is.finite(label_auto_max_chars)   || label_auto_max_chars < 10)  label_auto_max_chars   <- 55L
  
  log_msg(
    "Params: analytic_start=", analytic_start,
    " | analytic_end=", analytic_end,
    " | topK=", topK,
    " | label_auto_top_terms_n=", label_auto_top_terms_n,
    " | label_auto_max_chars=", label_auto_max_chars
  )
  
  # ------------------------------ Inputs -------------------------------------
  table7_path <- p("03_outputs","tables","Table7_cluster_prevalence_main.csv")
  if (!file.exists(table7_path)) stop("Missing: ", table7_path, "\nHard fail.")
  tab7 <- fread(table7_path)
  
  need_cols <- c("cluster_id","n_papers_primary","share_papers_primary",
                 "n_papers_any","share_papers_any",
                 "sum_cluster_hits","share_cluster_hits",
                 "top_terms_concat")
  miss <- setdiff(need_cols, names(tab7))
  if (length(miss) > 0) stop("Table7 missing required columns: ", paste(miss, collapse=", "), "\nHard fail.")
  
  # Coerções de tipos (ANTES de ordenar)
  tab7[, cluster_id := as.integer(cluster_id)]
  tab7[, n_papers_primary := as.integer(n_papers_primary)]
  tab7[, n_papers_any := as.integer(n_papers_any)]
  tab7[, sum_cluster_hits := as.integer(sum_cluster_hits)]
  tab7[, share_papers_primary := as.numeric(share_papers_primary)]
  tab7[, share_papers_any := as.numeric(share_papers_any)]
  tab7[, share_cluster_hits := as.numeric(share_cluster_hits)]
  tab7[, top_terms_concat := as.character(top_terms_concat)]
  
  if (anyNA(tab7$cluster_id)) stop("cluster_id has NA after coercion. Hard fail.")
  tab7 <- tab7[!is.na(cluster_id)]
  setorder(tab7, -n_papers_primary, cluster_id)  # <- sem expressão aqui
  
  n_clusters <- nrow(tab7)
  if (n_clusters < 2) stop("Too few clusters in Table7. Hard fail.")
  
  # ------------------------------ Auto labels ---------------------------------
  auto <- copy(tab7)
  auto[, top_terms_concat := sanitize_label_ascii(top_terms_concat)]
  auto[, top_terms_short := vapply(top_terms_concat, top_terms_short_one, character(1), n_terms = label_auto_top_terms_n)]
  auto[, top_terms_short := trunc_ascii_vec(top_terms_short, max_chars = label_auto_max_chars)]
  auto[, cluster_label_auto := ifelse(nzchar(top_terms_short),
                                      paste0("C", cluster_id, ": ", top_terms_short),
                                      paste0("C", cluster_id))]
  auto[, cluster_label_auto := sanitize_label_ascii(cluster_label_auto)]
  auto[, cluster_label_auto := stringr::str_squish(cluster_label_auto)]
  setkey(auto, cluster_id)
  
  # ------------------------------ Overrides -----------------------------------
  overrides_path <- p("01_config","keyword_cluster_label_overrides.csv")
  
  if (!file.exists(overrides_path)) {
    template <- tab7[, .(cluster_id = as.integer(cluster_id))]
    template[, cluster_label_override := NA_character_]
    template[, notes := ""]
    fwrite(template, overrides_path, sep = csv_delim, na = na_string)
    log_msg("Created overrides template: ", overrides_path)
  }
  
  ov <- fread(overrides_path, na.strings = c("", "NA", "N/A", "NULL"))
  if (!("cluster_id" %in% names(ov))) stop("Overrides missing 'cluster_id': ", overrides_path, "\nHard fail.")
  if (!("cluster_label_override" %in% names(ov))) ov[, cluster_label_override := NA_character_]
  
  ov[, cluster_id := as.integer(cluster_id)]
  ov <- ov[!is.na(cluster_id)]
  if (anyDuplicated(ov$cluster_id) > 0) stop("Overrides has duplicate cluster_id entries. Hard fail.")
  
  ov[, cluster_label_override := ifelse(is.na(cluster_label_override), "", as.character(cluster_label_override))]
  ov[, cluster_label_override := sanitize_label_ascii(cluster_label_override)]
  ov[, cluster_label_override := stringr::str_squish(stringr::str_trim(cluster_label_override))]
  setkey(ov, cluster_id)
  
  # ------------------------------ Final labels --------------------------------
  labels <- merge(
    auto[, .(cluster_id,
             cluster_label_auto,
             top_terms_concat,
             n_papers_primary, share_papers_primary,
             n_papers_any, share_papers_any,
             sum_cluster_hits, share_cluster_hits)],
    ov[, .(cluster_id, cluster_label_override)],
    by = "cluster_id",
    all.x = TRUE
  )
  
  labels[is.na(cluster_label_override), cluster_label_override := ""]
  labels[, has_override := nzchar(cluster_label_override)]
  labels[, cluster_label_final := ifelse(has_override, cluster_label_override, cluster_label_auto)]
  labels[, cluster_label_final := sanitize_label_ascii(cluster_label_final)]
  labels[, cluster_label_final := stringr::str_squish(cluster_label_final)]
  labels[!nzchar(cluster_label_final), cluster_label_final := paste0("C", cluster_id)]
  
  setorder(labels, -n_papers_primary, cluster_id)  # <- sem expressão aqui
  
  n_over <- sum(labels$has_override)
  log_msg("Labels: n_clusters=", nrow(labels), " | overridden=", n_over)
  
  # ------------------------------ Outputs -------------------------------------
  out_labels_intermediate <- p("02_intermediate","keyword_cluster_labels_final.csv")
  fwrite(labels[, .(
    cluster_id,
    cluster_label_auto,
    cluster_label_override,
    has_override,
    cluster_label_final,
    n_papers_primary, share_papers_primary,
    n_papers_any, share_papers_any,
    sum_cluster_hits, share_cluster_hits,
    top_terms_concat
  )], out_labels_intermediate, sep = csv_delim, na = na_string)
  log_msg("Wrote: ", out_labels_intermediate)
  
  out_labels_table <- p("03_outputs","tables","TableSxx_keyword_cluster_labels_final.csv")
  fwrite(labels[, .(
    cluster_id,
    cluster_label_final,
    has_override,
    n_papers_primary, share_papers_primary,
    n_papers_any, share_papers_any,
    sum_cluster_hits, share_cluster_hits,
    top_terms_concat
  )], out_labels_table, sep = csv_delim, na = na_string)
  log_msg("Wrote: ", out_labels_table)
  
  top_ids <- labels[1:min(topK, .N), cluster_id]
  glossary <- labels[cluster_id %in% top_ids]
  glossary <- glossary[match(top_ids, cluster_id)]
  
  out_table8 <- p("03_outputs","tables","Table8_keyword_cluster_glossary_main.csv")
  fwrite(glossary[, .(
    cluster_id,
    cluster_label_final,
    n_papers_primary,
    share_papers_primary,
    sum_cluster_hits,
    share_cluster_hits,
    top_terms_concat
  )], out_table8, sep = csv_delim, na = na_string)
  log_msg("Wrote: ", out_table8)
  
  # ------------------------------ Checks report --------------------------------
  slice_warn_block <- if (length(warn_msgs) > 0) c("WARNINGS (captured):", paste0(" - ", warn_msgs)) else c("WARNINGS (captured): <none>")
  top_preview <- glossary[, .(cluster_id, cluster_label_final, n_papers_primary, share_papers_primary)]
  
  checks <- c(
    paste0("SCRIPT_ID: ", SCRIPT_ID),
    paste0("PROJECT_ROOT: ", project_root),
    "",
    "INPUTS:",
    " - 03_outputs/tables/Table7_cluster_prevalence_main.csv",
    " - 01_config/params.yml",
    paste0(" - 01_config/keyword_cluster_label_overrides.csv exists: ", file.exists(overrides_path)),
    "",
    "PARAMETERS:",
    paste0(" - analytic_start: ", analytic_start),
    paste0(" - analytic_end: ", analytic_end),
    paste0(" - glossary_top_k: ", topK),
    paste0(" - label_auto_top_terms_n: ", label_auto_top_terms_n),
    paste0(" - label_auto_max_chars: ", label_auto_max_chars),
    "",
    "COUNTS:",
    paste0(" - n_clusters_total: ", nrow(labels)),
    paste0(" - n_overridden: ", n_over),
    "",
    "TOPK PREVIEW (Table8):",
    paste(capture.output(print(as.data.frame(top_preview), row.names = FALSE)), collapse = "\n"),
    "",
    "OUTPUTS:",
    " - 02_intermediate/keyword_cluster_labels_final.csv",
    " - 03_outputs/tables/TableSxx_keyword_cluster_labels_final.csv",
    " - 03_outputs/tables/Table8_keyword_cluster_glossary_main.csv",
    "",
    slice_warn_block,
    "",
    "HARD CHECKS: OK"
  )
  write_checks(checks)
  writeLines(capture.output(sessionInfo()), con = sess_path, useBytes = TRUE)
  
  # ------------------------------ Hash registry --------------------------------
  sha256_file <- function(path){ assert_that(file.exists(path)); digest(file=path, algo="sha256", serialize=FALSE) }
  
  update_hash_registry <- function(files_abs, registry_path){
    files_abs <- normalizePath(files_abs, winslash="/", mustWork=FALSE)
    files_abs <- files_abs[file.exists(files_abs)]
    if (length(files_abs)==0) return(invisible(NULL))
    
    if (file.exists(registry_path)) {
      tsb <- format(with_tz(Sys.time(), "UTC"), "%Y%m%dT%H%M%SZ")
      backup_path <- file.path(dirname(registry_path), "backups",
                               paste0("hashes_sha256_backup_", tsb, ".csv"))
      ok <- file.copy(registry_path, backup_path, overwrite = FALSE)
      if (isTRUE(ok)) log_msg("Backed up hash registry to: ", backup_path)
    }
    
    escape_root <- gsub("([\\^\\$\\.|\\+\\(\\)\\[\\]\\{\\}\\\\])","\\\\\\1", project_root)
    relpath <- function(f) sub(paste0("^", escape_root, "/?"), "", f)
    
    df_new <- data.frame(
      timestamp_utc = as.character(format(with_tz(Sys.time(), tzone="UTC"), "%Y-%m-%dT%H:%M:%SZ")),
      file_relpath  = vapply(files_abs, relpath, character(1)),
      sha256        = vapply(files_abs, sha256_file, character(1)),
      bytes         = as.character(vapply(files_abs, function(f) as.numeric(file.info(f)$size), numeric(1))),
      mtime_utc     = vapply(files_abs, function(f){
        mt <- file.info(f)$mtime
        as.character(format(with_tz(mt, tzone="UTC"), "%Y-%m-%dT%H:%M:%SZ"))
      }, character(1)),
      script_id     = SCRIPT_ID,
      stringsAsFactors = FALSE
    )
    
    if (file.exists(registry_path)){
      df_old <- suppressMessages(readr::read_csv(
        registry_path, show_col_types = FALSE,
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
  
  hash_registry_path <- p("04_audit","hashes","hashes_sha256.csv")
  out_files <- c(
    params_path,
    table7_path,
    overrides_path,
    out_labels_intermediate,
    out_labels_table,
    out_table8,
    log_path, checks_path, sess_path
  )
  update_hash_registry(out_files, hash_registry_path)
  log_msg("Updated hashes registry: ", hash_registry_path)
  
  log_msg("Completed ", SCRIPT_ID)
  
}, warning = warn_hook)

###############################################################################
