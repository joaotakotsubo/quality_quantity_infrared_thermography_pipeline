############################################################
# 02_01_00_merge_dedup_scopus_wos_v1.1.1.R
#
# (Artefatos mantidos como v1.1)
#
# Ajuste desta versão (v1.1.1):
#   - Proteção do HASH REGISTRY (somente): leitura tolerante a legado + schema canônico
#   - Backup automático do hashes_sha256.csv antes de atualizar
#   - Atualização escreve SEMPRE no schema canônico:
#       timestamp_utc, file_relpath, sha256, bytes, mtime_utc, script_id
#   - Não mexe em timezone de logs/checks (mantém Sys.time() como estava)
#
# Objetivo:
#   - Unificar Scopus (importado/enriquecido) + WoS (importado) em nível registro
#   - Deduplicar e construir paper_id determinístico (1 linha por documento canônico)
#   - Produzir tabelas suplementares de auditoria
#   - Atualizar hashes SHA256 (schema canônico)
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Identidade
# ----------------------------
SCRIPT_ID <- "02_01_00_merge_dedup_scopus_wos_v1.1"   # manter id estável no registry
SCRIPT_VERSION <- "1.1.1"                            # apenas para log interno

# ----------------------------
# 1) Dependências
# ----------------------------
install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) install.packages(missing, dependencies = TRUE)
}
install_if_missing(c("fs", "yaml", "readr", "digest", "dplyr", "stringr"))

library(fs); library(yaml); library(readr); library(digest)
library(dplyr); library(stringr)

# ----------------------------
# 2) Paths
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = "/Users/joaoalbertoribeiro/Desktop/Scient_Audit")
project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)

paths <- list(
  params_yml    = file.path(project_root, "01_config", "params.yml"),
  intermediate  = file.path(project_root, "02_intermediate"),
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  
  # artefatos mantidos como v1.1 (não quebrar pipeline)
  log_file    = file.path(project_root, "04_audit", "logs",    "02_01_00_merge_dedup_scopus_wos_v1.1.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "02_01_00_merge_dedup_scopus_wos_v1.1_checks.txt"),
  hashes_file = file.path(project_root, "04_audit", "hashes",  "hashes_sha256.csv")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(paths$intermediate); ensure_dir(paths$audit_logs); ensure_dir(paths$audit_reports); ensure_dir(paths$audit_hashes)
ensure_dir(file.path(paths$audit_hashes, "backups"))

# zera log/checks a cada execução
writeLines(character(), paths$log_file, useBytes = TRUE)
writeLines(character(), paths$checks_file, useBytes = TRUE)

run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")

log_msg <- function(...) {
  msg <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "][", run_id, "] ", paste0(..., collapse = ""))
  cat(msg, "\n")
  cat(msg, "\n", file = paths$log_file, append = TRUE)
}
stop_logged <- function(message) { log_msg("CRITICAL FAIL: ", message); stop(message, call. = FALSE) }
assert_true <- function(cond, msg) if (!isTRUE(cond)) stop_logged(msg)

write_report_section <- function(title, lines) {
  hdr <- c(
    "",
    paste0("==== ", title, " ===="),
    paste0("Timestamp: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    paste0("RunID: ", run_id),
    paste0("SCRIPT_ID: ", SCRIPT_ID),
    paste0("SCRIPT_VERSION: ", SCRIPT_VERSION)
  )
  cat(paste0(hdr, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
  cat(paste0(lines, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
}

sha256_file <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

get_param <- function(x, dotted_key, default = NULL) {
  parts <- strsplit(dotted_key, "\\.", fixed = FALSE)[[1]]
  cur <- x
  for (p in parts) {
    if (is.list(cur) && !is.null(cur[[p]])) cur <- cur[[p]] else return(default)
  }
  cur
}

# rbind robusto para data.frames com colunas diferentes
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

# ----------------------------
# 3) HASH REGISTRY PROTECTED (schema canônico)
# ----------------------------
CANON_COLS <- c("timestamp_utc","file_relpath","sha256","bytes","mtime_utc","script_id")

safe_read_hash_registry <- function(registry_path) {
  if (!fs::file_exists(registry_path)) {
    return(data.frame(
      timestamp_utc = character(),
      file_relpath  = character(),
      sha256        = character(),
      bytes         = character(),
      mtime_utc     = character(),
      script_id     = character(),
      stringsAsFactors = FALSE
    ))
  }
  
  df <- suppressMessages(readr::read_csv(
    registry_path,
    show_col_types = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  ))
  
  ren_map <- list(
    file_relpath  = c("file_relpath", "filepath_relativo", "filepath_relative", "path_rel", "relative_path", "filepath"),
    timestamp_utc = c("timestamp_utc", "computed_at", "computed_at_utc", "computed_at_time", "timestamp"),
    script_id     = c("script_id", "script", "script_name"),
    mtime_utc     = c("mtime_utc", "mtime", "modification_time", "mtime_time"),
    bytes         = c("bytes", "size", "filesize")
  )
  
  pick_first <- function(cands) {
    hit <- cands[cands %in% names(df)]
    if (length(hit) == 0) return(NA_character_)
    hit[1]
  }
  
  for (target in names(ren_map)) {
    src <- pick_first(ren_map[[target]])
    if (!is.na(src) && nzchar(src) && src != target) {
      names(df)[names(df) == src] <- target
    }
  }
  
  for (cc in CANON_COLS) if (!cc %in% names(df)) df[[cc]] <- NA_character_
  df <- df[, CANON_COLS, drop = FALSE]
  
  df$file_relpath[df$file_relpath == ""] <- NA_character_
  df$sha256[df$sha256 == ""] <- NA_character_
  
  df
}

backup_hash_registry <- function(registry_path) {
  if (!fs::file_exists(registry_path)) return(invisible(NULL))
  backups_dir <- file.path(dirname(registry_path), "backups")
  if (!dir.exists(backups_dir)) dir.create(backups_dir, recursive = TRUE, showWarnings = FALSE)
  tsb <- format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y%m%dT%H%M%SZ")
  backup_path <- file.path(backups_dir, paste0("hashes_sha256_backup_", tsb, ".csv"))
  ok <- file.copy(registry_path, backup_path, overwrite = FALSE)
  if (isTRUE(ok)) log_msg("Backed up hash registry to: ", backup_path)
  invisible(backup_path)
}

update_hash_registry_protected <- function(files_abs, registry_path, project_root, script_id) {
  files_abs <- normalizePath(files_abs, winslash = "/", mustWork = FALSE)
  files_abs <- files_abs[file.exists(files_abs)]
  assert_true(length(files_abs) > 0, "Hash update: nenhum arquivo existente para hashear.")
  
  if (fs::file_exists(registry_path)) backup_hash_registry(registry_path)
  
  df_old <- safe_read_hash_registry(registry_path)
  
  root_norm <- normalizePath(project_root, winslash = "/", mustWork = FALSE)
  escape_root <- gsub("([\\^\\$\\.|\\+\\(\\)\\[\\]\\{\\}\\\\])","\\\\\\1", root_norm)
  
  relpath <- function(f) {
    f2 <- normalizePath(f, winslash = "/", mustWork = FALSE)
    sub(paste0("^", escape_root, "/?"), "", f2)
  }
  
  now_utc <- format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ")
  
  df_new <- data.frame(
    timestamp_utc = rep(now_utc, length(files_abs)),
    file_relpath  = vapply(files_abs, relpath, character(1)),
    sha256        = vapply(files_abs, sha256_file, character(1)),
    bytes         = vapply(files_abs, function(f) as.character(as.numeric(file.info(f)$size)), character(1)),
    mtime_utc     = vapply(files_abs, function(f) {
      mt <- file.info(f)$mtime
      format(as.POSIXct(mt, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ")
    }, character(1)),
    script_id     = rep(script_id, length(files_abs)),
    stringsAsFactors = FALSE
  )
  
  # remove antigos dos mesmos arquivos
  df_out <- df_old[!(df_old$file_relpath %in% df_new$file_relpath), , drop = FALSE]
  df_out <- rbind(df_out, df_new)
  
  # drop linhas inúteis/incompletas
  before_n <- nrow(df_out)
  df_out <- df_out[!(is.na(df_out$file_relpath) | is.na(df_out$sha256)), , drop = FALSE]
  dropped <- before_n - nrow(df_out)
  if (dropped > 0) log_msg("WARN: dropped ", dropped, " legacy/incomplete hash rows (missing file_relpath or sha256).")
  
  readr::write_csv(df_out, registry_path, na = "")
  invisible(df_new)
}

# ----------------------------
# 4) Localizar inputs RDS
# ----------------------------
log_msg("Script: ", SCRIPT_ID, " (", SCRIPT_VERSION, ")")
log_msg("project_root: ", project_root)

assert_true(fs::file_exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
params <- tryCatch(yaml::read_yaml(paths$params_yml),
                   error = function(e) stop_logged(paste0("Falha lendo params.yml: ", conditionMessage(e))))

scopus_enriched_rds <- file.path(paths$intermediate, "scopus_export_enriched_source_list.rds")
scopus_import_rds   <- file.path(paths$intermediate, "scopus_export_imported.rds")
wos_rds             <- file.path(paths$intermediate, "wos_imported_raw.rds")

scopus_rds_to_use <- if (fs::file_exists(scopus_enriched_rds)) scopus_enriched_rds else scopus_import_rds

assert_true(fs::file_exists(scopus_rds_to_use),
            paste0("Scopus RDS não encontrado. Esperado: ",
                   scopus_enriched_rds, " (preferencial) OU ", scopus_import_rds, " (fallback)."))
assert_true(fs::file_exists(wos_rds), paste0("WoS RDS não encontrado: ", wos_rds))

log_msg("Scopus RDS: ", scopus_rds_to_use)
log_msg("WoS RDS: ", wos_rds)

S <- readRDS(scopus_rds_to_use)
W <- readRDS(wos_rds)

assert_true(is.data.frame(S) && nrow(S) > 0, "Scopus RDS inválido/0 linhas.")
assert_true(is.data.frame(W) && nrow(W) > 0, "WoS RDS inválido/0 linhas.")

write_report_section("INPUTS", c(
  paste0("scopus_rds: ", fs::path_rel(scopus_rds_to_use, start = project_root)),
  paste0("wos_rds:    ", fs::path_rel(wos_rds, start = project_root)),
  paste0("scopus_n: ", nrow(S), " | scopus_p: ", ncol(S)),
  paste0("wos_n:    ", nrow(W), " | wos_p:    ", ncol(W))
))

# ----------------------------
# 5) Helpers: colunas (case-insensitive) e normalizações
# ----------------------------
pick_col <- function(df, candidates) {
  nms <- names(df); nms_l <- tolower(nms)
  cand_l <- tolower(candidates)
  idx <- match(cand_l, nms_l)
  if (!all(is.na(idx))) return(nms[idx[which(!is.na(idx))[1]]])
  
  for (cand in cand_l) {
    hit <- which(grepl(cand, nms_l, fixed = TRUE))
    if (length(hit) > 0) return(nms[hit[1]])
  }
  NA_character_
}

norm_doi <- function(x) {
  x <- ifelse(is.na(x), NA_character_, as.character(x))
  x <- str_trim(tolower(x))
  x <- gsub("^https?://(dx\\.)?doi\\.org/", "", x)
  x[nchar(x) == 0] <- NA_character_
  x
}

norm_title <- function(x) {
  x <- ifelse(is.na(x), NA_character_, as.character(x))
  x <- tolower(x)
  x <- gsub("[[:punct:]]+", " ", x)
  x <- str_squish(x)
  x[nchar(x) == 0] <- NA_character_
  x
}

first_author_norm <- function(authors_str) {
  if (is.na(authors_str) || !nzchar(authors_str)) return(NA_character_)
  a <- strsplit(as.character(authors_str), "[,;]", perl = TRUE)[[1]][1]
  a <- tolower(str_squish(a))
  if (!nzchar(a)) return(NA_character_)
  a
}

# ----------------------------
# 6) Padronizar Scopus -> esquema comum
# ----------------------------
s_id   <- pick_col(S, c("eid", "scopus id", "document id", "record id", "scopus_eid"))
s_doi  <- pick_col(S, c("doi", "digital object identifier"))
s_ti   <- pick_col(S, c("title", "document title", "article title"))
s_py   <- pick_col(S, c("year", "pubyear", "publication year", "cover date", "coverdate"))
s_dt   <- pick_col(S, c("document type", "doctype", "type"))
s_so   <- pick_col(S, c("source title", "source", "journal", "publication name"))
s_tc   <- pick_col(S, c("cited by", "citedby", "citations", "times cited", "citation count"))
s_au   <- pick_col(S, c("authors", "author names", "authors full"))
s_la   <- pick_col(S, c("language", "lang"))

S_std <- data.frame(
  source = "scopus",
  source_record_id = if (!is.na(s_id)) as.character(S[[s_id]]) else paste0("scopus_row_", seq_len(nrow(S))),
  doi = if (!is.na(s_doi)) norm_doi(S[[s_doi]]) else NA_character_,
  title = if (!is.na(s_ti)) as.character(S[[s_ti]]) else NA_character_,
  title_norm = if (!is.na(s_ti)) norm_title(S[[s_ti]]) else NA_character_,
  year = NA_integer_,
  doc_type_raw = if (!is.na(s_dt)) as.character(S[[s_dt]]) else NA_character_,
  journal = if (!is.na(s_so)) as.character(S[[s_so]]) else NA_character_,
  citations_raw = if (!is.na(s_tc)) suppressWarnings(as.numeric(S[[s_tc]])) else NA_real_,
  authors_raw = if (!is.na(s_au)) as.character(S[[s_au]]) else NA_character_,
  first_author_norm = if (!is.na(s_au)) vapply(as.character(S[[s_au]]), first_author_norm, FUN.VALUE = character(1)) else NA_character_,
  language = if (!is.na(s_la)) as.character(S[[s_la]]) else NA_character_,
  stringsAsFactors = FALSE
)

if (!is.na(s_py)) {
  y <- as.character(S[[s_py]])
  yy <- suppressWarnings(as.integer(str_extract(y, "\\b\\d{4}\\b")))
  S_std$year <- yy
}

# ----------------------------
# 7) Padronizar WoS -> esquema comum (convert2df)
# ----------------------------
W_std <- data.frame(
  source = "wos",
  source_record_id = as.character(if ("UT" %in% names(W)) W$UT else paste0("wos_row_", seq_len(nrow(W)))),
  doi = if ("DI" %in% names(W)) norm_doi(W$DI) else NA_character_,
  title = if ("TI" %in% names(W)) as.character(W$TI) else NA_character_,
  title_norm = if ("TI" %in% names(W)) norm_title(W$TI) else NA_character_,
  year = if ("PY" %in% names(W)) suppressWarnings(as.integer(W$PY)) else NA_integer_,
  doc_type_raw = if ("DT" %in% names(W)) as.character(W$DT) else NA_character_,
  journal = if ("SO" %in% names(W)) as.character(W$SO) else NA_character_,
  citations_raw = if ("TC" %in% names(W)) suppressWarnings(as.numeric(W$TC)) else NA_real_,
  authors_raw = if ("AU" %in% names(W)) as.character(W$AU) else NA_character_,
  first_author_norm = if ("AU" %in% names(W)) vapply(as.character(W$AU), first_author_norm, FUN.VALUE = character(1)) else NA_character_,
  language = if ("LA" %in% names(W)) as.character(W$LA) else NA_character_,
  stringsAsFactors = FALSE
)

# ----------------------------
# 8) Dataset longo combinado (registro-level)
# ----------------------------
M <- rbind_align_cols(S_std, W_std)
assert_true(nrow(M) == (nrow(S_std) + nrow(W_std)), "Falha crítica: merge alterou o número de linhas (inconsistência).")

# ----------------------------
# 9) Dedup keys (hierarquia explícita)
# ----------------------------
M$key_doi <- ifelse(!is.na(M$doi) & nzchar(M$doi), paste0("doi:", M$doi), NA_character_)
M$key_tyfa <- ifelse(!is.na(M$title_norm) & !is.na(M$year) & !is.na(M$first_author_norm),
                     paste0("tyfa:", M$title_norm, "|", M$year, "|", M$first_author_norm),
                     NA_character_)
M$key_ty <- ifelse(!is.na(M$title_norm) & !is.na(M$year),
                   paste0("ty:", M$title_norm, "|", M$year),
                   NA_character_)

M$dedup_key <- dplyr::coalesce(M$key_doi, M$key_tyfa, M$key_ty)

share_missing_key <- mean(is.na(M$dedup_key))
write_report_section("DEDUP KEY - missingness", c(
  paste0("Total merged records: ", nrow(M)),
  paste0("Share missing dedup_key (no DOI and no title+year): ", round(share_missing_key, 6))
))

# canonical_key: dedup_key, senão residual
M$canonical_key <- ifelse(!is.na(M$dedup_key), M$dedup_key,
                          paste0("residual:", M$source, ":", M$source_record_id))

M$paper_id <- vapply(M$canonical_key, function(k) digest(k, algo = "sha256", serialize = FALSE), FUN.VALUE = character(1))

M$match_type <- ifelse(!is.na(M$key_doi), "DOI",
                       ifelse(!is.na(M$key_tyfa), "TITLE_YEAR_FIRSTAUTHOR",
                              ifelse(!is.na(M$key_ty), "TITLE_YEAR", "RESIDUAL")))

# ----------------------------
# 10) Auditorias suplementares
# ----------------------------
summary_tbl <- M %>%
  group_by(source, match_type) %>%
  summarise(n_records = n(), n_unique_paper_id = n_distinct(paper_id), .groups = "drop") %>%
  arrange(source, match_type)

out_summary <- file.path(paths$intermediate, "TableS3_dedup_match_summary.csv")
readr::write_csv(summary_tbl, out_summary)

grp_examples <- M %>%
  count(match_type, paper_id, canonical_key, name = "n_records") %>%
  arrange(desc(n_records)) %>%
  head(200)

out_examples <- file.path(paths$intermediate, "TableS3_dedup_groups_examples.csv")
readr::write_csv(grp_examples, out_examples)

map_tbl <- M %>%
  select(source, source_record_id, paper_id, canonical_key, match_type)

out_map <- file.path(paths$intermediate, "TableS3_record_to_paper_id_map.csv")
readr::write_csv(map_tbl, out_map)

# ----------------------------
# 11) Base canônica (1 linha por paper_id)
# ----------------------------
src_flags <- M %>%
  group_by(paper_id) %>%
  summarise(
    has_scopus = any(source == "scopus"),
    has_wos    = any(source == "wos"),
    n_sources  = n_distinct(source),
    sources    = paste(sort(unique(source)), collapse = "|"),
    .groups = "drop"
  )

M$priority <- dplyr::case_when(
  M$match_type == "DOI" ~ 1L,
  M$match_type == "TITLE_YEAR_FIRSTAUTHOR" ~ 2L,
  M$match_type == "TITLE_YEAR" ~ 3L,
  TRUE ~ 4L
)

nonmiss_score <- function(df) {
  keep <- c("doi","title","year","doc_type_raw","journal","citations_raw","authors_raw","language")
  keep <- intersect(keep, names(df))
  if (length(keep) == 0) return(rep.int(0L, nrow(df)))
  rowSums(!is.na(df[, keep, drop = FALSE]))
}
M$.nonmiss <- nonmiss_score(M)

M_ord <- M %>% arrange(paper_id, priority, desc(.nonmiss), source)

pick_first_non_na <- function(x) {
  x <- x[!is.na(x) & nzchar(as.character(x))]
  if (length(x) == 0) return(NA_character_)
  as.character(x[1])
}
pick_first_int <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_integer_)
  as.integer(x[1])
}

canon <- M_ord %>%
  group_by(paper_id) %>%
  summarise(
    canonical_key = pick_first_non_na(canonical_key),
    doi           = pick_first_non_na(doi),
    title         = pick_first_non_na(title),
    year          = pick_first_int(year),
    doc_type_raw  = pick_first_non_na(doc_type_raw),
    journal       = pick_first_non_na(journal),
    
    citations_scopus = {
      x <- citations_raw[source == "scopus"]
      if (length(x) == 0) NA_real_ else suppressWarnings(max(x, na.rm = TRUE))
    },
    citations_wos = {
      x <- citations_raw[source == "wos"]
      if (length(x) == 0) NA_real_ else suppressWarnings(max(x, na.rm = TRUE))
    },
    citations_any = suppressWarnings(max(c(citations_raw), na.rm = TRUE)),
    
    language = pick_first_non_na(language),
    .groups = "drop"
  ) %>%
  left_join(src_flags, by = "paper_id")

canon$citations_any[is.infinite(canon$citations_any)] <- NA_real_
canon$citations_scopus[is.infinite(canon$citations_scopus)] <- NA_real_
canon$citations_wos[is.infinite(canon$citations_wos)] <- NA_real_

# ----------------------------
# 12) Outputs principais
# ----------------------------
out_long_csv <- file.path(paths$intermediate, "M_merged_records_long.csv")
out_long_rds <- file.path(paths$intermediate, "M_merged_records_long.rds")
out_can_csv  <- file.path(paths$intermediate, "M_merged_dedup_canonical.csv")
out_can_rds  <- file.path(paths$intermediate, "M_merged_dedup_canonical.rds")

readr::write_csv(M, out_long_csv)
saveRDS(M, out_long_rds)
readr::write_csv(canon, out_can_csv)
saveRDS(canon, out_can_rds)

# ----------------------------
# 13) Checks críticos
# ----------------------------
assert_true(nrow(canon) == n_distinct(canon$paper_id), "Falha crítica: paper_id não é único na base canônica.")
assert_true(all(nzchar(canon$paper_id)), "Falha crítica: paper_id vazio detectado.")
assert_true(nrow(canon) <= nrow(M), "Falha crítica: canônico tem mais linhas que registros (impossível).")

n_2026 <- sum(!is.na(canon$year) & canon$year == 2026L)

write_report_section("SUMMARY", c(
  paste0("Scopus records: ", nrow(S_std)),
  paste0("WoS records: ", nrow(W_std)),
  paste0("Merged long records (M): ", nrow(M)),
  paste0("Canonical papers (unique paper_id): ", nrow(canon)),
  paste0("Share missing dedup_key (pre-residual): ", round(share_missing_key, 6)),
  paste0("N records with year==2026 (canonical): ", n_2026),
  "",
  "Sources distribution (canonical):",
  paste(capture.output(print(canon %>% count(sources, sort = TRUE), row.names = FALSE)), collapse = "\n")
))

write_report_section("OUTPUTS", c(
  paste0("WROTE: ", fs::path_rel(out_long_csv, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_long_rds, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_can_csv,  start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_can_rds,  start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_summary,  start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_examples, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_map,      start = project_root))
))

log_msg("WROTE canonical: ", out_can_csv)
log_msg("WROTE summary:   ", out_summary)

# ----------------------------
# 14) Hashes SHA256 (ATUALIZAR — protegido, schema canônico)
# ----------------------------
hash_targets <- unique(c(
  fs::dir_ls(file.path(project_root, "00_raw"), recurse = TRUE, type = "file"),
  fs::dir_ls(file.path(project_root, "01_config"), recurse = TRUE, type = "file"),
  scopus_rds_to_use, wos_rds,
  out_long_csv, out_long_rds, out_can_csv, out_can_rds,
  out_summary, out_examples, out_map,
  paths$log_file, paths$checks_file
))
hash_targets <- hash_targets[file.exists(hash_targets)]
assert_true(length(hash_targets) > 0, "Falha: nenhum arquivo existente para hash.")

update_hash_registry_protected(
  files_abs     = hash_targets,
  registry_path = paths$hashes_file,
  project_root  = project_root,
  script_id     = SCRIPT_ID
)

assert_true(fs::file_exists(paths$hashes_file), "Falha ao atualizar hashes_sha256.csv.")
log_msg("UPDATED hash registry (protected): ", paths$hashes_file)
log_msg("OK: ", SCRIPT_ID, " concluído.")
