############################################################
# 04_00_00_build_field_registry_and_crosswalk_v1.2.1.R
#
# FIX v1.2 (mantido):
#  - Scopus: seleção restritiva (ASJC/Subject Area) e blacklist de metadados (coverage/status/year/n_)
#  - Filtra tokens não-field (ex.: numéricos puros)
#
# Patch v1.2.1 (infra; ZERO RISCO SEMÂNTICO):
#  - Respeita SCIENT_AUDIT_NO_INSTALL=1 (não instala pacotes; hard-fail se faltar)
#  - Hash registry protegido:
#      * leitura robusta (schema legado filepath_relativo e/ou canônico file_relpath)
#      * backup antes de sobrescrever (04_audit/hashes/backups/)
#      * merge + dedup por caminho relativo (chave única)
#      * preserva compatibilidade: mantém filepath_relativo + sha256
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Dependências (NO-INSTALL compat)
# ----------------------------
install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    no_install <- identical(Sys.getenv("SCIENT_AUDIT_NO_INSTALL"), "1")
    if (no_install) {
      stop(
        paste0(
          "Pacotes ausentes e SCIENT_AUDIT_NO_INSTALL=1: ",
          paste(missing, collapse = ", "),
          ". Instale-os previamente e reexecute."
        ),
        call. = FALSE
      )
    } else {
      install.packages(missing, dependencies = TRUE)
    }
  }
}
install_if_missing(c("fs","yaml","readr","dplyr","stringr","tidyr","purrr","digest","tibble"))
library(fs); library(yaml); library(readr); library(dplyr)
library(stringr); library(tidyr); library(purrr); library(digest); library(tibble)

# ----------------------------
# 1) Projeto + paths
# ----------------------------
project_root <- "/Users/joaoalbertoribeiro/Desktop/Scient_Audit"

paths <- list(
  params_yml = file.path(project_root, "01_config", "params.yml"),
  wos_rds = file.path(project_root, "02_intermediate", "wos_imported_raw.rds"),
  scopus_enriched_rds = file.path(project_root, "02_intermediate", "scopus_export_enriched_source_list.rds"),
  scopus_import_rds   = file.path(project_root, "02_intermediate", "scopus_export_imported.rds"),
  
  out_registry  = file.path(project_root, "01_config", "field_registry.csv"),
  out_crosswalk = file.path(project_root, "01_config", "field_crosswalk.csv"),
  out_crosswalk_manual_template = file.path(project_root, "01_config", "field_crosswalk_manual_template.csv"),
  crosswalk_manual_optional     = file.path(project_root, "01_config", "field_crosswalk_manual.csv"),
  
  out_sc_cols = file.path(project_root, "02_intermediate", "TableS11_scopus_candidate_field_columns.csv"),
  out_wos_cols = file.path(project_root, "02_intermediate", "TableS11_wos_candidate_field_columns.csv"),
  out_summary  = file.path(project_root, "02_intermediate", "TableS11_field_registry_summary.csv"),
  out_sc_top   = file.path(project_root, "02_intermediate", "TableS11_scopus_fields_top50.csv"),
  out_wos_top  = file.path(project_root, "02_intermediate", "TableS11_wos_fields_top50.csv"),
  out_cross_status = file.path(project_root, "02_intermediate", "TableS11_crosswalk_status.csv"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  hashes_file   = file.path(project_root, "04_audit", "hashes", "hashes_sha256.csv"),
  hashes_backups = file.path(project_root, "04_audit", "hashes", "backups"),
  
  log_file    = file.path(project_root, "04_audit", "logs", "04_00_00_build_field_registry_and_crosswalk_v1.2.1.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "04_00_00_build_field_registry_and_crosswalk_v1.2.1_checks.txt")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(file.path(project_root, "01_config"))
ensure_dir(file.path(project_root, "02_intermediate"))
ensure_dir(paths$audit_logs); ensure_dir(paths$audit_reports); ensure_dir(paths$audit_hashes)
ensure_dir(paths$hashes_backups)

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
  hdr <- c("",
           paste0("==== ", title, " ===="),
           paste0("Timestamp: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
           paste0("RunID: ", run_id))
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

# ----------------------------
# 1.1) Hash registry protegido (dual schema + backup)
# ----------------------------
safe_read_hash_registry <- function(hashes_path) {
  if (!fs::file_exists(hashes_path)) {
    return(data.frame(filepath_relativo = character(), sha256 = character(), stringsAsFactors = FALSE))
  }
  
  old <- suppressWarnings(
    readr::read_csv(hashes_path, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  )
  names(old) <- tolower(names(old))
  
  has_legacy <- "filepath_relativo" %in% names(old)
  has_canon  <- "file_relpath" %in% names(old)
  
  if (!has_legacy && !has_canon) {
    stop_logged("hashes_sha256.csv não contém filepath_relativo nem file_relpath (schema inválido).")
  }
  if (!("sha256" %in% names(old))) {
    stop_logged("hashes_sha256.csv não contém coluna sha256 (schema inválido).")
  }
  
  if (!has_legacy && has_canon) old$filepath_relativo <- old$file_relpath
  if (has_legacy && !has_canon) old$file_relpath <- old$filepath_relativo
  
  old$filepath_relativo <- as.character(old$filepath_relativo)
  old$file_relpath <- as.character(old$file_relpath)
  old$sha256 <- as.character(old$sha256)
  
  old
}

backup_hash_registry <- function(hashes_path, backup_dir, script_id, run_id) {
  if (!fs::file_exists(hashes_path)) return(invisible(FALSE))
  
  ensure_dir(backup_dir)
  
  stamp <- paste0(run_id, "_", gsub("[^A-Za-z0-9_\\-]+", "_", script_id))
  backup_path <- file.path(backup_dir, paste0("hashes_sha256_", stamp, ".csv"))
  
  k <- 1L
  while (fs::file_exists(backup_path)) {
    k <- k + 1L
    backup_path <- file.path(backup_dir, paste0("hashes_sha256_", stamp, "_", k, ".csv"))
  }
  
  fs::file_copy(hashes_path, backup_path, overwrite = FALSE)
  
  assert_true(fs::file_exists(backup_path),
              paste0("Falha ao criar backup do hashes em: ", backup_path))
  
  invisible(TRUE)
}

update_hashes_protected_dual_schema <- function(root, files, hashes_path, backup_dir, script_id, run_id) {
  files <- unique(files[file.exists(files)])
  info <- fs::file_info(files)
  
  rel <- fs::path_rel(files, start = root)
  
  df_new <- data.frame(
    filepath_relativo = rel,   # legado (obrigatório)
    file_relpath      = rel,   # canônico (compat)
    sha256 = vapply(files, sha256_file, FUN.VALUE = character(1)),
    bytes  = as.character(info$size),
    mtime  = as.character(info$modification_time),
    computed_at = as.character(Sys.time()),
    script = script_id,
    run_id = run_id,
    stringsAsFactors = FALSE
  )
  
  old <- safe_read_hash_registry(hashes_path)
  
  # backup antes de sobrescrever (se existir)
  backup_hash_registry(hashes_path, backup_dir, script_id, run_id)
  
  merged <- rbind_align_cols(old, df_new)
  
  assert_true(all(c("filepath_relativo","sha256") %in% names(merged)),
              "Após merge, hashes não contém colunas mínimas filepath_relativo e sha256.")
  if (!("file_relpath" %in% names(merged))) merged$file_relpath <- merged$filepath_relativo
  
  merged$filepath_relativo <- ifelse(is.na(merged$filepath_relativo) | !nzchar(merged$filepath_relativo),
                                     merged$file_relpath, merged$filepath_relativo)
  merged$file_relpath <- ifelse(is.na(merged$file_relpath) | !nzchar(merged$file_relpath),
                                merged$filepath_relativo, merged$file_relpath)
  
  merged$computed_at <- as.character(merged$computed_at)
  
  key <- ifelse(!is.na(merged$file_relpath) & nzchar(merged$file_relpath),
                merged$file_relpath, merged$filepath_relativo)
  
  ord <- order(key, merged$computed_at)
  merged <- merged[ord, , drop = FALSE]
  merged <- merged[!duplicated(key, fromLast = TRUE), , drop = FALSE]
  
  readr::write_csv(merged, hashes_path)
  assert_true(fs::file_exists(hashes_path), "Falha ao atualizar hashes_sha256.csv.")
}

# ----------------------------
# Inputs
# ----------------------------
script_id <- "04_00_00_build_field_registry_and_crosswalk_v1.2.1"
log_msg("Script: ", script_id)

assert_true(fs::file_exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
params <- yaml::read_yaml(paths$params_yml)

assert_true(fs::file_exists(paths$wos_rds), paste0("WoS RDS não encontrado: ", paths$wos_rds))
scopus_rds_to_use <- if (fs::file_exists(paths$scopus_enriched_rds)) paths$scopus_enriched_rds else paths$scopus_import_rds
assert_true(fs::file_exists(scopus_rds_to_use),
            paste0("Scopus RDS não encontrado. Esperado: ", paths$scopus_enriched_rds, " ou ", paths$scopus_import_rds))

S <- readRDS(scopus_rds_to_use)
W <- readRDS(paths$wos_rds)
assert_true(is.data.frame(S) && nrow(S) > 0, "Scopus inválido/0 linhas.")
assert_true(is.data.frame(W) && nrow(W) > 0, "WoS inválido/0 linhas.")

write_report_section("INPUTS", c(
  paste0("scopus_rds: ", fs::path_rel(scopus_rds_to_use, start = project_root)),
  paste0("wos_rds: ", fs::path_rel(paths$wos_rds, start = project_root)),
  paste0("params_yml: ", fs::path_rel(paths$params_yml, start = project_root))
))

# ----------------------------
# 1) Seleção de colunas (Scopus restritivo; WoS WC/SC/SU)
# ----------------------------
nmsS <- names(S); nmsS_l <- tolower(nmsS)
nmsW <- names(W); nmsW_l <- tolower(nmsW)

sc_whitelist <- grepl("asjc|subject\\s*area|subjectarea|subj\\b", nmsS_l, perl = TRUE)
sc_blacklist <- grepl("coverage|active_status|year|max|min|open_ended|n_asjc|count|issn|eissn", nmsS_l, perl = TRUE)
sc_keep <- nmsS[sc_whitelist & !sc_blacklist]

# fallback: se nada, manter qualquer "asjc" (mesmo com blacklist), mas registrar WARNING
if (length(sc_keep) == 0) {
  sc_keep <- nmsS[grepl("asjc", nmsS_l, perl = TRUE)]
  if (length(sc_keep) == 0) stop_logged("Nenhuma coluna ASJC/Subject Area detectada no Scopus (hard fail).")
  log_msg("WARNING: Scopus sem colunas subject-area limpas; usando fallback apenas com 'asjc' no nome.")
}

# WoS: WC/SC/SU
wos_keep <- character(0)
if ("wc" %in% nmsW_l) wos_keep <- c(wos_keep, nmsW[match("wc", nmsW_l)])
if ("sc" %in% nmsW_l) wos_keep <- c(wos_keep, nmsW[match("sc", nmsW_l)])
if ("su" %in% nmsW_l) wos_keep <- c(wos_keep, nmsW[match("su", nmsW_l)])
wos_keep <- unique(wos_keep)

readr::write_csv(tibble(column_used = sc_keep), paths$out_sc_cols)
readr::write_csv(tibble(column_used = wos_keep), paths$out_wos_cols)

write_report_section("COLUMNS_SELECTED", c(
  "Scopus columns selected:",
  paste0(" - ", sc_keep),
  "",
  "WoS columns selected:",
  if (length(wos_keep) > 0) paste0(" - ", wos_keep) else " - NONE (WoS fields unavailable)"
))

# ----------------------------
# 2) Extração e filtros de tokens
# ----------------------------
preclean_vec <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- gsub("[\r\n\t]+", " ", x)
  x <- str_squish(x)
  x[x == ""] <- NA_character_
  x
}

split_tokens <- function(x) {
  if (is.na(x) || !nzchar(str_squish(x))) return(character(0))
  z <- preclean_vec(x)
  if (is.na(z)) return(character(0))
  segs <- unlist(strsplit(z, "[;|]", perl = TRUE))
  segs <- str_squish(segs)
  segs <- segs[nzchar(segs)]
  if (length(segs) == 0) return(character(0))
  out <- unlist(strsplit(segs, "\\s*/\\s*", perl = TRUE))
  out <- str_squish(out)
  out <- out[nzchar(out)]
  unique(out)
}

norm_token <- function(x) {
  x <- ifelse(is.na(x), NA_character_, as.character(x))
  x <- str_squish(x); x[x == ""] <- NA_character_
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[[:punct:]]+", " ", x)
  x <- gsub("\\s+", " ", x)
  x <- str_squish(x)
  x[x == ""] <- NA_character_
  x
}

token_is_valid_field <- function(tok) {
  if (is.na(tok) || !nzchar(tok)) return(FALSE)
  t0 <- str_squish(tok)
  if (grepl("^\\d{4}$", t0)) return(TRUE)
  if (grepl("^[0-9]+$", t0)) return(FALSE)
  if (!grepl("[A-Za-z]", t0)) return(FALSE)
  if (nchar(gsub("[^A-Za-z0-9]", "", t0)) < 3) return(FALSE)
  TRUE
}

parse_field_token <- function(tok) {
  if (is.na(tok) || !nzchar(str_squish(tok))) return(list(code = NA_character_, label = NA_character_))
  t0 <- str_squish(tok)
  
  m <- str_match(t0, "^(\\d{4})\\s*[-:]?\\s*(.*)$")
  if (!is.na(m[1,2])) {
    code <- m[1,2]
    rest <- str_squish(m[1,3])
    if (!nzchar(rest)) rest <- NA_character_
    return(list(code = code, label = rest))
  }
  
  m2 <- str_match(t0, "^(.*)\\(\\s*(\\d{4})\\s*\\)\\s*$")
  if (!is.na(m2[1,2]) && !is.na(m2[1,3])) {
    lab <- str_squish(m2[1,2]); if (!nzchar(lab)) lab <- NA_character_
    code <- m2[1,3]
    return(list(code = code, label = lab))
  }
  
  list(code = NA_character_, label = t0)
}

make_field_id <- function(scheme, code, label, norm) {
  key <- paste0(scheme, "|", ifelse(is.na(code), "", code), "|", ifelse(is.na(label), "", label), "|", ifelse(is.na(norm), "", norm))
  digest(key, algo = "sha256")
}

extract_fields_from_df <- function(df, cols_use, scheme) {
  cols_use <- cols_use[cols_use %in% names(df)]
  if (length(cols_use) == 0) {
    return(tibble(
      row_id = integer(0),
      field_token = character(0),
      field_norm = character(0),
      evidence_cols = character(0),
      scheme = character(0),
      field_code = character(0),
      field_label = character(0)
    ))
  }
  
  tmp <- df[, cols_use, drop = FALSE]
  txt <- do.call(paste, c(lapply(tmp, function(v) ifelse(is.na(v), "", as.character(v))), sep = " ; "))
  txt <- str_squish(txt); txt[txt == ""] <- NA_character_
  
  token_list <- lapply(txt, split_tokens)
  
  long <- tibble(row_id = seq_len(nrow(df)), token = token_list) %>%
    tidyr::unnest_longer(token, values_to = "field_token") %>%
    mutate(field_token = str_squish(as.character(field_token))) %>%
    filter(!is.na(field_token), nzchar(field_token)) %>%
    filter(vapply(field_token, token_is_valid_field, logical(1))) %>%
    mutate(
      field_norm = norm_token(field_token),
      evidence_cols = paste(cols_use, collapse = "|"),
      scheme = scheme
    )
  
  parsed <- lapply(long$field_token, parse_field_token)
  long$field_code  <- vapply(parsed, function(z) z$code,  FUN.VALUE = character(1))
  long$field_label <- vapply(parsed, function(z) z$label, FUN.VALUE = character(1))
  long$field_label <- ifelse(is.na(long$field_label) | !nzchar(long$field_label), long$field_token, long$field_label)
  
  long
}

sc_long  <- extract_fields_from_df(S, sc_keep, scheme = "scopus")
wos_long <- extract_fields_from_df(W, wos_keep, scheme = "wos")

build_registry <- function(long_df) {
  if (!is.data.frame(long_df) || nrow(long_df) == 0) {
    return(tibble(
      field_id = character(0),
      scheme = character(0),
      field_code = character(0),
      field_label = character(0),
      field_norm = character(0),
      evidence_cols = character(0),
      n_rows_evidence = integer(0)
    ))
  }
  
  long_df %>%
    mutate(
      field_norm = ifelse(is.na(field_norm) | !nzchar(field_norm), norm_token(field_label), field_norm),
      field_code = ifelse(is.na(field_code) | !nzchar(field_code), NA_character_, field_code),
      field_label = str_squish(as.character(field_label))
    ) %>%
    filter(!is.na(field_norm), nzchar(field_norm)) %>%
    group_by(scheme, field_norm) %>%
    summarise(
      field_code = {
        x <- field_code[!is.na(field_code) & nzchar(field_code)]
        if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing = TRUE))[1]
      },
      field_label = {
        x <- field_label[!is.na(field_label) & nzchar(field_label)]
        if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing = TRUE))[1]
      },
      evidence_cols = {
        x <- evidence_cols[!is.na(evidence_cols) & nzchar(evidence_cols)]
        paste(sort(unique(x)), collapse = "||")
      },
      n_rows_evidence = n(),
      .groups = "drop"
    ) %>%
    mutate(
      field_id = vapply(seq_len(n()), function(i) make_field_id(scheme[i], field_code[i], field_label[i], field_norm[i]),
                        FUN.VALUE = character(1))
    ) %>%
    select(field_id, scheme, field_code, field_label, field_norm, evidence_cols, n_rows_evidence)
}

reg_sc  <- build_registry(sc_long)
reg_wos <- build_registry(wos_long)

registry <- bind_rows(reg_sc, reg_wos) %>%
  arrange(scheme, field_label, field_code)

assert_true(nrow(registry) > 0, "Registry de fields ficou vazio (hard fail).")
assert_true(n_distinct(registry$field_id) == nrow(registry), "field_id não-único no registry (hard fail).")
assert_true(nrow(registry %>% filter(is.na(field_norm) | !nzchar(field_norm))) == 0,
            "Há field_norm vazio no registry (hard fail).")

readr::write_csv(registry, paths$out_registry)

crosswalk_identity <- registry %>%
  transmute(
    from_field_id = field_id,
    to_field_id   = field_id,
    method = "identity",
    note   = "initial identity mapping; replace/extend with manual crosswalk if needed"
  )
readr::write_csv(crosswalk_identity, paths$out_crosswalk)

if (!fs::file_exists(paths$out_crosswalk_manual_template)) {
  manual_tpl <- tibble(
    from_scheme = c("scopus","wos"),
    from_field_norm = c("example_norm_token","example_norm_token"),
    to_scheme = c("unified","unified"),
    to_field_label = c("Example Unified Field","Example Unified Field"),
    to_field_id = c("", ""),
    method = c("manual","manual"),
    note = c("fill to map source fields into unified taxonomy used in analysis",
             "fill to map source fields into unified taxonomy used in analysis")
  )
  readr::write_csv(manual_tpl, paths$out_crosswalk_manual_template)
}

cross_status <- tibble(
  metric = c("n_registry_fields_total",
             "n_registry_fields_scopus",
             "n_registry_fields_wos",
             "n_crosswalk_rows",
             "wos_has_fields_detected"),
  value = c(
    nrow(registry),
    sum(registry$scheme == "scopus"),
    sum(registry$scheme == "wos"),
    nrow(crosswalk_identity),
    as.integer(length(wos_keep) > 0)
  )
)
readr::write_csv(cross_status, paths$out_cross_status)

sc_top <- if (nrow(sc_long) > 0) {
  sc_long %>% count(field_norm, field_label, field_code, sort = TRUE) %>% slice_head(n = 50)
} else tibble(field_norm=character(0), field_label=character(0), field_code=character(0), n=integer(0))
readr::write_csv(sc_top, paths$out_sc_top)

wos_top <- if (nrow(wos_long) > 0) {
  wos_long %>% count(field_norm, field_label, field_code, sort = TRUE) %>% slice_head(n = 50)
} else tibble(field_norm=character(0), field_label=character(0), field_code=character(0), n=integer(0))
readr::write_csv(wos_top, paths$out_wos_top)

summary_tbl <- tibble(
  metric = c("n_scopus_rows", "n_wos_rows",
             "n_scopus_selected_cols", "n_wos_selected_cols",
             "n_scopus_fields_registry", "n_wos_fields_registry",
             "n_total_fields_registry"),
  value = c(
    nrow(S), nrow(W),
    length(sc_keep), length(wos_keep),
    nrow(reg_sc), nrow(reg_wos),
    nrow(registry)
  )
)
readr::write_csv(summary_tbl, paths$out_summary)

write_report_section("SUMMARY", c(
  paste0("Scopus rows: ", nrow(S)),
  paste0("WoS rows: ", nrow(W)),
  paste0("Scopus selected cols: ", paste(sc_keep, collapse = " | ")),
  paste0("WoS selected cols: ", if (length(wos_keep)>0) paste(wos_keep, collapse = " | ") else "NONE"),
  paste0("Registry fields (Scopus): ", nrow(reg_sc)),
  paste0("Registry fields (WoS): ", nrow(reg_wos)),
  paste0("Registry fields (Total): ", nrow(registry)),
  paste0("WROTE: 01_config/field_registry.csv"),
  paste0("WROTE: 01_config/field_crosswalk.csv")
))

# ----------------------------
# Hashes (dual schema + backup)
# ----------------------------
hash_targets <- unique(c(
  paths$params_yml,
  paths$wos_rds, scopus_rds_to_use,
  paths$out_registry, paths$out_crosswalk, paths$out_crosswalk_manual_template,
  paths$out_sc_cols, paths$out_wos_cols, paths$out_summary,
  paths$out_sc_top, paths$out_wos_top, paths$out_cross_status,
  paths$log_file, paths$checks_file
))
hash_targets <- unique(hash_targets[file.exists(hash_targets)])

update_hashes_protected_dual_schema(
  root = project_root,
  files = hash_targets,
  hashes_path = paths$hashes_file,
  backup_dir = paths$hashes_backups,
  script_id = script_id,
  run_id = run_id
)

log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: ", script_id, " concluído.")
