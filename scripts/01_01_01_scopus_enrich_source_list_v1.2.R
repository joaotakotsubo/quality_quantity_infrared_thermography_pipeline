############################################################
# 01_01_01_scopus_enrich_source_list_v1.2.2.R
#
# Objetivo:
#   - Enriquecer scopus_export com metadados do scopus_list (Source List)
#   - Selecionar chave de JOIN (source_id, issn, title) de forma auditável e data-driven
#   - NUNCA explodir nem reduzir linhas: nrow(enriched) == nrow(export)
#   - NÃO filtra registros do scopus_export
#
# Auditoria:
#   - sl_match_flag exige .join_key NÃO-NA e ao menos 1 sl_* não-NA
#   - Métricas extras: .key_in_list / .sl_has_values + coverage ampliado
#   - Fingerprint do run no checks: hash do script (se disponível) + sessionInfo + versões de pacotes
#
# Inputs:
#   - 01_config/params.yml
#   - 02_intermediate/scopus_export_imported.rds
#   - 02_intermediate/scopus_list_imported.rds
#
# Outputs (mantidos estáveis para o restante do pipeline):
#   - 02_intermediate/scopus_export_enriched_source_list.rds
#   - 02_intermediate/scopus_export_enriched_source_list.csv
#   - 02_intermediate/TableS1_scopus_source_list_join_coverage.csv
#   - 02_intermediate/TableS1_scopus_source_list_duplicates.csv
#   - 02_intermediate/TableS1_scopus_source_list_duplicate_conflicts.csv
#   - 02_intermediate/TableS1_scopus_source_list_unmatched_keys_sample.csv
#   - 02_intermediate/TableS1_scopus_join_key_missingness.csv
#   - 04_audit/logs/01_01_01_scopus_enrich_source_list_v1.2.log
#   - 04_audit/reports/01_01_01_scopus_enrich_source_list_v1.2_checks.txt
#   - 04_audit/hashes/hashes_sha256.csv (atualizado)
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Identidade do script (apenas auditoria; outputs continuam "v1.2")
# ----------------------------
SCRIPT_ID <- "01_01_01_scopus_enrich_source_list"
SCRIPT_VERSION <- "1.2.2"

# ----------------------------
# 1) Dependências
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
install_if_missing(c("fs", "yaml", "readr", "digest", "dplyr", "stringr"))

library(fs)
library(yaml)
library(readr)
library(digest)
library(dplyr)
library(stringr)

# ----------------------------
# 2) Paths do projeto
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = "/Users/joaoalbertoribeiro/Desktop/Scient_Audit")

paths <- list(
  params_yml     = file.path(project_root, "01_config", "params.yml"),
  intermediate   = file.path(project_root, "02_intermediate"),
  audit_logs     = file.path(project_root, "04_audit", "logs"),
  audit_reports  = file.path(project_root, "04_audit", "reports"),
  audit_hashes   = file.path(project_root, "04_audit", "hashes"),
  
  # nomes mantidos estáveis (v1.2) p/ não quebrar pipeline
  log_file       = file.path(project_root, "04_audit", "logs",    "01_01_01_scopus_enrich_source_list_v1.2.log"),
  checks_file    = file.path(project_root, "04_audit", "reports", "01_01_01_scopus_enrich_source_list_v1.2_checks.txt"),
  hashes_file    = file.path(project_root, "04_audit", "hashes",  "hashes_sha256.csv")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(paths$intermediate)
ensure_dir(paths$audit_logs)
ensure_dir(paths$audit_reports)
ensure_dir(paths$audit_hashes)
ensure_dir(file.path(paths$audit_hashes, "backups"))

# zera log/checks a cada execução
writeLines(character(), paths$log_file, useBytes = TRUE)
writeLines(character(), paths$checks_file, useBytes = TRUE)

log_msg <- function(...) {
  msg <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", paste0(..., collapse = ""))
  cat(msg, "\n")
  cat(msg, "\n", file = paths$log_file, append = TRUE)
}
stop_logged <- function(message) { log_msg("CRITICAL FAIL: ", message); stop(message, call. = FALSE) }
assert_true <- function(cond, msg) if (!isTRUE(cond)) stop_logged(msg)

write_report_section <- function(title, lines) {
  hdr <- c(
    "",
    paste0("==== ", title, " ===="),
    paste0("Timestamp: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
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

# ----------------------------
# 3) Log inicial + fingerprint do run (checks)
# ----------------------------
log_msg("Script: 01_01_01_scopus_enrich_source_list_v1.2.R")
log_msg("SCRIPT_ID: ", SCRIPT_ID, " | SCRIPT_VERSION: ", SCRIPT_VERSION)
log_msg("project_root: ", project_root)

script_self_path <- "01_01_01_scopus_enrich_source_list_v1.2.R"
script_self_hash <- NA_character_
if (file.exists(script_self_path)) {
  script_self_hash <- tryCatch(sha256_file(script_self_path), error = function(e) NA_character_)
}

pkg_versions <- function(pkgs) {
  out <- character(0)
  for (p in pkgs) {
    v <- NA_character_
    if (requireNamespace(p, quietly = TRUE)) v <- as.character(utils::packageVersion(p))
    out <- c(out, paste0(p, ": ", v))
  }
  out
}

write_report_section("RUN FINGERPRINT", c(
  paste0("SCRIPT_ID: ", SCRIPT_ID),
  paste0("SCRIPT_VERSION: ", SCRIPT_VERSION),
  paste0("project_root: ", project_root),
  paste0("script_self_path: ", script_self_path),
  paste0("script_sha256: ", script_self_hash),
  "",
  "package versions:",
  paste0("  - ", pkg_versions(c("fs","yaml","readr","digest","dplyr","stringr"))),
  "",
  "sessionInfo():",
  paste(capture.output(sessionInfo()), collapse = "\n")
))

# ----------------------------
# 4) Ler params.yml + carregar RDS do import
# ----------------------------
assert_true(fs::file_exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
params <- tryCatch(yaml::read_yaml(paths$params_yml), error = function(e) stop_logged(conditionMessage(e)))

scopus_export_rel <- get_param(params, "inputs.scopus_export_csv")
scopus_list_rel   <- get_param(params, "inputs.scopus_list_csv")

export_rds <- file.path(paths$intermediate, "scopus_export_imported.rds")
list_rds   <- file.path(paths$intermediate, "scopus_list_imported.rds")
assert_true(fs::file_exists(export_rds), paste0("RDS não encontrado (rode 01_01_00_import_scopus): ", export_rds))
assert_true(fs::file_exists(list_rds),   paste0("RDS não encontrado (rode 01_01_00_import_scopus): ", list_rds))

sc_export <- readRDS(export_rds)
sc_list   <- readRDS(list_rds)

assert_true(is.data.frame(sc_export) && nrow(sc_export) > 0, "scopus_export_imported.rds inválido/0 linhas.")
assert_true(is.data.frame(sc_list)   && nrow(sc_list) > 0,   "scopus_list_imported.rds inválido/0 linhas.")

log_msg("Loaded export RDS: ", export_rds, " | n=", nrow(sc_export), " p=", ncol(sc_export))
log_msg("Loaded list   RDS: ", list_rds,   " | n=", nrow(sc_list),   " p=", ncol(sc_list))
log_msg("params inputs (audit): export=", scopus_export_rel, " list=", scopus_list_rel)

# ----------------------------
# 5) Detectar colunas candidatas (case-insensitive)
# ----------------------------
pick_col <- function(df, candidates) {
  nms <- names(df); nms_l <- tolower(nms)
  cand_l <- tolower(candidates)
  idx <- match(cand_l, nms_l)
  if (all(is.na(idx))) return(NA_character_)
  nms[idx[which(!is.na(idx))[1]]]
}

cand_source_id <- c("source id", "source-id", "source_id", "sourceid", "srctitleid", "source title id", "source titleid")
cand_issn      <- c("issn", "print issn", "print-issn", "print_issn", "source issn", "issn (print)")
cand_eissn     <- c("eissn", "e-issn", "online issn", "online-issn", "online_issn", "issn (online)")
cand_title     <- c("source title", "source", "journal", "journal name", "publication name", "source name", "sourcetitle", "so")

exp_source_id <- pick_col(sc_export, cand_source_id)
lst_source_id <- pick_col(sc_list,   cand_source_id)

exp_issn  <- pick_col(sc_export, cand_issn)
lst_issn  <- pick_col(sc_list,   cand_issn)
exp_eissn <- pick_col(sc_export, cand_eissn)
lst_eissn <- pick_col(sc_list,   cand_eissn)

exp_title <- pick_col(sc_export, cand_title)
lst_title <- pick_col(sc_list,   cand_title)

write_report_section("DIAGNOSTIC - candidate columns", c(
  paste0("export source_id: ", exp_source_id),
  paste0("list   source_id: ", lst_source_id),
  paste0("export issn:      ", exp_issn),
  paste0("list   issn:      ", lst_issn),
  paste0("export eissn:     ", exp_eissn),
  paste0("list   eissn:     ", lst_eissn),
  paste0("export title:     ", exp_title),
  paste0("list   title:     ", lst_title)
))

# ----------------------------
# 6) Construir chaves normalizadas + avaliar match rate por modo
# ----------------------------
norm_issn <- function(x) {
  x <- ifelse(is.na(x), NA_character_, as.character(x))
  x <- toupper(x)
  tok <- stringr::str_extract(x, "\\d{4}-?\\d{3}[0-9X]")
  tok <- gsub("-", "", tok)
  tok <- gsub("[^0-9X]", "", tok)
  tok[nchar(tok) == 0] <- NA_character_
  tok
}
norm_title <- function(x) {
  x <- ifelse(is.na(x), NA_character_, as.character(x))
  x <- str_squish(tolower(x))
  x[nchar(x) == 0] <- NA_character_
  x
}

build_keys <- function(mode) {
  if (mode == "source_id") {
    if (is.na(exp_source_id) || is.na(lst_source_id)) return(NULL)
    list(export = as.character(sc_export[[exp_source_id]]),
         list   = as.character(sc_list[[lst_source_id]]))
  } else if (mode == "issn") {
    if ((is.na(exp_issn) && is.na(exp_eissn)) || (is.na(lst_issn) && is.na(lst_eissn))) return(NULL)
    exp_a <- if (!is.na(exp_issn))  norm_issn(sc_export[[exp_issn]])  else rep(NA_character_, nrow(sc_export))
    exp_b <- if (!is.na(exp_eissn)) norm_issn(sc_export[[exp_eissn]]) else rep(NA_character_, nrow(sc_export))
    exp_key <- dplyr::coalesce(exp_a, exp_b)
    
    lst_a <- if (!is.na(lst_issn))  norm_issn(sc_list[[lst_issn]])  else rep(NA_character_, nrow(sc_list))
    lst_b <- if (!is.na(lst_eissn)) norm_issn(sc_list[[lst_eissn]]) else rep(NA_character_, nrow(sc_list))
    lst_key <- dplyr::coalesce(lst_a, lst_b)
    
    list(export = exp_key, list = lst_key)
  } else if (mode == "title") {
    if (is.na(exp_title) || is.na(lst_title)) return(NULL)
    list(export = norm_title(sc_export[[exp_title]]),
         list   = norm_title(sc_list[[lst_title]]))
  } else {
    NULL
  }
}

eval_mode <- function(mode) {
  keys <- build_keys(mode)
  if (is.null(keys)) return(NULL)
  expk <- keys$export
  lstk <- keys$list
  
  n_total   <- length(expk)
  n_nonmiss <- sum(!is.na(expk))
  lst_set   <- unique(lstk[!is.na(lstk)])
  n_matched <- sum(!is.na(expk) & expk %in% lst_set)
  
  data.frame(
    mode = mode,
    n_export = n_total,
    n_export_nonmissing_key = n_nonmiss,
    n_list_unique_keys = length(lst_set),
    n_matched = n_matched,
    match_rate_over_all = ifelse(n_total > 0, n_matched / n_total, NA_real_),
    match_rate_over_nonmissing = ifelse(n_nonmiss > 0, n_matched / n_nonmiss, NA_real_),
    stringsAsFactors = FALSE
  )
}

modes <- c("source_id", "issn", "title")
stats <- bind_rows(lapply(modes, eval_mode))
assert_true(nrow(stats) > 0, "Nenhum modo de join viável (sem colunas compatíveis).")

stats$priority <- match(stats$mode, c("source_id", "issn", "title"))
stats <- stats %>% arrange(desc(match_rate_over_nonmissing), priority)

join_mode <- stats$mode[1]
write_report_section("JOIN MODE SELECTION", c(
  "Avaliação de modos (ordenado):",
  paste(capture.output(print(stats, row.names = FALSE)), collapse = "\n"),
  "",
  paste0("SELECTED join_mode: ", join_mode)
))
log_msg("JOIN MODE SELECTED: ", join_mode)

keys_sel <- build_keys(join_mode)
assert_true(!is.null(keys_sel), "Falha interna: keys_sel NULL após seleção de join_mode.")
assert_true(sum(!is.na(keys_sel$export)) > 0, "Join selecionado resultou em 0 join_keys não-missing no export (não prosseguir).")
assert_true(sum(!is.na(keys_sel$list))   > 0, "Join selecionado resultou em 0 join_keys não-missing no list (não prosseguir).")

sc_export2 <- sc_export
sc_list2   <- sc_list
sc_export2$.join_key <- keys_sel$export
sc_list2$.join_key   <- keys_sel$list

# ----------------------------
# 7) Duplicatas no scopus_list + conflitos + dedup determinístico
# ----------------------------
dup_tbl <- sc_list2 %>%
  filter(!is.na(.join_key)) %>%
  count(.join_key, name = "n") %>%
  filter(n > 1) %>%
  arrange(desc(n))

out_dups <- file.path(paths$intermediate, "TableS1_scopus_source_list_duplicates.csv")
readr::write_csv(dup_tbl, out_dups)

conflict_summary <- data.frame()
if (nrow(dup_tbl) > 0) {
  keys <- dup_tbl$.join_key
  sub <- sc_list2 %>% filter(.join_key %in% keys)
  cols_to_check <- setdiff(names(sub), ".join_key")
  
  conf <- lapply(cols_to_check, function(cn) {
    sub %>%
      group_by(.join_key) %>%
      summarise(nd = n_distinct(.data[[cn]], na.rm = TRUE), .groups = "drop") %>%
      summarise(n_keys_with_conflict = sum(nd > 1, na.rm = TRUE), .groups = "drop") %>%
      mutate(column = cn)
  })
  conflict_summary <- bind_rows(conf) %>% arrange(desc(n_keys_with_conflict))
}
out_conf <- file.path(paths$intermediate, "TableS1_scopus_source_list_duplicate_conflicts.csv")
readr::write_csv(conflict_summary, out_conf)

nonmiss_count <- function(df) {
  m <- df[, setdiff(names(df), ".join_key"), drop = FALSE]
  rowSums(!is.na(m))
}

sc_list_dedup <- sc_list2 %>%
  mutate(.nonmiss = nonmiss_count(sc_list2),
         .rowid = dplyr::row_number()) %>%
  arrange(.join_key, desc(.nonmiss), .rowid) %>%
  group_by(.join_key) %>%
  slice(1) %>%
  ungroup() %>%
  select(-.nonmiss, -.rowid)

# ----------------------------
# 8) LEFT JOIN + prefixo sl_ (sem explodir linhas)
# ----------------------------
sl_cols <- setdiff(names(sc_list_dedup), ".join_key")
names(sc_list_dedup)[match(sl_cols, names(sc_list_dedup))] <- paste0("sl_", sl_cols)

enriched <- sc_export2 %>% left_join(sc_list_dedup, by = ".join_key")

assert_true(
  nrow(enriched) == nrow(sc_export2),
  paste0("Falha crítica: nrow(enriched) != nrow(export). export=",
         nrow(sc_export2), " enriched=", nrow(enriched),
         " (possível explosão/filtragem).")
)

key_set_dedup <- unique(sc_list_dedup$.join_key)
enriched$.key_in_list <- !is.na(enriched$.join_key) & (enriched$.join_key %in% key_set_dedup)

sl_any <- grep("^sl_", names(enriched), value = TRUE)
if (length(sl_any) > 0) {
  has_sl_values <- rowSums(!is.na(enriched[, sl_any, drop = FALSE])) > 0
} else {
  has_sl_values <- rep(FALSE, nrow(enriched))
}
enriched$.sl_has_values <- has_sl_values

enriched$sl_match_flag <- (!is.na(enriched$.join_key)) & has_sl_values

n_total <- nrow(enriched)
n_key_nonmiss <- sum(!is.na(enriched$.join_key))
n_matched <- sum(enriched$sl_match_flag, na.rm = TRUE)

assert_true(
  n_matched <= n_key_nonmiss,
  paste0("Falha crítica: n_matched (", n_matched, ") > n_export_nonmissing_key (", n_key_nonmiss, ").")
)

match_rate_all <- ifelse(n_total > 0, n_matched / n_total, NA_real_)
match_rate_nonmiss <- ifelse(n_key_nonmiss > 0, n_matched / n_key_nonmiss, NA_real_)
assert_true(
  is.na(match_rate_nonmiss) || match_rate_nonmiss <= 1,
  paste0("Falha crítica: match_rate_over_nonmissing_key > 1 (", match_rate_nonmiss, ").")
)

n_key_in_list <- sum(enriched$.key_in_list, na.rm = TRUE)
match_rate_key_in_list_over_nonmissing <- ifelse(n_key_nonmiss > 0, n_key_in_list / n_key_nonmiss, NA_real_)

coverage <- data.frame(
  join_mode = join_mode,
  n_total_export = n_total,
  n_export_nonmissing_key = n_key_nonmiss,
  n_matched = n_matched,
  match_rate_over_all = match_rate_all,
  match_rate_over_nonmissing_key = match_rate_nonmiss,
  n_list_rows = nrow(sc_list2),
  n_list_dedup_rows = nrow(sc_list_dedup),
  n_list_dup_keys = nrow(dup_tbl),
  n_key_in_list = n_key_in_list,
  match_rate_key_in_list_over_nonmissing = match_rate_key_in_list_over_nonmissing,
  stringsAsFactors = FALSE
)

out_cov <- file.path(paths$intermediate, "TableS1_scopus_source_list_join_coverage.csv")
readr::write_csv(coverage, out_cov)

key_missing_tbl <- data.frame(
  metric = c("n_total_export", "n_join_key_missing", "share_join_key_missing"),
  value  = c(
    n_total,
    n_total - n_key_nonmiss,
    ifelse(n_total > 0, (n_total - n_key_nonmiss)/n_total, NA_real_)
  ),
  stringsAsFactors = FALSE
)
out_keymiss <- file.path(paths$intermediate, "TableS1_scopus_join_key_missingness.csv")
readr::write_csv(key_missing_tbl, out_keymiss)

unmatched <- enriched %>%
  filter(!is.na(.join_key) & !.key_in_list) %>%
  count(.join_key, name = "n_export_rows") %>%
  arrange(desc(n_export_rows)) %>%
  head(200)

out_unmatched <- file.path(paths$intermediate, "TableS1_scopus_source_list_unmatched_keys_sample.csv")
readr::write_csv(unmatched, out_unmatched)

# ----------------------------
# 9) Salvar outputs principais
# ----------------------------
out_rds <- file.path(paths$intermediate, "scopus_export_enriched_source_list.rds")
out_csv <- file.path(paths$intermediate, "scopus_export_enriched_source_list.csv")

saveRDS(enriched, out_rds)
readr::write_csv(enriched, out_csv)

write_report_section("JOIN - summary (no row cuts)", c(
  paste0("SCRIPT_ID: ", SCRIPT_ID),
  paste0("SCRIPT_VERSION: ", SCRIPT_VERSION),
  paste0("JOIN mode selected: ", join_mode),
  paste0("Export rows: ", n_total, " (preserved; no filtering)"),
  paste0("Non-missing join_key rows: ", n_key_nonmiss),
  paste0("Keys present in list_dedup: ", n_key_in_list),
  paste0("Matched rows (sl_match_flag): ", n_matched),
  paste0("Match rate (all): ", round(match_rate_all, 4)),
  paste0("Match rate (non-missing key): ", round(match_rate_nonmiss, 4)),
  paste0("Key-in-list rate (non-missing key): ", round(match_rate_key_in_list_over_nonmissing, 4)),
  paste0("Join-key missing share: ", round(as.numeric(key_missing_tbl$value[3]), 4)),
  "",
  paste0("WROTE: ", fs::path_rel(out_rds, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_csv, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_cov, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_keymiss, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_dups, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_conf, start = project_root)),
  paste0("WROTE: ", fs::path_rel(out_unmatched, start = project_root))
))

assert_true(fs::file_exists(out_rds), "Falha: scopus_export_enriched_source_list.rds não foi criado.")
assert_true(fs::file_exists(out_csv), "Falha: scopus_export_enriched_source_list.csv não foi criado.")
assert_true(fs::file_exists(out_cov), "Falha: TableS1_scopus_source_list_join_coverage.csv não foi criado.")
assert_true(fs::file_exists(out_keymiss), "Falha: TableS1_scopus_join_key_missingness.csv não foi criado.")
assert_true(fs::file_exists(out_dups), "Falha: TableS1_scopus_source_list_duplicates.csv não foi criado.")
assert_true(fs::file_exists(out_conf), "Falha: TableS1_scopus_source_list_duplicate_conflicts.csv não foi criado.")
assert_true(fs::file_exists(out_unmatched), "Falha: TableS1_scopus_source_list_unmatched_keys_sample.csv não foi criado.")

log_msg("OK: outputs de enriquecimento escritos em 02_intermediate/.")

# ----------------------------
# 10) Hashes SHA256 (ATUALIZAR COM PROTEÇÃO DE SCHEMA — SÓ AQUI MUDA)
#     - Aceita schemas legados
#     - Normaliza e reescreve em schema canônico mínimo
#     - Backup automático
# ----------------------------

# Schema canônico mínimo (o resto pode existir, mas este conjunto sempre será escrito)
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
  
  # Mapeamentos legados mais comuns -> canônico
  ren_map <- list(
    file_relpath  = c("file_relpath", "filepath_relativo", "filepath_relative", "path_rel", "relative_path"),
    timestamp_utc = c("timestamp_utc", "computed_at", "computed_at_utc", "timestamp", "computed_at_time"),
    script_id     = c("script_id", "script", "script_name"),
    mtime_utc     = c("mtime_utc", "mtime", "modification_time", "mtime_time"),
    bytes         = c("bytes", "size", "filesize")
  )
  
  pick_first <- function(cands) {
    cands[cands %in% names(df)][1]
  }
  
  # cria cópia e faz renames se necessário
  for (target in names(ren_map)) {
    src <- pick_first(ren_map[[target]])
    if (!is.na(src) && nzchar(src) && src != target) {
      names(df)[names(df) == src] <- target
    }
  }
  
  # garante colunas canônicas (como character)
  for (cc in CANON_COLS) if (!cc %in% names(df)) df[[cc]] <- NA_character_
  df <- df[, CANON_COLS, drop = FALSE]
  
  # normaliza vazios -> NA
  df$file_relpath[df$file_relpath == ""] <- NA_character_
  df$sha256[df$sha256 == ""] <- NA_character_
  
  df
}

backup_hash_registry <- function(registry_path) {
  if (!fs::file_exists(registry_path)) return(invisible(NULL))
  backups_dir <- file.path(dirname(registry_path), "backups")
  if (!dir.exists(backups_dir)) dir.create(backups_dir, recursive = TRUE, showWarnings = FALSE)
  tsb <- format(Sys.time(), "%Y%m%dT%H%M%SZ") # mantém padrão simples; sem mexer em fuso
  backup_path <- file.path(backups_dir, paste0("hashes_sha256_backup_", tsb, ".csv"))
  ok <- file.copy(registry_path, backup_path, overwrite = FALSE)
  if (isTRUE(ok)) log_msg("Backed up hash registry to: ", backup_path)
  invisible(backup_path)
}

sha256_file_local <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

update_hash_registry_protected <- function(files_abs, registry_path, project_root, script_id) {
  files_abs <- normalizePath(files_abs, winslash = "/", mustWork = FALSE)
  files_abs <- files_abs[file.exists(files_abs)]
  assert_true(length(files_abs) > 0, "Hash update: nenhum arquivo existente para hashear.")
  
  # backup antes de mexer
  if (fs::file_exists(registry_path)) backup_hash_registry(registry_path)
  
  # leitura tolerante a legado
  df_old <- safe_read_hash_registry(registry_path)
  
  # relpath robusto
  escape_root <- gsub("([\\^\\$\\.|\\+\\(\\)\\[\\]\\{\\}\\\\])","\\\\\\1", normalizePath(project_root, winslash="/", mustWork=FALSE))
  relpath <- function(f) sub(paste0("^", escape_root, "/?"), "", normalizePath(f, winslash="/", mustWork=FALSE))
  
  now_utc <- format(as.POSIXct(Sys.time(), tz="UTC"), "%Y-%m-%dT%H:%M:%SZ")
  
  df_new <- data.frame(
    timestamp_utc = rep(now_utc, length(files_abs)),
    file_relpath  = vapply(files_abs, relpath, character(1)),
    sha256        = vapply(files_abs, sha256_file_local, character(1)),
    bytes         = vapply(files_abs, function(f) as.character(as.numeric(file.info(f)$size)), character(1)),
    mtime_utc     = vapply(files_abs, function(f) {
      mt <- file.info(f)$mtime
      format(as.POSIXct(mt, tz="UTC"), "%Y-%m-%dT%H:%M:%SZ")
    }, character(1)),
    script_id     = rep(script_id, length(files_abs)),
    stringsAsFactors = FALSE
  )
  
  # remove registros antigos dos mesmos arquivos (mantém último)
  df_out <- df_old[!(df_old$file_relpath %in% df_new$file_relpath), , drop = FALSE]
  df_out <- rbind(df_out, df_new)
  
  # drop de linhas inutilizáveis (evita “linhas incompletas” contaminando)
  before_n <- nrow(df_out)
  df_out <- df_out[!(is.na(df_out$file_relpath) | is.na(df_out$sha256)), , drop = FALSE]
  dropped <- before_n - nrow(df_out)
  if (dropped > 0) log_msg("WARN: dropped ", dropped, " legacy/incomplete hash rows (missing file_relpath or sha256).")
  
  readr::write_csv(df_out, registry_path, na = "")
  invisible(df_new)
}

# targets deste script (não mexe em outros artefatos fora do que já é padrão no pipeline)
hash_targets <- unique(c(
  fs::dir_ls(file.path(project_root, "00_raw"), recurse = TRUE, type = "file"),
  fs::dir_ls(file.path(project_root, "01_config"), recurse = TRUE, type = "file"),
  out_rds, out_csv, out_cov, out_dups, out_conf, out_unmatched, out_keymiss,
  paths$log_file, paths$checks_file
))
assert_true(all(fs::file_exists(hash_targets)),
            "Falha: pelo menos um target de hash não existe (verifique outputs/paths).")

update_hash_registry_protected(
  files_abs    = hash_targets,
  registry_path= paths$hashes_file,
  project_root = project_root,
  script_id    = "01_01_01_scopus_enrich_source_list_v1.2"
)

assert_true(fs::file_exists(paths$hashes_file), "Falha ao atualizar hashes_sha256.csv.")
log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: ", SCRIPT_ID, " v", SCRIPT_VERSION, " concluído.")
