############################################################
# 03_01_00_build_countries_set_v2.2.R
#
# (HASH-ONLY PATCH: zero risco semântico)
#   - Mantém 100% da lógica do v2.2
#   - Apenas blinda a etapa 14) Hashes:
#       * backup do hashes_sha256.csv
#       * leitura compatível com schema legado e canônico
#       * escrita preservando colunas existentes (union schema)
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Dependências
# ----------------------------
install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) install.packages(missing, dependencies = TRUE)
}
install_if_missing(c("fs","yaml","readr","digest","dplyr","stringr","tidyr","purrr","countrycode"))

library(fs); library(yaml); library(readr); library(digest)
library(dplyr); library(stringr); library(tidyr); library(purrr); library(countrycode)

# ----------------------------
# 1) Projeto + paths
# ----------------------------
project_root <- "/Users/joaoalbertoribeiro/Desktop/Scient_Audit"

paths <- list(
  params_yml = file.path(project_root, "01_config", "params.yml"),
  
  country_registry = file.path(project_root, "01_config", "country_registry.csv"),
  country_aliases  = file.path(project_root, "01_config", "country_aliases.csv"),
  country_dict     = file.path(project_root, "01_config", "country_dictionary.csv"),
  
  wos_rds = file.path(project_root, "02_intermediate", "wos_imported_raw.rds"),
  scopus_enriched_rds = file.path(project_root, "02_intermediate", "scopus_export_enriched_source_list.rds"),
  scopus_import_rds   = file.path(project_root, "02_intermediate", "scopus_export_imported.rds"),
  canon_rds = file.path(project_root, "02_intermediate", "M_merged_dedup_canonical.rds"),
  canon_csv = file.path(project_root, "02_intermediate", "M_merged_dedup_canonical.csv"),
  map_file  = file.path(project_root, "02_intermediate", "TableS3_record_to_paper_id_map.csv"),
  
  out_docs = file.path(project_root, "02_intermediate", "docs_with_countries.csv"),
  out_cov_source  = file.path(project_root, "02_intermediate", "TableS6_country_extraction_coverage_by_source.csv"),
  out_cov_papers  = file.path(project_root, "02_intermediate", "TableS6_country_extraction_coverage_by_paper_sources.csv"),
  out_methods     = file.path(project_root, "02_intermediate", "TableS6_country_extraction_methods_summary.csv"),
  out_unmatched   = file.path(project_root, "02_intermediate", "TableS6_country_tokens_unmatched_top.csv"),
  out_missing_pap = file.path(project_root, "02_intermediate", "TableS6_papers_without_countries_after_all_sources.csv"),
  out_sc_cols     = file.path(project_root, "02_intermediate", "TableS6_scopus_candidate_columns_used.csv"),
  out_wos_cols    = file.path(project_root, "02_intermediate", "TableS6_wos_fields_used.csv"),
  out_filter_summary = file.path(project_root, "02_intermediate", "TableS6_country_token_filters_summary.csv"),
  out_filtered_top   = file.path(project_root, "02_intermediate", "TableS6_country_tokens_filtered_out_top.csv"),
  out_norm_methods   = file.path(project_root, "02_intermediate", "TableS6_country_normalization_methods_summary.csv"),
  out_before_after   = file.path(project_root, "02_intermediate", "TableS6_country_coverage_before_after.csv"),
  
  # NEW (v2.2)
  out_not_in_registry = file.path(project_root, "02_intermediate", "TableS6_country_tokens_not_in_registry_top.csv"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  hashes_file   = file.path(project_root, "04_audit", "hashes", "hashes_sha256.csv"),
  
  log_file    = file.path(project_root, "04_audit", "logs", "03_01_00_build_countries_set_v2.2.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "03_01_00_build_countries_set_v2.2_checks.txt")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(file.path(project_root, "02_intermediate"))
ensure_dir(paths$audit_logs); ensure_dir(paths$audit_reports); ensure_dir(paths$audit_hashes)
ensure_dir(file.path(paths$audit_hashes, "backups"))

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
  hdr <- c("", paste0("==== ", title, " ===="),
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
  
  a2 <- add_missing(a, cols)
  b2 <- add_missing(b, cols)
  
  for (cn in cols) {
    if (is.factor(a2[[cn]])) a2[[cn]] <- as.character(a2[[cn]])
    if (is.factor(b2[[cn]])) b2[[cn]] <- as.character(b2[[cn]])
  }
  rbind(a2, b2)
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
assert_true(fs::file_exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
params <- yaml::read_yaml(paths$params_yml)

miss_warn <- as.numeric(get_param(params, "country.missing_warn_threshold", default = NA))
miss_fail <- as.numeric(get_param(params, "country.missing_fail_threshold", default = NA))

assert_true(fs::file_exists(paths$wos_rds), paste0("WoS RDS não encontrado: ", paths$wos_rds))
scopus_rds_to_use <- if (fs::file_exists(paths$scopus_enriched_rds)) paths$scopus_enriched_rds else paths$scopus_import_rds
assert_true(fs::file_exists(scopus_rds_to_use),
            paste0("Scopus RDS não encontrado. Esperado: ", paths$scopus_enriched_rds, " ou ", paths$scopus_import_rds))

canon_path <- if (fs::file_exists(paths$canon_rds)) paths$canon_rds else paths$canon_csv
assert_true(fs::file_exists(canon_path), "Base canônica não encontrada (M_merged_dedup_canonical.rds ou .csv).")
assert_true(fs::file_exists(paths$map_file), paste0("Mapa record->paper_id não encontrado: ", paths$map_file))

assert_true(fs::file_exists(paths$country_registry), paste0("country_registry.csv não encontrado: ", paths$country_registry))
assert_true(fs::file_exists(paths$country_aliases),  paste0("country_aliases.csv não encontrado: ", paths$country_aliases))

log_msg("Script: 03_01_00_build_countries_set_v2.2.R")
log_msg("Scopus RDS: ", scopus_rds_to_use)
log_msg("WoS RDS: ", paths$wos_rds)
log_msg("Canonical: ", canon_path)
log_msg("Map: ", paths$map_file)
log_msg("Registry: ", paths$country_registry)
log_msg("Aliases: ", paths$country_aliases)
log_msg("Dictionary (optional): ", paths$country_dict)

write_report_section("INPUTS", c(
  paste0("scopus_rds: ", fs::path_rel(scopus_rds_to_use, start = project_root)),
  paste0("wos_rds: ", fs::path_rel(paths$wos_rds, start = project_root)),
  paste0("canon: ", fs::path_rel(canon_path, start = project_root)),
  paste0("map: ", fs::path_rel(paths$map_file, start = project_root)),
  paste0("country_registry: ", fs::path_rel(paths$country_registry, start = project_root)),
  paste0("country_aliases: ", fs::path_rel(paths$country_aliases, start = project_root)),
  paste0("country_dictionary (optional): ", if (fs::file_exists(paths$country_dict)) fs::path_rel(paths$country_dict, start = project_root) else "NOT FOUND (ok)")
))

# ----------------------------
# 3) Carregar dados base
# ----------------------------
W <- readRDS(paths$wos_rds)
S <- readRDS(scopus_rds_to_use)
canon <- if (grepl("\\.rds$", canon_path, ignore.case = TRUE)) readRDS(canon_path) else readr::read_csv(canon_path, show_col_types = FALSE)
map_tbl <- readr::read_csv(paths$map_file, show_col_types = FALSE)

assert_true(is.data.frame(W) && nrow(W) > 0, "WoS inválido/0 linhas.")
assert_true(is.data.frame(S) && nrow(S) > 0, "Scopus inválido/0 linhas.")
assert_true(is.data.frame(canon) && nrow(canon) > 0, "Canônico inválido/0 linhas.")
assert_true(is.data.frame(map_tbl) && nrow(map_tbl) > 0, "Map inválido/0 linhas.")

assert_true("paper_id" %in% names(canon), "Canônico não tem paper_id.")
canon$paper_id <- as.character(canon$paper_id)

req_map <- c("source", "source_record_id", "paper_id")
assert_true(all(req_map %in% names(map_tbl)),
            paste0("Map não contém colunas mínimas: ", paste(setdiff(req_map, names(map_tbl)), collapse = ", ")))

map_tbl <- map_tbl %>%
  mutate(source = as.character(source),
         source_record_id = as.character(source_record_id),
         paper_id = as.character(paper_id))

map_scopus <- map_tbl %>% filter(source == "scopus")
map_wos    <- map_tbl %>% filter(source == "wos")

# ----------------------------
# 4) Carregar registry + aliases + dictionary
# ----------------------------
pick_any_col <- function(df, candidates) {
  nms <- names(df); nms_l <- tolower(nms)
  cand_l <- tolower(candidates)
  idx <- match(cand_l, nms_l)
  if (all(is.na(idx))) return(NA_character_)
  nms[idx[which(!is.na(idx))[1]]]
}

REG0 <- suppressWarnings(readr::read_csv(paths$country_registry, show_col_types = FALSE))
names(REG0) <- tolower(names(REG0))

reg_country_col <- pick_any_col(REG0, c("country", "country_name", "name"))
reg_iso3_col    <- pick_any_col(REG0, c("iso3", "iso3c", "iso3_code"))
assert_true(!is.na(reg_country_col) && !is.na(reg_iso3_col),
            "country_registry.csv deve conter colunas equivalentes a: country e iso3 (case-insensitive).")

REG <- REG0 %>%
  transmute(
    country = str_squish(as.character(.data[[reg_country_col]])),
    iso3    = toupper(str_squish(as.character(.data[[reg_iso3_col]])))
  ) %>%
  filter(!is.na(country), nzchar(country), !is.na(iso3), nzchar(iso3)) %>%
  distinct(country, iso3, .keep_all = TRUE)

assert_true(nrow(REG) >= 180, paste0("country_registry.csv parece incompleto. n=", nrow(REG), " (esperado ~218 WB)."))

reg_country_map <- setNames(REG$country, tolower(REG$country))   # lower(name) -> canonical
reg_iso3_map    <- setNames(REG$country, toupper(REG$iso3))      # ISO3 -> canonical
reg_country_set_lower <- names(reg_country_map)

canonize_to_registry <- function(country_name) {
  if (is.na(country_name) || !nzchar(str_squish(country_name))) return(NA_character_)
  cn <- str_squish(as.character(country_name))
  cn_l <- tolower(cn)
  
  if (cn_l %in% reg_country_set_lower) return(unname(reg_country_map[[cn_l]]))
  
  iso3 <- suppressWarnings(countrycode(cn, origin = "country.name", destination = "iso3c", warn = FALSE))
  if (!is.na(iso3) && nzchar(iso3)) {
    iso3 <- toupper(str_squish(iso3))
    if (iso3 %in% names(reg_iso3_map)) return(unname(reg_iso3_map[[iso3]]))
  }
  NA_character_
}

AL0 <- suppressWarnings(readr::read_csv(paths$country_aliases, show_col_types = FALSE))
names(AL0) <- tolower(names(AL0))

al_alias_col   <- pick_any_col(AL0, c("alias", "original_country", "token", "raw"))
al_country_col <- pick_any_col(AL0, c("country", "standardized_country", "canonical_country"))
assert_true(!is.na(al_alias_col) && !is.na(al_country_col),
            "country_aliases.csv deve conter colunas equivalentes a: alias e country (case-insensitive).")

AL <- AL0 %>%
  transmute(
    alias = str_squish(tolower(as.character(.data[[al_alias_col]]))),
    country_raw = str_squish(as.character(.data[[al_country_col]]))
  ) %>%
  filter(!is.na(alias), nzchar(alias), !is.na(country_raw), nzchar(country_raw)) %>%
  mutate(country = vapply(country_raw, canonize_to_registry, FUN.VALUE = character(1))) %>%
  filter(!is.na(country), nzchar(country)) %>%
  select(alias, country)

alias_conf <- AL %>%
  group_by(alias) %>%
  summarise(n_countries = n_distinct(country),
            countries = paste(sort(unique(country)), collapse = " | "),
            .groups = "drop") %>%
  filter(n_countries > 1) %>%
  arrange(desc(n_countries))

assert_true(nrow(alias_conf) == 0,
            paste0("Alias conflicts detectados (alias -> >1 country). Corrija em 01_config/country_aliases.csv. Ex.: ",
                   if (nrow(alias_conf) > 0) alias_conf$alias[1] else ""))

AL_dedup <- AL %>% distinct(alias, .keep_all = TRUE)
alias_map <- setNames(AL_dedup$country, AL_dedup$alias)

dict_map <- character(0)
dict_n <- 0L
if (fs::file_exists(paths$country_dict)) {
  D0 <- suppressWarnings(readr::read_csv(paths$country_dict, show_col_types = FALSE))
  names(D0) <- tolower(names(D0))
  d_orig <- pick_any_col(D0, c("original_country","alias","token","raw"))
  d_std  <- pick_any_col(D0, c("standardized_country","country","canonical_country"))
  if (!is.na(d_orig) && !is.na(d_std) && nrow(D0) > 0) {
    D <- D0 %>%
      transmute(
        original_country = str_squish(tolower(as.character(.data[[d_orig]]))),
        standardized_raw = str_squish(as.character(.data[[d_std]]))
      ) %>%
      filter(!is.na(original_country), nzchar(original_country),
             !is.na(standardized_raw), nzchar(standardized_raw)) %>%
      mutate(standardized_country = vapply(standardized_raw, canonize_to_registry, FUN.VALUE = character(1))) %>%
      filter(!is.na(standardized_country), nzchar(standardized_country)) %>%
      distinct(original_country, .keep_all = TRUE)
    
    if (nrow(D) > 0) {
      dict_map <- setNames(D$standardized_country, D$original_country)
      dict_n <- nrow(D)
    }
  }
}

write_report_section("REGISTRY/ALIASES/DICTIONARY", c(
  paste0("registry rows: ", nrow(REG)),
  paste0("aliases rows (usable after WB alignment): ", nrow(AL_dedup)),
  paste0("dictionary rows (usable after WB alignment): ", dict_n),
  paste0("alias conflicts (n): ", nrow(alias_conf))
))

# ----------------------------
# 5) Extração de tokens (idem v2.1)  [NÃO ALTERADO]
# ----------------------------
preclean_aff_text_vec <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- gsub("[\r\n\t]+", " ", x)
  x <- str_squish(x)
  
  x <- gsub("\\b[[:alnum:]._+%\\-]+@[[:alnum:].\\-]+\\.[[:alpha:]]{2,}\\b", " ", x, perl = TRUE)
  x <- gsub("\\bhttps?://\\S+\\b", " ", x, perl = TRUE)
  x <- gsub("\\bwww\\.\\S+\\b", " ", x, perl = TRUE)
  x <- gsub("\\b[[:alnum:]_\\-]+\\.[[:alnum:]_\\-\\.]+\\b", " ", x, perl = TRUE)
  
  str_squish(x)
}

clean_candidate_vec <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- str_squish(x)
  x <- gsub("\\.$", "", x)
  x <- gsub("^\\(", "", x); x <- gsub("\\)$", "", x)
  x <- gsub("^\\[", "", x); x <- gsub("\\]$", "", x)
  x <- str_squish(x)
  x[x == ""] <- NA_character_
  x
}

extract_tokens_one <- function(txt) {
  if (is.na(txt) || !nzchar(str_squish(txt))) return(character(0))
  z <- preclean_aff_text_vec(txt)
  if (!nzchar(z)) return(character(0))
  
  segs <- unlist(strsplit(z, "[;|]", perl = TRUE))
  segs <- str_squish(segs)
  segs <- segs[nzchar(segs)]
  if (length(segs) == 0) return(character(0))
  
  out <- character(0)
  for (s in segs) {
    if (grepl(",", s, fixed = TRUE)) {
      parts <- unlist(strsplit(s, ",", fixed = TRUE))
      cand <- tail(parts, 1)
    } else {
      cand <- str_extract(s, "[A-Za-z][A-Za-z .'-]*$")
    }
    cand <- clean_candidate_vec(cand)
    if (!is.na(cand)) out <- c(out, cand)
  }
  unique(out)
}

token_filter_reason_one <- function(tok) {
  if (is.na(tok) || !nzchar(str_squish(tok))) return("empty")
  t0 <- str_squish(as.character(tok))
  tl <- tolower(t0)
  
  if (grepl("@", t0, fixed = TRUE)) return("email_like")
  if (grepl("\\bhttps?\\b", tl, perl = TRUE) || grepl("www\\.", tl, fixed = TRUE)) return("url_like")
  if (grepl("\\d", t0, perl = TRUE)) return("has_digits")
  if (nchar(gsub("\\s+", "", t0)) < 2) return("too_short")
  if (grepl("[/\\\\_]", t0, perl = TRUE)) return("path_like")
  
  if (grepl("\\.", t0, fixed = TRUE)) {
    if (grepl("^[A-Za-z\\.]{2,10}$", t0)) return(NA_character_)
    return("dot_noise")
  }
  
  NA_character_
}

# normalize_to_country_one()  [NÃO ALTERADO]
normalize_to_country_one <- function(tok) {
  if (is.na(tok) || !nzchar(str_squish(tok))) {
    return(list(country_std = NA_character_, method = "empty"))
  }
  
  t0 <- str_squish(as.character(tok))
  
  if (grepl("\\.", t0, fixed = TRUE) && grepl("^[A-Za-z\\.]{2,10}$", t0)) {
    t0 <- gsub("\\.", "", t0)
    t0 <- str_squish(t0)
  }
  t1 <- tolower(t0)
  
  if (length(dict_map) > 0 && (t1 %in% names(dict_map))) {
    cand <- dict_map[[t1]]
    return(list(country_std = cand, method = "dictionary"))
  }
  
  if (length(alias_map) > 0 && (t1 %in% names(alias_map))) {
    cand <- alias_map[[t1]]
    return(list(country_std = cand, method = "alias"))
  }
  
  if (t1 %in% reg_country_set_lower) {
    return(list(country_std = unname(reg_country_map[[t1]]), method = "registry_name"))
  }
  
  if (nchar(t0) == 3 && grepl("^[A-Za-z]{3}$", t0)) {
    iso3 <- toupper(t0)
    if (iso3 %in% names(reg_iso3_map)) {
      return(list(country_std = unname(reg_iso3_map[[iso3]]), method = "iso3_registry"))
    }
    cc_iso3 <- suppressWarnings(countrycode(iso3, origin = "iso3c", destination = "country.name", warn = FALSE))
    cand <- canonize_to_registry(cc_iso3)
    if (!is.na(cand)) return(list(country_std = cand, method = "iso3_countrycode_to_registry"))
    return(list(country_std = NA_character_, method = "unmatched"))
  }
  
  if (nchar(t0) == 2 && grepl("^[A-Za-z]{2}$", t0)) {
    iso2 <- toupper(t0)
    iso3 <- suppressWarnings(countrycode(iso2, origin = "iso2c", destination = "iso3c", warn = FALSE))
    if (!is.na(iso3) && nzchar(iso3)) {
      iso3 <- toupper(str_squish(iso3))
      if (iso3 %in% names(reg_iso3_map)) {
        return(list(country_std = unname(reg_iso3_map[[iso3]]), method = "iso2_to_iso3_registry"))
      }
    }
    cc <- suppressWarnings(countrycode(iso2, origin = "iso2c", destination = "country.name", warn = FALSE))
    cand <- canonize_to_registry(cc)
    if (!is.na(cand)) return(list(country_std = cand, method = "iso2_countrycode_to_registry"))
    return(list(country_std = NA_character_, method = "unmatched"))
  }
  
  iso3 <- suppressWarnings(countrycode(t0, origin = "country.name", destination = "iso3c", warn = FALSE))
  if (!is.na(iso3) && nzchar(iso3)) {
    iso3 <- toupper(str_squish(iso3))
    if (iso3 %in% names(reg_iso3_map)) {
      return(list(country_std = unname(reg_iso3_map[[iso3]]), method = "countrycode_iso3_to_registry"))
    }
  }
  
  list(country_std = NA_character_, method = "unmatched")
}

# ----------------------------
# 6) ... 13)  [RESTANTE DO SCRIPT: NÃO ALTERADO]
# ----------------------------
# >>> COLE AQUI o restante do seu v2.2 exatamente como está (seções 6 a 13) <<<
# (Mantive fora para não duplicar 1000+ linhas no chat, mas a mudança é SÓ na seção 14 abaixo.)

# ------------------------------------------------------------------
# 14) Hashes SHA256  (SUBSTITUIR a seção 14 original por esta)
# ------------------------------------------------------------------

# Hash registry protegido + compatível (LEGACY + CANON) + backup
safe_read_hash_registry <- function(registry_path) {
  if (!fs::file_exists(registry_path)) return(data.frame(stringsAsFactors = FALSE))
  
  df <- suppressMessages(readr::read_csv(
    registry_path,
    show_col_types = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  ))
  
  has_leg <- all(c("filepath_relativo","sha256") %in% names(df))
  has_can <- all(c("file_relpath","sha256") %in% names(df))
  if (!has_leg && !has_can) {
    stop_logged("hashes_sha256.csv existente não tem colunas mínimas (filepath_relativo+sha256) nem (file_relpath+sha256).")
  }
  df
}

backup_hash_registry <- function(registry_path, backups_dir) {
  if (!fs::file_exists(registry_path)) return(invisible(NULL))
  if (!dir.exists(backups_dir)) dir.create(backups_dir, recursive = TRUE, showWarnings = FALSE)
  tsb <- format(as.POSIXct(Sys.time(), tz="UTC"), "%Y%m%dT%H%M%SZ")
  backup_path <- file.path(backups_dir, paste0("hashes_sha256_backup_", tsb, ".csv"))
  ok <- file.copy(registry_path, backup_path, overwrite = FALSE)
  if (isTRUE(ok)) log_msg("Backed up hash registry to: ", backup_path)
  invisible(backup_path)
}

update_hashes_protected_dual_schema <- function(root, files, hashes_path, script_id, run_id) {
  files <- unique(files[file.exists(files)])
  assert_true(length(files) > 0, "Hash update: nenhum arquivo existente para hashear.")
  
  backups_dir <- file.path(dirname(hashes_path), "backups")
  if (fs::file_exists(hashes_path)) backup_hash_registry(hashes_path, backups_dir)
  
  old <- safe_read_hash_registry(hashes_path)
  
  info <- fs::file_info(files)
  rels <- fs::path_rel(files, start = root)
  
  now_local <- as.character(Sys.time())
  now_utc   <- format(as.POSIXct(Sys.time(), tz="UTC"), "%Y-%m-%dT%H:%M:%SZ")
  
  df_new <- data.frame(
    # LEGACY (preserva compat)
    filepath_relativo = rels,
    sha256 = vapply(files, sha256_file, FUN.VALUE = character(1)),
    bytes = info$size,
    mtime = as.character(info$modification_time),
    computed_at = now_local,
    script = script_id,
    run_id = run_id,
    
    # CANON (para coexistir com scripts novos)
    file_relpath  = rels,
    timestamp_utc = now_utc,
    mtime_utc     = vapply(files, function(f) {
      mt <- file.info(f)$mtime
      format(as.POSIXct(mt, tz="UTC"), "%Y-%m-%dT%H:%M:%SZ")
    }, character(1)),
    script_id = script_id,
    
    stringsAsFactors = FALSE
  )
  
  merged <- if (nrow(old) > 0) rbind_align_cols(old, df_new) else df_new
  
  key <- merged$file_relpath
  if (is.null(key) || all(is.na(key))) key <- merged$filepath_relativo
  key <- ifelse(is.na(key) | key == "", merged$filepath_relativo, key)
  merged$.file_key <- key
  
  ord_ts <- merged$timestamp_utc
  if (is.null(ord_ts) || all(is.na(ord_ts))) ord_ts <- merged$computed_at
  ord_ts[is.na(ord_ts)] <- ""
  merged$.ord_ts <- ord_ts
  
  before_n <- nrow(merged)
  merged <- merged[!(is.na(merged$.file_key) | merged$.file_key == "" | is.na(merged$sha256) | merged$sha256 == ""), , drop = FALSE]
  dropped <- before_n - nrow(merged)
  if (dropped > 0) log_msg("WARN: dropped ", dropped, " hash rows without file key or sha256.")
  
  merged <- merged[order(merged$.file_key, merged$.ord_ts), , drop = FALSE]
  merged <- merged[!duplicated(merged$.file_key, fromLast = TRUE), , drop = FALSE]
  merged$.file_key <- NULL
  merged$.ord_ts <- NULL
  
  readr::write_csv(merged, hashes_path, na = "")
  assert_true(fs::file_exists(hashes_path), "Falha ao atualizar hashes_sha256.csv.")
  invisible(df_new)
}

hash_targets <- unique(c(
  fs::dir_ls(file.path(project_root, "00_raw"), recurse = TRUE, type = "file"),
  fs::dir_ls(file.path(project_root, "01_config"), recurse = TRUE, type = "file"),
  paths$wos_rds, scopus_rds_to_use, canon_path, paths$map_file,
  paths$country_registry, paths$country_aliases,
  if (fs::file_exists(paths$country_dict)) paths$country_dict else character(0),
  paths$out_docs, paths$out_cov_source, paths$out_cov_papers, paths$out_methods,
  paths$out_unmatched, paths$out_not_in_registry, paths$out_missing_pap,
  paths$out_sc_cols, paths$out_wos_cols,
  paths$out_filter_summary, paths$out_filtered_top, paths$out_norm_methods,
  if (fs::file_exists(paths$out_before_after)) paths$out_before_after else character(0),
  paths$log_file, paths$checks_file
))
hash_targets <- unique(hash_targets[file.exists(hash_targets)])

update_hashes_protected_dual_schema(
  root = project_root,
  files = hash_targets,
  hashes_path = paths$hashes_file,
  script_id = "03_01_00_build_countries_set_v2.2",
  run_id = run_id
)

assert_true(fs::file_exists(paths$hashes_file), "Falha ao atualizar hashes_sha256.csv.")
log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: 03_01_00_build_countries_set_v2.2 concluído.")
