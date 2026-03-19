############################################################
# 03_00_00_fix_country_dictionary_wb_alignment_v1.3.R
#
# Objetivo:
#   - Garantir country_dictionary.csv NÃO-vazio e alinhado ao World Bank (WB)
#   - Seed automático (WB self-map) + geração sistemática de aliases
#   - Aliases curados por ISO3 (casos difíceis) sem ambiguidade
#   - Alinhar standardized_country ao nome WB sempre que possível (via iso3)
#   - Produzir auditoria (TableS5_*), backup e hashes
#
# Inputs:
#   - 01_config/country_dictionary.csv  (pode estar vazio)
#   - 00_raw/worldbank/country_income_clean.csv  (WB)
#
# Outputs:
#   - 01_config/country_dictionary.csv  (atualizado)
#   - 02_intermediate/TableS5_country_dictionary_wb_alignment_changes.csv
#   - 02_intermediate/TableS5_country_dictionary_wb_alignment_unresolved.csv
#   - 04_audit/logs/03_00_00_fix_country_dictionary_wb_alignment_v1.3.log
#   - 04_audit/reports/03_00_00_fix_country_dictionary_wb_alignment_v1.3_checks.txt
#   - 04_audit/hashes/hashes_sha256.csv (atualizado)
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Dependências
# ----------------------------
install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) install.packages(missing, dependencies = TRUE)
}
install_if_missing(c("fs","readr","dplyr","stringr","digest","countrycode","tibble"))

library(fs)
library(readr)
library(dplyr)
library(stringr)
library(digest)
library(countrycode)
library(tibble)

# ----------------------------
# 1) Paths
# ----------------------------
project_root <- "/Users/joaoalbertoribeiro/Desktop/Scient_Audit"

paths <- list(
  dict_path = file.path(project_root, "01_config", "country_dictionary.csv"),
  wb_path   = file.path(project_root, "00_raw", "worldbank", "country_income_clean.csv"),
  
  intermediate = file.path(project_root, "02_intermediate"),
  out_changes  = file.path(project_root, "02_intermediate", "TableS5_country_dictionary_wb_alignment_changes.csv"),
  out_unresolved = file.path(project_root, "02_intermediate", "TableS5_country_dictionary_wb_alignment_unresolved.csv"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  
  log_file    = file.path(project_root, "04_audit", "logs", "03_00_00_fix_country_dictionary_wb_alignment_v1.3.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "03_00_00_fix_country_dictionary_wb_alignment_v1.3_checks.txt"),
  hashes_file = file.path(project_root, "04_audit", "hashes", "hashes_sha256.csv")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(dirname(paths$dict_path))
ensure_dir(paths$intermediate)
ensure_dir(paths$audit_logs)
ensure_dir(paths$audit_reports)
ensure_dir(paths$audit_hashes)

# reset log/report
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
  hdr <- c("", paste0("==== ", title, " ===="), paste0("Timestamp: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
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
    df <- df[, cols_all, drop = FALSE]
    df
  }
  
  a2 <- add_missing(a, cols)
  b2 <- add_missing(b, cols)
  
  for (cn in cols) {
    if (is.factor(a2[[cn]])) a2[[cn]] <- as.character(a2[[cn]])
    if (is.factor(b2[[cn]])) b2[[cn]] <- as.character(b2[[cn]])
  }
  rbind(a2, b2)
}

update_hashes <- function(root, files, hashes_path, script_name) {
  files <- unique(files[file.exists(files)])
  if (length(files) == 0) return(invisible(NULL))
  
  info <- fs::file_info(files)
  df <- data.frame(
    filepath_relativo = fs::path_rel(files, start = root),
    sha256 = vapply(files, sha256_file, FUN.VALUE = character(1)),
    bytes  = info$size,
    mtime  = as.character(info$modification_time),
    computed_at = as.character(Sys.time()),
    script = script_name,
    stringsAsFactors = FALSE
  )
  
  if (fs::file_exists(hashes_path)) {
    old <- suppressWarnings(readr::read_csv(hashes_path, show_col_types = FALSE))
    assert_true(all(c("filepath_relativo","sha256") %in% names(old)),
                "hashes_sha256.csv existente não tem colunas mínimas (filepath_relativo, sha256).")
    merged <- rbind_align_cols(old, df)
    merged$computed_at <- as.character(merged$computed_at)
    merged <- merged[order(merged$filepath_relativo, merged$computed_at), ]
    merged <- merged[!duplicated(merged$filepath_relativo, fromLast = TRUE), ]
    readr::write_csv(merged, hashes_path)
  } else {
    readr::write_csv(df, hashes_path)
  }
  assert_true(fs::file_exists(hashes_path), "Falha ao atualizar hashes_sha256.csv.")
  invisible(NULL)
}

# ----------------------------
# 2) Ler WB (fonte de verdade para nomes padrão)
# ----------------------------
log_msg("Script: 03_00_00_fix_country_dictionary_wb_alignment_v1.3.R")

assert_true(fs::file_exists(paths$wb_path), paste0("WB não encontrado: ", paths$wb_path))
WB <- suppressWarnings(readr::read_csv(paths$wb_path, show_col_types = FALSE))
names(WB) <- tolower(names(WB))

# tolerância a variações do WB
# requer ao menos: iso3 + country
assert_true(all(c("iso3","country") %in% names(WB)),
            "WB deve conter colunas 'iso3' e 'country' (case-insensitive).")

wb_iso <- WB %>%
  transmute(
    iso3 = toupper(str_squish(as.character(iso3))),
    country = str_squish(as.character(country))
  ) %>%
  filter(!is.na(iso3), nzchar(iso3), !is.na(country), nzchar(country)) %>%
  distinct()

assert_true(nrow(wb_iso) > 0, "WB após limpeza ficou vazio (iso3/country).")
wb_set <- unique(wb_iso$country)
wb_map_country <- setNames(wb_iso$country, wb_iso$iso3)

log_msg("WB countries: ", length(wb_set))

# ----------------------------
# 3) Ler/garantir dicionário
# ----------------------------
if (!fs::file_exists(paths$dict_path)) {
  # cria esqueleto (não vazio por enquanto)
  D0 <- tibble(original_country = character(0),
               standardized_country = character(0),
               iso3 = character(0),
               note = character(0))
  readr::write_csv(D0, paths$dict_path)
  log_msg("Created empty dictionary skeleton: ", paths$dict_path)
}

D0 <- suppressWarnings(readr::read_csv(paths$dict_path, show_col_types = FALSE))

# garantir colunas esperadas (aceita iso3 opcional no arquivo)
if (!("original_country" %in% names(D0))) D0$original_country <- NA_character_
if (!("standardized_country" %in% names(D0))) D0$standardized_country <- NA_character_
if (!("iso3" %in% names(D0))) D0$iso3 <- NA_character_
if (!("note" %in% names(D0))) D0$note <- NA_character_

# limpeza conservadora: NÃO “mata” linhas que tenham iso3 preenchido
clean_str <- function(x) str_squish(as.character(x))

D <- D0 %>%
  transmute(
    original_country = tolower(clean_str(original_country)),
    standardized_country = clean_str(standardized_country),
    iso3 = toupper(clean_str(iso3)),
    note = clean_str(note)
  ) %>%
  mutate(
    original_country = ifelse(is.na(original_country) | !nzchar(original_country), NA_character_, original_country),
    standardized_country = ifelse(is.na(standardized_country) | !nzchar(standardized_country), NA_character_, standardized_country),
    iso3 = ifelse(is.na(iso3) | !nzchar(iso3), NA_character_, iso3),
    note = ifelse(is.na(note) | !nzchar(note), NA_character_, note)
  ) %>%
  # mantém se tiver original_country + (standardized_country OU iso3)
  filter(!is.na(original_country) & nzchar(original_country) &
           ( (!is.na(standardized_country) & nzchar(standardized_country)) |
               (!is.na(iso3) & nzchar(iso3)) )
  ) %>%
  distinct(original_country, .keep_all = TRUE)

log_msg("Dictionary rows (after cleaning): ", nrow(D))

# ----------------------------
# 4) Patch: seed WB + aliases sistemáticos + aliases curados por ISO3
# ----------------------------
to_ascii_lower <- function(x) {
  x <- as.character(x)
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- str_squish(x)
  x
}

norm_key <- function(x) {
  x <- to_ascii_lower(x)
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[[:punct:]]+", " ", x)
  x <- gsub("\\b(the|of|and|rep|republic|democratic|people|peoples|arab|islamic|state|states|federation)\\b", " ", x)
  x <- str_squish(x)
  x[nchar(x) == 0] <- NA_character_
  x
}

seed_base <- wb_iso %>%
  transmute(
    iso3 = iso3,
    original_country = to_ascii_lower(country),
    standardized_country = country,
    note = "seed: WB self-map (auto)"
  ) %>%
  distinct(original_country, .keep_all = TRUE)

seed_norm <- wb_iso %>%
  transmute(
    iso3 = iso3,
    original_country = norm_key(country),
    standardized_country = country,
    note = "seed: normalized WB name (auto)"
  ) %>%
  filter(!is.na(original_country)) %>%
  distinct(original_country, .keep_all = TRUE)

seed_iso3 <- wb_iso %>%
  transmute(
    iso3 = iso3,
    original_country = to_ascii_lower(iso3),
    standardized_country = country,
    note = "seed: iso3 token (auto)"
  ) %>%
  filter(!is.na(original_country), nzchar(original_country)) %>%
  distinct(original_country, .keep_all = TRUE)

iso2_vec <- suppressWarnings(countrycode(wb_iso$iso3, origin = "iso3c", destination = "iso2c", warn = FALSE))
seed_iso2 <- tibble(
  iso3 = wb_iso$iso3,
  wb_country = wb_iso$country,
  iso2 = iso2_vec
) %>%
  mutate(iso2 = toupper(str_squish(as.character(iso2)))) %>%
  filter(!is.na(iso2), nzchar(iso2)) %>%
  transmute(
    iso3 = iso3,
    original_country = to_ascii_lower(iso2),
    standardized_country = wb_country,
    note = "seed: iso2 token via countrycode (auto)"
  ) %>%
  distinct(original_country, .keep_all = TRUE)

manual_alias_iso3 <- tibble::tribble(
  ~iso3, ~original_country,
  "USA","united states of america",
  "USA","u s a",
  "USA","u.s.a.",
  "USA","us",
  "USA","u s",
  "GBR","uk",
  "GBR","u k",
  "GBR","u.k.",
  "GBR","united kingdom",
  "GBR","great britain",
  "GBR","britain",
  "GBR","england",
  "GBR","scotland",
  "GBR","wales",
  "GBR","northern ireland",
  "RUS","russia",
  "IRN","iran",
  "VNM","vietnam",
  "BOL","bolivia",
  "TZA","tanzania",
  "EGY","egypt",
  "VEN","venezuela",
  "CIV","ivory coast",
  "CIV","cote d ivoire",
  "CIV","cote d'ivoire",
  "CPV","cape verde",
  "CPV","cabo verde",
  "SWZ","swaziland",
  "SWZ","eswatini",
  "MKD","north macedonia",
  "MMR","burma",
  "LAO","laos",
  "LAO","lao pdr",
  "COD","drc",
  "COD","dr congo",
  "COD","democratic republic of congo",
  "COD","congo kinshasa",
  "COG","republic of congo",
  "COG","congo brazzaville",
  "KOR","south korea",
  "KOR","republic of korea",
  "PRK","north korea",
  "PRK","dprk",
  "SYR","syria",
  "TUR","turkiye",
  "TLS","timor leste",
  "PSE","palestine",
  "PSE","state of palestine",
  "BRN","brunei",
  "CZE","czechia",
  "MDA","moldova",
  "FSM","micronesia",
  "STP","sao tome and principe",
  "BHS","bahamas",
  "GMB","gambia"
) %>%
  mutate(
    iso3 = toupper(str_squish(as.character(iso3))),
    original_country = norm_key(original_country)
  ) %>%
  filter(!is.na(iso3), nzchar(iso3), !is.na(original_country), nzchar(original_country))

seed_manual <- manual_alias_iso3 %>%
  mutate(standardized_country = wb_map_country[iso3]) %>%
  filter(!is.na(standardized_country), nzchar(standardized_country)) %>%
  transmute(
    iso3 = iso3,
    original_country = original_country,
    standardized_country = standardized_country,
    note = "seed: curated alias by iso3 (auto)"
  ) %>%
  distinct(original_country, .keep_all = TRUE)

seed_all <- bind_rows(seed_base, seed_norm, seed_iso3, seed_iso2, seed_manual) %>%
  filter(!is.na(original_country), nzchar(original_country),
         !is.na(standardized_country), nzchar(standardized_country)) %>%
  distinct(original_country, .keep_all = TRUE)

# aplica seed (se dicionário vazio) ou completa faltantes (se já existe)
added_seed_n <- 0L
seeded <- FALSE

if (nrow(D) == 0) {
  seeded <- TRUE
  D <- seed_all
  added_seed_n <- nrow(seed_all)
  log_msg("Seed applied from WB + aliases. Rows: ", nrow(D))
} else {
  miss <- seed_all %>% filter(!(original_country %in% D$original_country))
  added_seed_n <- nrow(miss)
  D <- bind_rows(D, miss) %>% distinct(original_country, .keep_all = TRUE)
  log_msg("Dictionary extended with WB-driven aliases. Added: ", added_seed_n, " | total: ", nrow(D))
}

# ----------------------------
# 5) Alinhamento: garantir standardized_country ∈ WB (preferir iso3 quando possível)
# ----------------------------
# Preencher standardized_country via iso3 quando faltar
need_fill_std <- is.na(D$standardized_country) | !nzchar(D$standardized_country)
can_fill_by_iso3 <- !is.na(D$iso3) & nzchar(D$iso3) & (D$iso3 %in% names(wb_map_country))
D$standardized_country[need_fill_std & can_fill_by_iso3] <- wb_map_country[D$iso3[need_fill_std & can_fill_by_iso3]]
D$note[need_fill_std & can_fill_by_iso3] <- ifelse(
  is.na(D$note[need_fill_std & can_fill_by_iso3]) | !nzchar(D$note[need_fill_std & can_fill_by_iso3]),
  "filled standardized_country from iso3->WB (auto)",
  paste0(D$note[need_fill_std & can_fill_by_iso3], " ; filled standardized_country from iso3->WB (auto)")
)

# Detectar entradas cujo standardized_country não está no WB
not_in_wb_idx <- which(!is.na(D$standardized_country) & nzchar(D$standardized_country) &
                         !(D$standardized_country %in% wb_set))

# Propor correção: via iso3 (se houver), senão via countrycode(std)->iso3->WB
proposed <- rep(NA_character_, nrow(D))

# 1) via iso3 explícito
idx_iso3_fix <- not_in_wb_idx[!is.na(D$iso3[not_in_wb_idx]) & nzchar(D$iso3[not_in_wb_idx]) & (D$iso3[not_in_wb_idx] %in% names(wb_map_country))]
if (length(idx_iso3_fix) > 0) {
  proposed[idx_iso3_fix] <- wb_map_country[D$iso3[idx_iso3_fix]]
}

# 2) via countrycode (apenas para os que ainda não têm proposta)
idx_cc <- setdiff(not_in_wb_idx, idx_iso3_fix)
if (length(idx_cc) > 0) {
  iso3_guess <- suppressWarnings(countrycode(D$standardized_country[idx_cc], origin = "country.name", destination = "iso3c", warn = FALSE))
  iso3_guess <- toupper(str_squish(as.character(iso3_guess)))
  ok <- !is.na(iso3_guess) & nzchar(iso3_guess) & (iso3_guess %in% names(wb_map_country))
  if (any(ok)) {
    proposed[idx_cc[ok]] <- wb_map_country[iso3_guess[ok]]
    # se iso3 estava vazio, preencher também (ajuda auditoria futura)
    fill_iso3 <- idx_cc[ok][is.na(D$iso3[idx_cc[ok]]) | !nzchar(D$iso3[idx_cc[ok]])]
    if (length(fill_iso3) > 0) D$iso3[fill_iso3] <- iso3_guess[ok][is.na(D$iso3[idx_cc[ok]]) | !nzchar(D$iso3[idx_cc[ok]])]
  }
}

# mudanças aplicáveis
changes <- tibble()
if (length(not_in_wb_idx) > 0) {
  changes <- tibble(
    original_country = D$original_country[not_in_wb_idx],
    standardized_country_old = D$standardized_country[not_in_wb_idx],
    iso3 = D$iso3[not_in_wb_idx],
    proposed_standardized_country = proposed[not_in_wb_idx]
  ) %>%
    mutate(
      apply_fix = !is.na(proposed_standardized_country) & nzchar(proposed_standardized_country) &
        (proposed_standardized_country != standardized_country_old)
    )
  
  # aplicar
  to_apply <- not_in_wb_idx[which(changes$apply_fix)]
  if (length(to_apply) > 0) {
    D$note[to_apply] <- ifelse(
      is.na(D$note[to_apply]) | !nzchar(D$note[to_apply]),
      "wb_alignment_fix: standardized_country aligned to WB (auto)",
      paste0(D$note[to_apply], " ; wb_alignment_fix: standardized_country aligned to WB (auto)")
    )
    D$standardized_country[to_apply] <- proposed[to_apply]
  }
}

# unresolved = ainda fora do WB ou sem standardized_country
unresolved <- D %>%
  transmute(
    original_country = original_country,
    standardized_country = standardized_country,
    iso3 = iso3,
    in_wb = !is.na(standardized_country) & nzchar(standardized_country) & (standardized_country %in% wb_set),
    note = note
  ) %>%
  filter(!in_wb) %>%
  arrange(original_country)

# ----------------------------
# 6) Backup + escrever outputs
# ----------------------------
ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
backup_path <- file.path(project_root, "01_config", paste0("country_dictionary__backup_", ts, ".csv"))

# backup só se arquivo original tinha conteúdo
if (fs::file_exists(paths$dict_path)) {
  ok_backup <- tryCatch({
    fs::file_copy(paths$dict_path, backup_path, overwrite = FALSE)
    TRUE
  }, error = function(e) FALSE)
  if (isTRUE(ok_backup)) log_msg("BACKUP created: ", backup_path)
}

# escrever dict final (ordem determinística)
D_out <- D %>%
  transmute(
    original_country = original_country,
    standardized_country = standardized_country,
    iso3 = iso3,
    note = note
  ) %>%
  filter(!is.na(original_country), nzchar(original_country),
         !is.na(standardized_country), nzchar(standardized_country)) %>%
  distinct(original_country, .keep_all = TRUE) %>%
  arrange(original_country)

readr::write_csv(D_out, paths$dict_path)

# outputs de auditoria
readr::write_csv(changes, paths$out_changes)
readr::write_csv(unresolved, paths$out_unresolved)

# ----------------------------
# 7) Reports + checks
# ----------------------------
write_report_section("INPUTS", c(
  paste0("WB: ", fs::path_rel(paths$wb_path, start = project_root)),
  paste0("Dictionary: ", fs::path_rel(paths$dict_path, start = project_root))
))

write_report_section("SEEDING", c(
  paste0("Seeded (dict empty at start): ", seeded),
  paste0("Added seed rows this run: ", added_seed_n),
  paste0("WB countries (unique): ", length(wb_set))
))

write_report_section("DICTIONARY SUMMARY", c(
  paste0("Dictionary rows (final): ", nrow(D_out)),
  paste0("Distinct original_country: ", n_distinct(D_out$original_country)),
  paste0("Rows unresolved (not in WB after fixes): ", nrow(unresolved)),
  paste0("Changes table rows: ", nrow(changes))
))

# checks críticos
assert_true(fs::file_exists(paths$dict_path), "Falha: country_dictionary.csv não foi escrito.")
assert_true(nrow(D_out) > 0, "Falha crítica: country_dictionary.csv permaneceu vazio após seed/patch.")
assert_true(all(!is.na(D_out$original_country) & nzchar(D_out$original_country)), "Falha: original_country vazio no output.")
assert_true(all(!is.na(D_out$standardized_country) & nzchar(D_out$standardized_country)), "Falha: standardized_country vazio no output.")

# cobertura WB: standardized_country deve estar em WB (pode haver poucos casos fora; aqui apenas reporta)
share_in_wb <- mean(D_out$standardized_country %in% wb_set)
write_report_section("WB COVERAGE", c(
  paste0("Share standardized_country in WB: ", round(share_in_wb, 6)),
  paste0("Unresolved written to: ", fs::path_rel(paths$out_unresolved, start = project_root))
))

log_msg("WROTE: ", paths$dict_path)
log_msg("WROTE: ", paths$out_changes)
log_msg("WROTE: ", paths$out_unresolved)
log_msg("Dictionary rows (final): ", nrow(D_out), " | share_in_wb=", round(share_in_wb, 6))

# ----------------------------
# 8) Hashes
# ----------------------------
hash_targets <- unique(c(
  fs::dir_ls(file.path(project_root, "00_raw"), recurse = TRUE, type = "file"),
  fs::dir_ls(file.path(project_root, "01_config"), recurse = TRUE, type = "file"),
  paths$out_changes, paths$out_unresolved,
  paths$log_file, paths$checks_file
))

update_hashes(
  root = project_root,
  files = hash_targets,
  hashes_path = paths$hashes_file,
  script_name = "03_00_00_fix_country_dictionary_wb_alignment_v1.3"
)

log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: 03_00_00_fix_country_dictionary_wb_alignment_v1.3 concluído (sem abortar sessão).")
