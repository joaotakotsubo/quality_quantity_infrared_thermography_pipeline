############################################################
# 03_00_00_build_country_registry_and_aliases_v1.3.1.R
#
# (Artefatos mantidos como v1.3)
# Patch v1.3.1:
#  - Hash registry: update protegido e compatível com schema legado + canônico
#  - Backup do hashes_sha256.csv antes de sobrescrever
#  - install_if_missing respeita SCIENT_AUDIT_NO_INSTALL=1
############################################################

options(stringsAsFactors = FALSE)

SCRIPT_ID      <- "03_00_00_build_country_registry_and_aliases_v1.3"
SCRIPT_VERSION <- "1.3.1"  # patch; outputs/logs mantêm v1.3

# ----------------------------
# 0) Dependências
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

install_if_missing(c("fs","readr","dplyr","stringr","digest","countrycode","tibble"))
suppressPackageStartupMessages({
  library(fs); library(readr); library(dplyr); library(stringr)
  library(digest); library(countrycode); library(tibble)
})

# ----------------------------
# 1) Paths do projeto (env-first)
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = getwd())
project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)

paths <- list(
  wb_path = file.path(project_root, "00_raw", "worldbank", "country_income_clean.csv"),
  
  config_dir   = file.path(project_root, "01_config"),
  out_registry = file.path(project_root, "01_config", "country_registry.csv"),
  out_aliases  = file.path(project_root, "01_config", "country_aliases.csv"),
  
  intermediate  = file.path(project_root, "02_intermediate"),
  out_summary   = file.path(project_root, "02_intermediate", "TableS5_country_aliases_generation_summary.csv"),
  out_conflicts = file.path(project_root, "02_intermediate", "TableS5_country_aliases_conflicts.csv"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  
  # nomes mantidos estáveis (v1.3) p/ não quebrar pipeline
  log_file    = file.path(project_root, "04_audit", "logs",    "03_00_00_build_country_registry_and_aliases_v1.3.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "03_00_00_build_country_registry_and_aliases_v1.3_checks.txt"),
  hashes_file = file.path(project_root, "04_audit", "hashes",  "hashes_sha256.csv")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(paths$config_dir)
ensure_dir(paths$intermediate)
ensure_dir(paths$audit_logs); ensure_dir(paths$audit_reports); ensure_dir(paths$audit_hashes)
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

rbind_align_cols <- function(a, b) {
  stopifnot(is.data.frame(a), is.data.frame(b))
  cols <- union(names(a), names(b))
  
  add_missing <- function(df, cols_all) {
    miss <- setdiff(cols_all, names(df))
    if (length(miss) > 0) for (m in miss) df[[m]] <- NA_character_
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
# Hash registry: protegido + compatível (LEGACY + CANON)
# ----------------------------
safe_read_hash_registry <- function(registry_path) {
  if (!fs::file_exists(registry_path)) {
    return(data.frame(stringsAsFactors = FALSE))
  }
  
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

backup_hash_registry <- function(registry_path) {
  if (!fs::file_exists(registry_path)) return(invisible(NULL))
  backups_dir <- file.path(dirname(registry_path), "backups")
  if (!dir.exists(backups_dir)) dir.create(backups_dir, recursive = TRUE, showWarnings = FALSE)
  tsb <- format(Sys.time(), "%Y%m%dT%H%M%SZ")
  backup_path <- file.path(backups_dir, paste0("hashes_sha256_backup_", tsb, ".csv"))
  ok <- file.copy(registry_path, backup_path, overwrite = FALSE)
  if (isTRUE(ok)) log_msg("Backed up hash registry to: ", backup_path)
  invisible(backup_path)
}

update_hashes_protected_dual_schema <- function(root, files, hashes_path, script_id) {
  files <- unique(normalizePath(files, winslash = "/", mustWork = FALSE))
  files <- unique(files[file.exists(files)])
  assert_true(length(files) > 0, "Hash update: nenhum arquivo existente para hashear.")
  
  if (fs::file_exists(hashes_path)) backup_hash_registry(hashes_path)
  old <- safe_read_hash_registry(hashes_path)
  
  root_norm <- normalizePath(root, winslash = "/", mustWork = FALSE)
  escape_root <- gsub("([\\^\\$\\.|\\+\\(\\)\\[\\]\\{\\}\\\\])","\\\\\\1", root_norm)
  relpath <- function(f) {
    f2 <- normalizePath(f, winslash = "/", mustWork = FALSE)
    sub(paste0("^", escape_root, "/?"), "", f2)
  }
  
  info <- fs::file_info(files)
  now_local <- as.character(Sys.time())
  now_utc   <- format(as.POSIXct(Sys.time(), tz="UTC"), "%Y-%m-%dT%H:%M:%SZ")
  
  df_new <- data.frame(
    # LEGACY
    filepath_relativo = vapply(files, relpath, character(1)),
    computed_at       = rep(now_local, length(files)),
    mtime             = as.character(info$modification_time),
    script            = rep(script_id, length(files)),
    
    # CANON
    file_relpath  = vapply(files, relpath, character(1)),
    timestamp_utc = rep(now_utc, length(files)),
    mtime_utc     = vapply(files, function(f) {
      mt <- file.info(f)$mtime
      format(as.POSIXct(mt, tz="UTC"), "%Y-%m-%dT%H:%M:%SZ")
    }, character(1)),
    script_id     = rep(script_id, length(files)),
    
    # SHARED
    sha256 = vapply(files, sha256_file, character(1)),
    bytes  = as.character(info$size),
    
    stringsAsFactors = FALSE
  )
  
  merged <- if (nrow(old) > 0) rbind_align_cols(old, df_new) else df_new
  
  # chave única do arquivo (aceita os 2 esquemas)
  key <- if ("file_relpath" %in% names(merged)) merged$file_relpath else rep(NA_character_, nrow(merged))
  if (all(is.na(key))) {
    key <- if ("filepath_relativo" %in% names(merged)) merged$filepath_relativo else rep(NA_character_, nrow(merged))
  }
  if ("filepath_relativo" %in% names(merged)) {
    key <- ifelse(is.na(key) | key == "", merged$filepath_relativo, key)
  }
  merged$.file_key <- key
  
  # timestamp p/ ordenação (preferir canônico, senão legado)
  ord_ts <- if ("timestamp_utc" %in% names(merged)) merged$timestamp_utc else rep(NA_character_, nrow(merged))
  if (all(is.na(ord_ts))) ord_ts <- if ("computed_at" %in% names(merged)) merged$computed_at else rep("", nrow(merged))
  ord_ts[is.na(ord_ts)] <- ""
  merged$.ord_ts <- ord_ts
  
  # remove linhas inválidas (sem caminho ou sem sha)
  before_n <- nrow(merged)
  merged <- merged[!(
    is.na(merged$.file_key) | merged$.file_key == "" |
      is.na(merged$sha256) | merged$sha256 == ""
  ), , drop = FALSE]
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

# ----------------------------
# 2) Ler World Bank e construir registry
# ----------------------------
log_msg("Script: ", SCRIPT_ID, " | patch=", SCRIPT_VERSION)
log_msg("project_root: ", project_root)

assert_true(fs::file_exists(paths$wb_path), paste0("WB não encontrado: ", paths$wb_path))

WB0 <- readr::read_csv(paths$wb_path, show_col_types = FALSE)
names(WB0) <- tolower(names(WB0))
assert_true(all(c("iso3","country") %in% names(WB0)), "WB deve conter colunas: iso3, country.")
assert_true(nrow(WB0) >= 180, paste0("WB parece incompleto: n=", nrow(WB0), " (esperado ~218)."))

WB <- WB0 %>%
  transmute(
    country = str_squish(as.character(country)),
    iso3    = toupper(str_squish(as.character(iso3))),
    income_code  = if ("income_code"  %in% names(WB0)) str_squish(as.character(WB0$income_code))  else NA_character_,
    income_label = if ("income_label" %in% names(WB0)) str_squish(as.character(WB0$income_label)) else NA_character_
  ) %>%
  filter(!is.na(country), nzchar(country), !is.na(iso3), nzchar(iso3)) %>%
  distinct(iso3, .keep_all = TRUE)

WB$iso2 <- suppressWarnings(countrycode(WB$iso3, origin = "iso3c", destination = "iso2c", warn = FALSE))
WB$iso2 <- toupper(str_squish(as.character(WB$iso2)))

readr::write_csv(WB, paths$out_registry)

write_report_section("RUN FINGERPRINT", c(
  paste0("WB rows (raw): ", nrow(WB0)),
  paste0("WB rows (dedup iso3): ", nrow(WB)),
  paste0("WROTE: ", fs::path_rel(paths$out_registry, start = project_root))
))

# ----------------------------
# 3) Gerar aliases (hardcoded + auto por país)
# ----------------------------
norm_alias <- function(x) {
  x <- ifelse(is.na(x), NA_character_, as.character(x))
  x <- str_squish(x)
  x[x == ""] <- NA_character_
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")  # evita NA por transliteração
  x <- tolower(x)
  x <- gsub("[[:punct:]]+", " ", x)
  x <- gsub("\\s+", " ", x)
  x <- str_squish(x)
  x[x == ""] <- NA_character_
  x
}

mk_alias_rows <- function(alias_vec, country, iso3, priority, method, note = NA_character_) {
  tibble(
    alias = norm_alias(alias_vec),
    country = country,
    iso3 = iso3,
    priority = as.integer(priority),
    method = method,
    note = note
  ) %>% filter(!is.na(alias), nzchar(alias))
}

hardcoded <- tibble::tribble(
  ~alias_raw, ~country_target,
  "USA", "United States",
  "U.S.", "United States",
  "U.S.A.", "United States",
  "United States of America", "United States",
  "UK", "United Kingdom",
  "U.K.", "United Kingdom",
  "Great Britain", "United Kingdom",
  "Britain", "United Kingdom",
  "Russia", "Russian Federation",
  "Iran", "Iran, Islamic Rep.",
  "Venezuela", "Venezuela, RB",
  "Bolivia", "Bolivia",
  "Tanzania", "Tanzania",
  "Syria", "Syrian Arab Republic",
  "Laos", "Lao PDR",
  "Moldova", "Moldova",
  "Vietnam", "Viet Nam",
  "North Macedonia", "North Macedonia",
  "Congo", "Congo, Rep.",
  "Republic of the Congo", "Congo, Rep.",
  "DRC", "Congo, Dem. Rep.",
  "D.R. Congo", "Congo, Dem. Rep.",
  "Democratic Republic of Congo", "Congo, Dem. Rep.",
  "Ivory Coast", "Cote d'Ivoire",
  "Côte d'Ivoire", "Cote d'Ivoire",
  "Cote d Ivoire", "Cote d'Ivoire",
  "Cape Verde", "Cabo Verde",
  "Eswatini", "Eswatini",
  "Swaziland", "Eswatini",
  "Czech Republic", "Czechia",
  "Korea", "Korea, Rep.",
  "South Korea", "Korea, Rep.",
  "North Korea", "Korea, Dem. People's Rep.",
  "Taiwan", "Taiwan, China",
  "Hong Kong", "Hong Kong SAR, China",
  "Macau", "Macao SAR, China",
  "Palestine", "West Bank and Gaza",
  "Gaza", "West Bank and Gaza",
  "West Bank", "West Bank and Gaza",
  "UAE", "United Arab Emirates",
  "United Arab Emirates", "United Arab Emirates",
  "Brunei", "Brunei Darussalam",
  "Myanmar", "Myanmar",
  "Burma", "Myanmar",
  "Micronesia", "Micronesia, Fed. Sts.",
  "Slovak Republic", "Slovak Republic",
  "Egypt", "Egypt, Arab Rep.",
  "Yemen", "Yemen, Rep."
) %>%
  mutate(
    alias = norm_alias(alias_raw),
    country_target = str_squish(as.character(country_target))
  ) %>%
  filter(!is.na(alias), nzchar(alias))

# WB country -> iso3 (case-insensitive)
wb_country_to_iso3 <- setNames(WB$iso3, tolower(WB$country))

hardcoded_rows <- hardcoded %>%
  mutate(
    iso3 = unname(wb_country_to_iso3[tolower(country_target)]),
    priority = 1L,
    method = "hardcoded",
    note = "hardcoded common alias"
  ) %>%
  filter(!is.na(iso3), nzchar(iso3)) %>%
  transmute(alias, country = country_target, iso3, priority, method, note)

# log hardcoded que não mapeou (informativo, não-fatal)
hc_unmapped <- hardcoded %>% filter(is.na(unname(wb_country_to_iso3[tolower(country_target)])))
if (nrow(hc_unmapped) > 0) {
  write_report_section("WARN - hardcoded targets not found in WB", c(
    paste0("N unmapped hardcoded rows: ", nrow(hc_unmapped)),
    paste(capture.output(print(hc_unmapped %>% select(alias_raw, country_target), row.names = FALSE)), collapse = "\n")
  ))
  log_msg("WARN: existem hardcoded targets não encontrados no WB (ver checks).")
}

auto_rows <- vector("list", nrow(WB))
for (i in seq_len(nrow(WB))) {
  cn   <- WB$country[i]
  iso3 <- WB$iso3[i]
  iso2 <- WB$iso2[i]
  
  base <- c(cn)
  base2 <- gsub("\\s*\\(.*?\\)\\s*", " ", cn)
  base <- unique(c(base, base2))
  
  base <- unique(c(base, gsub("\\bSaint\\b", "St", cn)))
  base <- unique(c(base,
                   gsub("\\band\\b", "&", cn, ignore.case = TRUE),
                   gsub("&", "and", cn, fixed = TRUE)))
  
  base_norm <- unique(norm_alias(base))
  base_norm <- base_norm[!is.na(base_norm) & nzchar(base_norm)]
  
  codes <- character(0)
  if (!is.na(iso3) && nzchar(iso3)) codes <- c(codes, iso3)
  if (!is.na(iso2) && nzchar(iso2)) codes <- c(codes, iso2)
  
  auto_rows[[i]] <- dplyr::bind_rows(
    mk_alias_rows(base_norm, cn, iso3, priority = 5L, method = "auto_name_norm", note = "WB country name variants"),
    mk_alias_rows(codes,     cn, iso3, priority = 2L, method = "auto_iso_code", note = "ISO codes as aliases")
  )
}

aliases_all <- dplyr::bind_rows(hardcoded_rows, dplyr::bind_rows(auto_rows)) %>%
  filter(!is.na(alias), nzchar(alias), !is.na(country), nzchar(country)) %>%
  mutate(
    alias   = str_squish(alias),
    country = str_squish(country),
    iso3    = toupper(str_squish(as.character(iso3)))
  )

# ----------------------------
# 4) Resolver conflitos alias -> múltiplos países
# ----------------------------
alias_key <- aliases_all %>%
  group_by(alias) %>%
  summarise(
    n_countries    = n_distinct(country),
    best_priority  = min(priority, na.rm = TRUE),
    .groups = "drop"
  )

conflicts <- aliases_all %>%
  inner_join(alias_key %>% filter(n_countries > 1), by = "alias") %>%
  arrange(alias, priority, country)

winners <- aliases_all %>%
  inner_join(alias_key, by = "alias") %>%
  filter(priority == best_priority) %>%
  group_by(alias) %>%
  mutate(n_after = n_distinct(country)) %>%
  ungroup()

still_conflict <- winners %>% filter(n_after > 1) %>% arrange(alias, country)
kept <- winners %>% filter(n_after == 1) %>% select(alias, country, iso3, priority, method, note)

readr::write_csv(conflicts, paths$out_conflicts)
readr::write_csv(kept %>% arrange(priority, alias), paths$out_aliases)

# ----------------------------
# 5) Auditoria / checks
# ----------------------------
n_registry <- nrow(WB)
n_aliases_kept <- nrow(kept)
n_alias_conflict <- n_distinct(conflicts$alias)
n_alias_still_conflict <- n_distinct(still_conflict$alias)

summary_tbl <- tibble(
  metric = c("n_registry_countries", "n_aliases_kept", "n_conflicting_aliases_initial", "n_conflicting_aliases_unresolved"),
  value  = c(n_registry, n_aliases_kept, n_alias_conflict, n_alias_still_conflict)
)
readr::write_csv(summary_tbl, paths$out_summary)

write_report_section("SUMMARY", c(
  paste0("Registry countries (WB): ", n_registry),
  paste0("Aliases kept (final map): ", n_aliases_kept),
  paste0("Conflicting aliases (initial): ", n_alias_conflict),
  paste0("Conflicting aliases (unresolved after priority): ", n_alias_still_conflict),
  "",
  paste0("WROTE: ", fs::path_rel(paths$out_registry, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_aliases,  start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_summary,  start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_conflicts, start = project_root))
))

assert_true(fs::file_exists(paths$out_registry), "Falha: country_registry.csv não foi criado.")
assert_true(fs::file_exists(paths$out_aliases),  "Falha: country_aliases.csv não foi criado.")
assert_true(n_registry >= 180, "Falha: registry parece incompleto (esperado ~218 WB).")
assert_true(all(c("alias","country") %in% names(readr::read_csv(paths$out_aliases, show_col_types = FALSE))),
            "Falha: country_aliases.csv não tem colunas mínimas alias,country.")

# ----------------------------
# 6) Hashes SHA256 (atualizar) - PROTEGIDO + DUAL SCHEMA
# ----------------------------
hash_targets <- unique(c(
  fs::dir_ls(file.path(project_root, "00_raw"), recurse = TRUE, type = "file"),
  fs::dir_ls(file.path(project_root, "01_config"), recurse = TRUE, type = "file"),
  paths$out_summary, paths$out_conflicts,
  paths$log_file, paths$checks_file
))
hash_targets <- unique(hash_targets[file.exists(hash_targets)])

update_hashes_protected_dual_schema(
  root       = project_root,
  files      = hash_targets,
  hashes_path= paths$hashes_file,
  script_id  = SCRIPT_ID
)

log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: ", SCRIPT_ID, " patch ", SCRIPT_VERSION, " concluído.")
