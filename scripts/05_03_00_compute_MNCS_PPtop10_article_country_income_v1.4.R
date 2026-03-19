############################################################
# 05_03_00_compute_MNCS_PPtop10_article_country_income_v1.5.2.R
#
# Objetivo:
#   A partir de article_citations_primary_field + field_year_reference_sets
#   e de paper-country long, calcular métricas normalizadas (MNCS e PPtop10)
#   por país e por grupos de renda (World Bank).
#
# Fix vs v1.5.1:
#   - Hash ledger compatível: escreve/atualiza colunas "file" e "filepath_relativo"
#     (mantém auditabilidade mesmo com scripts antigos que usam um ou outro).
#   - Report de INPUTS/OUTPUTS mais explícito.
#   - Verificação forte: hashes contém outputs críticos.
#
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Dependências
# ----------------------------
install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) install.packages(missing, dependencies = TRUE)
}
install_if_missing(c("fs","yaml","readr","digest","dplyr","stringr","tibble","tidyr","FSA","rstatix"))

library(fs); library(yaml); library(readr); library(digest)
library(dplyr); library(stringr); library(tibble); library(tidyr)
library(FSA); library(rstatix)

# ----------------------------
# 1) Projeto + paths
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = "/Users/joaoalbertoribeiro/Desktop/Scient_Audit")

paths <- list(
  params_yml = file.path(project_root, "01_config", "params.yml"),
  in_article  = file.path(project_root, "02_intermediate", "article_citations_primary_field.csv"),
  in_refsets  = file.path(project_root, "02_intermediate", "field_year_reference_sets.csv"),
  
  in_paper_country_long   = file.path(project_root, "02_intermediate", "paper_country_long.csv"),
  in_docs_with_countries  = file.path(project_root, "02_intermediate", "docs_with_countries.csv"),
  
  in_wb_income_raw      = file.path(project_root, "00_raw", "worldbank", "country_income_clean.csv"),
  in_wb_income_fallback = file.path(project_root, "02_intermediate", "country_income_clean.csv"),
  
  out_article      = file.path(project_root, "02_intermediate", "article_impact_normalized.csv"),
  out_country_full = file.path(project_root, "02_intermediate", "TableS25_country_impact_full.csv"),
  out_country_frac = file.path(project_root, "02_intermediate", "TableS26_country_impact_fractional.csv"),
  out_income_full  = file.path(project_root, "02_intermediate", "TableS27_income_group_impact_full.csv"),
  out_robust       = file.path(project_root, "02_intermediate", "TableS28_rank_robustness_full_vs_fractional.csv"),
  out_tests        = file.path(project_root, "02_intermediate", "TableS29_tests_income_groups_country_level.csv"),
  out_income_unm   = file.path(project_root, "02_intermediate", "TableS30_country_income_unmatched_sample.csv"),
  out_cells_E0     = file.path(project_root, "02_intermediate", "TableS31_cells_E_fy_zero.csv"),
  out_income_sum   = file.path(project_root, "02_intermediate", "TableS32_income_mapping_summary.csv"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  hashes_file   = file.path(project_root, "04_audit", "hashes", "hashes_sha256.csv"),
  
  log_file    = file.path(project_root, "04_audit", "logs", "05_03_00_compute_MNCS_PPtop10_article_country_income_v1.5.2.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "05_03_00_compute_MNCS_PPtop10_article_country_income_v1.5.2_checks.txt")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(file.path(project_root, "02_intermediate"))
ensure_dir(paths$audit_logs); ensure_dir(paths$audit_reports); ensure_dir(paths$audit_hashes)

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

# Hash ledger compatível:
# - lê hashes existentes como character
# - garante colunas "file" e "filepath_relativo" (mantém compat com scripts antigos)
# - mantém colunas extras
update_hashes_compat <- function(root, files, hashes_path, script_id, run_id) {
  files <- unique(files[file.exists(files)])
  if (length(files) == 0) stop_logged("update_hashes_compat: nenhum arquivo existente para hashear.")
  
  info <- fs::file_info(files)
  rel <- gsub("\\\\", "/", fs::path_rel(files, start = root))
  
  df_new <- tibble::tibble(
    file = rel,
    filepath_relativo = rel,
    sha256 = vapply(files, sha256_file, FUN.VALUE = character(1)),
    bytes  = as.character(info$size),
    mtime  = as.character(info$modification_time),
    computed_at = as.character(Sys.time()),
    script = script_id,
    run_id = run_id
  ) %>% arrange(file)
  
  if (fs::file_exists(hashes_path)) {
    old <- suppressWarnings(readr::read_csv(
      hashes_path,
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE
    ))
    
    # harmonizar colunas de path
    if (!("file" %in% names(old)) && ("filepath_relativo" %in% names(old))) {
      old$file <- old$filepath_relativo
    }
    if (!("filepath_relativo" %in% names(old)) && ("file" %in% names(old))) {
      old$filepath_relativo <- old$file
    }
    assert_true(("file" %in% names(old)) && ("sha256" %in% names(old)),
                "hashes_sha256.csv existente não contém colunas mínimas: file (ou filepath_relativo) e sha256.")
    
    # garantir que df_new tenha as colunas do old
    for (cn in setdiff(names(old), names(df_new))) df_new[[cn]] <- NA_character_
    # garantir que old tenha as colunas do df_new
    for (cn in setdiff(names(df_new), names(old))) old[[cn]] <- NA_character_
    
    old <- old[, names(df_new), drop = FALSE]
    df_new <- df_new[, names(df_new), drop = FALSE]
    
    merged <- old %>%
      mutate(across(everything(), as.character)) %>%
      filter(!(file %in% df_new$file)) %>%
      bind_rows(df_new) %>%
      arrange(file, computed_at)
    
    # manter último por file
    merged <- merged[!duplicated(merged$file, fromLast = TRUE), , drop = FALSE]
    readr::write_csv(merged, hashes_path)
  } else {
    readr::write_csv(df_new, hashes_path)
  }
  
  assert_true(fs::file_exists(hashes_path), "Falha ao atualizar hashes_sha256.csv.")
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
# 2) Inputs + parâmetros
# ----------------------------
script_id <- "05_03_00_compute_MNCS_PPtop10_article_country_income_v1.5.2"
log_msg("Script: ", script_id)
log_msg("Project root: ", project_root)

assert_true(fs::file_exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
params <- yaml::read_yaml(paths$params_yml)

year_min <- as.integer(get_param(params, "analysis_year_min", default = 1980))
year_max <- as.integer(get_param(params, "analysis_year_max", default = 2025))
assert_true(is.finite(year_min) && is.finite(year_max) && year_min <= year_max, "analysis_year_min/max inválidos.")

assert_true(fs::file_exists(paths$in_article), paste0("article_citations_primary_field.csv não encontrado: ", paths$in_article))
assert_true(fs::file_exists(paths$in_refsets),  paste0("field_year_reference_sets.csv não encontrado: ", paths$in_refsets))

write_report_section("INPUTS", c(
  paste0("params_yml: ", fs::path_rel(paths$params_yml, start = project_root)),
  paste0("article_citations_primary_field: ", fs::path_rel(paths$in_article, start = project_root)),
  paste0("field_year_reference_sets: ", fs::path_rel(paths$in_refsets, start = project_root)),
  paste0("analysis_year_min: ", year_min),
  paste0("analysis_year_max: ", year_max)
))

# ----------------------------
# 3) Países long com pesos
# ----------------------------
split_semicolon <- function(x) {
  if (is.na(x) || !nzchar(str_squish(x))) return(character(0))
  z <- unlist(strsplit(as.character(x), ";", fixed = TRUE))
  z <- str_squish(z); z <- z[nzchar(z)]
  unique(z)
}

resolve_country_input <- function() {
  candidates <- c(paths$in_paper_country_long, paths$in_docs_with_countries)
  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0) stop_logged("Nenhum input de países encontrado. Esperado paper_country_long.csv ou docs_with_countries.csv.")
  existing[1]
}

country_input_path <- resolve_country_input()
log_msg("Country input: ", fs::path_rel(country_input_path, start = project_root))

C_long <- NULL

if (basename(country_input_path) == basename(paths$in_paper_country_long)) {
  C0 <- readr::read_csv(country_input_path, show_col_types = FALSE)
  assert_true(all(c("paper_id","country") %in% names(C0)),
              "paper_country_long.csv deve conter colunas mínimas: paper_id, country.")
  
  # Aceitar nomes possíveis de pesos (compat)
  has_wfull <- any(c("weight_full","w_full") %in% names(C0))
  has_wfrac <- any(c("weight_fractional","w_fractional") %in% names(C0))
  
  get_col <- function(df, cand) {
    for (nm in cand) if (nm %in% names(df)) return(nm)
    NA_character_
  }
  col_wfull <- get_col(C0, c("weight_full","w_full"))
  col_wfrac <- get_col(C0, c("weight_fractional","w_fractional"))
  
  C1 <- C0 %>%
    transmute(
      paper_id = as.character(paper_id),
      country = str_squish(as.character(country)),
      weight_full = if (!is.na(col_wfull)) as.numeric(.data[[col_wfull]]) else NA_real_,
      weight_fractional = if (!is.na(col_wfrac)) as.numeric(.data[[col_wfrac]]) else NA_real_
    ) %>%
    filter(!is.na(paper_id) & nzchar(paper_id) & !is.na(country) & nzchar(country)) %>%
    distinct(paper_id, country, .keep_all = TRUE)
  
  if (!has_wfull || !has_wfrac) {
    log_msg("NOTE: paper_country_long.csv sem pesos completos; recalculando weights via n_distinct(country) por paper_id.")
    n_cty <- C1 %>% group_by(paper_id) %>% summarise(n_countries_doc = n_distinct(country), .groups="drop")
    C_long <- C1 %>%
      left_join(n_cty, by="paper_id") %>%
      mutate(weight_full = 1.0, weight_fractional = 1.0 / as.numeric(n_countries_doc)) %>%
      select(paper_id, country, weight_full, weight_fractional)
  } else {
    C_long <- C1 %>% select(paper_id, country, weight_full, weight_fractional)
  }
} else {
  D <- readr::read_csv(country_input_path, show_col_types = FALSE)
  assert_true(all(c("paper_id","countries_set","n_countries") %in% names(D)),
              "docs_with_countries.csv deve conter paper_id, countries_set, n_countries.")
  
  D2 <- D %>%
    transmute(
      paper_id = as.character(paper_id),
      countries_set = as.character(countries_set),
      n_countries_doc = as.integer(n_countries),
      country_list = lapply(countries_set, split_semicolon)
    )
  
  n_from_set <- vapply(D2$country_list, length, integer(1))
  bad <- which(!is.na(D2$n_countries_doc) & D2$n_countries_doc != n_from_set)
  if (length(bad) > 0) {
    log_msg("WARNING: n_countries != length(countries_set) em ", length(bad), " papers. Recalculando n_countries_doc.")
    D2$n_countries_doc <- n_from_set
  }
  
  C_long <- D2 %>%
    select(paper_id, n_countries_doc, country_list) %>%
    tidyr::unnest_longer(country_list, values_to="country") %>%
    mutate(
      country = str_squish(as.character(country)),
      weight_full = 1.0,
      weight_fractional = ifelse(is.na(n_countries_doc) | n_countries_doc <= 0, NA_real_, 1.0 / as.numeric(n_countries_doc))
    ) %>%
    filter(!is.na(country), nzchar(country)) %>%
    select(paper_id, country, weight_full, weight_fractional)
}

assert_true(nrow(C_long) > 0, "paper-country long resultou em 0 linhas (hard fail).")
assert_true(all(C_long$weight_full == 1.0, na.rm = TRUE), "weight_full != 1 detectado (hard fail).")
assert_true(all(is.finite(C_long$weight_fractional) & C_long$weight_fractional > 0), "weight_fractional inválido/<=0 detectado (hard fail).")

paper_intl <- C_long %>%
  group_by(paper_id) %>%
  summarise(n_countries = n_distinct(country), intl = (n_countries >= 2), .groups="drop")

# ----------------------------
# 4) Artigo + refsets → MNCS/Top10
# ----------------------------
A <- readr::read_csv(paths$in_article, show_col_types = FALSE)
R <- readr::read_csv(paths$in_refsets, show_col_types = FALSE)

assert_true(all(c("paper_id","year","citations_harmonized","field_id_primary") %in% names(A)),
            "article_citations_primary_field.csv requer paper_id, year, citations_harmonized, field_id_primary.")
assert_true(all(c("field_id_primary","year","E_fy","p90_fy","n_papers_cell") %in% names(R)),
            "field_year_reference_sets.csv requer field_id_primary, year, E_fy, p90_fy, n_papers_cell.")

A2 <- A %>%
  transmute(
    paper_id = as.character(paper_id),
    year = suppressWarnings(as.integer(year)),
    field_id_primary = str_squish(as.character(field_id_primary)),
    citations_harmonized = suppressWarnings(as.numeric(citations_harmonized))
  ) %>%
  mutate(
    eligible_norm =
      !is.na(year) & year >= year_min & year <= year_max &
      !is.na(field_id_primary) & nzchar(field_id_primary) &
      is.finite(citations_harmonized) & citations_harmonized >= 0
  )

R2 <- R %>%
  transmute(
    field_id_primary = str_squish(as.character(field_id_primary)),
    year = as.integer(year),
    n_papers_cell = as.integer(n_papers_cell),
    E_fy = as.numeric(E_fy),
    p90_fy = as.numeric(p90_fy)
  )

article_imp <- A2 %>%
  left_join(R2, by=c("field_id_primary","year")) %>%
  mutate(
    refset_matched = eligible_norm & !is.na(E_fy) & !is.na(p90_fy),
    mncs_i = ifelse(refset_matched & is.finite(E_fy) & E_fy > 0, citations_harmonized / E_fy, NA_real_),
    top10_i = ifelse(refset_matched, citations_harmonized >= p90_fy, NA)
  )

# Cobertura: todo paper elegível deve bater na célula field-year
assert_true(sum(article_imp$refset_matched) == sum(article_imp$eligible_norm),
            "Cobertura inconsistente: papers elegíveis sem match em reference sets (hard fail).")

cells_E0 <- R2 %>% filter(is.finite(E_fy) & E_fy == 0) %>% arrange(field_id_primary, year)
readr::write_csv(cells_E0, paths$out_cells_E0)

article_out <- article_imp %>%
  transmute(
    paper_id, year, field_id_primary, citations_harmonized,
    E_fy, p90_fy, n_papers_cell,
    mncs_i,
    top10_i = ifelse(is.na(top10_i), NA_integer_, ifelse(top10_i, 1L, 0L)),
    eligible_norm, refset_matched
  ) %>% arrange(year, field_id_primary, paper_id)
readr::write_csv(article_out, paths$out_article)

# ----------------------------
# 5) Income mapping (World Bank)
# ----------------------------
resolve_income_path <- function() {
  if (file.exists(paths$in_wb_income_raw)) return(paths$in_wb_income_raw)
  if (file.exists(paths$in_wb_income_fallback)) return(paths$in_wb_income_fallback)
  stop_logged("Arquivo WB income não encontrado.")
}
income_path <- resolve_income_path()
log_msg("Income file: ", fs::path_rel(income_path, start = project_root))

Iraw <- readr::read_csv(income_path, show_col_types = FALSE)

pick_first <- function(nms, candidates) {
  for (c in candidates) if (c %in% nms) return(c)
  NA_character_
}
nms <- names(Iraw)

col_country <- pick_first(nms, c("country","Country","economy","Economy","name","Name"))
assert_true(!is.na(col_country), "Não foi possível identificar a coluna de país no arquivo WB income.")

col_income <- pick_first(nms, c("income_label","income_group","income","income_code"))
if (is.na(col_income)) {
  hits <- grep("income", nms, ignore.case = TRUE, value = TRUE)
  if (length(hits) > 0) col_income <- hits[1]
}
assert_true(!is.na(col_income), "Não foi possível identificar a coluna de income no arquivo WB income.")

I <- Iraw %>%
  transmute(
    country = str_squish(as.character(.data[[col_country]])),
    income_raw = str_squish(as.character(.data[[col_income]]))
  ) %>%
  filter(!is.na(country) & nzchar(country)) %>%
  distinct(country, .keep_all = TRUE) %>%
  mutate(
    income_raw_upper = toupper(income_raw),
    income_group_std = case_when(
      income_raw_upper %in% c("H","HI") ~ "high",
      income_raw_upper %in% c("UM","UMI") ~ "upper-middle",
      income_raw_upper %in% c("LM","LMI") ~ "lower-middle",
      income_raw_upper %in% c("L","LI") ~ "low",
      str_detect(tolower(income_raw), "high") ~ "high",
      str_detect(tolower(income_raw), "upper") ~ "upper-middle",
      str_detect(tolower(income_raw), "lower") ~ "lower-middle",
      str_detect(tolower(income_raw), "\\blow\\b") ~ "low",
      TRUE ~ NA_character_
    ),
    income_bloc = case_when(
      income_group_std == "high" ~ "High",
      income_group_std %in% c("upper-middle","lower-middle","low") ~ "Low_Middle",
      TRUE ~ NA_character_
    )
  ) %>%
  select(country, income_group_std, income_bloc)

# ----------------------------
# 6) Agregação por país + h-index + anexar income_*
# ----------------------------
X <- C_long %>%
  left_join(article_imp %>% select(paper_id, citations_harmonized, mncs_i, top10_i, eligible_norm), by="paper_id") %>%
  left_join(paper_intl %>% select(paper_id, intl), by="paper_id")

Xw <- X %>% filter(eligible_norm)
assert_true(nrow(Xw) > 0, "Após filtrar eligible_norm, Xw ficou vazio (hard fail).")

h_index_vec <- function(v) {
  v <- v[is.finite(v) & v >= 0]
  if (length(v) == 0) return(0L)
  v <- sort(v, decreasing = TRUE)
  as.integer(sum(v >= seq_along(v)))
}

h_tbl <- Xw %>%
  distinct(country, paper_id, citations_harmonized) %>%
  group_by(country) %>%
  summarise(
    n_papers_unique = n_distinct(paper_id),
    h_index_thematic = h_index_vec(citations_harmonized),
    .groups="drop"
  )

agg_country_base <- function(df, wcol, label) {
  df %>%
    group_by(country) %>%
    summarise(
      TP = sum(.data[[wcol]]),
      TC = sum(.data[[wcol]] * citations_harmonized),
      CPP = ifelse(TP > 0, TC / TP, NA_real_),
      
      TP_norm = sum(.data[[wcol]] * is.finite(mncs_i)),
      MNCS = ifelse(TP_norm > 0, sum(.data[[wcol]] * mncs_i, na.rm=TRUE) / TP_norm, NA_real_),
      
      TP_top10 = sum(.data[[wcol]] * !is.na(top10_i)),
      PPtop10 = ifelse(TP_top10 > 0, sum(.data[[wcol]] * (top10_i %in% TRUE), na.rm=TRUE) / TP_top10, NA_real_),
      
      TP_intl = sum(.data[[wcol]] * (intl %in% TRUE)),
      share_intl = ifelse(TP > 0, TP_intl / TP, NA_real_),
      .groups="drop"
    ) %>%
    mutate(counting = label) %>%
    left_join(h_tbl, by="country") %>%
    left_join(I, by="country") %>%
    arrange(desc(TP), country)
}

country_full <- agg_country_base(Xw, "weight_full", "full")
country_frac <- agg_country_base(Xw, "weight_fractional", "fractional")

unmatched <- country_full %>%
  filter(is.na(income_group_std) | is.na(income_bloc)) %>%
  arrange(desc(TP), country) %>%
  slice_head(n=200)
readr::write_csv(unmatched, paths$out_income_unm)

income_summary <- tibble(
  income_file_used = fs::path_rel(income_path, start = project_root),
  income_country_col = col_country,
  income_income_col = col_income,
  n_countries_total = nrow(country_full),
  n_countries_income_mapped = sum(!is.na(country_full$income_group_std)),
  share_income_mapped = mean(!is.na(country_full$income_group_std)),
  n_levels_income_group_std = n_distinct(country_full$income_group_std[!is.na(country_full$income_group_std)]),
  levels_income_group_std = paste(sort(unique(country_full$income_group_std[!is.na(country_full$income_group_std)])), collapse=";"),
  n_levels_income_bloc = n_distinct(country_full$income_bloc[!is.na(country_full$income_bloc)]),
  levels_income_bloc = paste(sort(unique(country_full$income_bloc[!is.na(country_full$income_bloc)])), collapse=";")
)
readr::write_csv(income_summary, paths$out_income_sum)

readr::write_csv(country_full, paths$out_country_full)
readr::write_csv(country_frac, paths$out_country_frac)

# ----------------------------
# 7) Agregação por renda (full)
# ----------------------------
agg_income <- function(df, group_col, wcol) {
  df %>%
    filter(!is.na(.data[[group_col]])) %>%
    group_by(.data[[group_col]]) %>%
    summarise(
      TP = sum(.data[[wcol]]),
      TC = sum(.data[[wcol]] * citations_harmonized),
      CPP = ifelse(TP > 0, TC / TP, NA_real_),
      
      TP_norm = sum(.data[[wcol]] * is.finite(mncs_i)),
      MNCS = ifelse(TP_norm > 0, sum(.data[[wcol]] * mncs_i, na.rm=TRUE) / TP_norm, NA_real_),
      
      TP_top10 = sum(.data[[wcol]] * !is.na(top10_i)),
      PPtop10 = ifelse(TP_top10 > 0, sum(.data[[wcol]] * (top10_i %in% TRUE), na.rm=TRUE) / TP_top10, NA_real_),
      
      TP_intl = sum(.data[[wcol]] * (intl %in% TRUE)),
      share_intl = ifelse(TP > 0, TP_intl / TP, NA_real_),
      .groups="drop"
    ) %>%
    rename(group = 1) %>%
    arrange(desc(TP), group)
}

Xw_income <- Xw %>% left_join(I, by="country")

income_4_full <- agg_income(Xw_income, "income_group_std", "weight_full") %>%
  mutate(level="income_group_4", counting="full")

income_bloc_full <- agg_income(Xw_income, "income_bloc", "weight_full") %>%
  mutate(level="income_bloc_2", counting="full")

readr::write_csv(bind_rows(income_4_full, income_bloc_full), paths$out_income_full)

# ----------------------------
# 8) Robustez (full vs fractional)
# ----------------------------
rank_desc <- function(x) rank(-x, ties.method="min", na.last="keep")

rob <- country_full %>%
  select(country, TP_full=TP, TC_full=TC, CPP_full=CPP, MNCS_full=MNCS, PPtop10_full=PPtop10) %>%
  full_join(country_frac %>% select(country, TP_frac=TP, TC_frac=TC, CPP_frac=CPP, MNCS_frac=MNCS, PPtop10_frac=PPtop10),
            by="country") %>%
  mutate(
    rank_TP_full = rank_desc(TP_full),
    rank_TP_frac = rank_desc(TP_frac),
    delta_rank_TP = rank_TP_frac - rank_TP_full
  )

rho <- tibble(
  indicator = c("TP","TC","CPP","MNCS","PPtop10"),
  spearman_rho = c(
    suppressWarnings(cor(rob$TP_full, rob$TP_frac, method="spearman", use="pairwise.complete.obs")),
    suppressWarnings(cor(rob$TC_full, rob$TC_frac, method="spearman", use="pairwise.complete.obs")),
    suppressWarnings(cor(rob$CPP_full, rob$CPP_frac, method="spearman", use="pairwise.complete.obs")),
    suppressWarnings(cor(rob$MNCS_full, rob$MNCS_frac, method="spearman", use="pairwise.complete.obs")),
    suppressWarnings(cor(rob$PPtop10_full, rob$PPtop10_frac, method="spearman", use="pairwise.complete.obs"))
  )
)

rob_out <- bind_rows(
  rob %>%
    transmute(
      section="country_rank_table",
      indicator=NA_character_,
      spearman_rho=NA_real_,
      country,
      TP_full, TP_frac, rank_TP_full, rank_TP_frac, delta_rank_TP,
      TC_full, TC_frac, CPP_full, CPP_frac, MNCS_full, MNCS_frac, PPtop10_full, PPtop10_frac
    ),
  rho %>%
    transmute(
      section="spearman_summary",
      indicator,
      spearman_rho,
      country=NA_character_,
      TP_full=NA_real_, TP_frac=NA_real_, rank_TP_full=NA_real_, rank_TP_frac=NA_real_, delta_rank_TP=NA_real_,
      TC_full=NA_real_, TC_frac=NA_real_, CPP_full=NA_real_, CPP_frac=NA_real_, MNCS_full=NA_real_, MNCS_frac=NA_real_,
      PPtop10_full=NA_real_, PPtop10_frac=NA_real_
    )
)
readr::write_csv(rob_out, paths$out_robust)

# ----------------------------
# 9) Testes estatísticos condicionais
# ----------------------------
safe_kw_dunn <- function(df, y, g = "income_group_std") {
  d0 <- df %>% select(all_of(g), all_of(y)) %>% filter(!is.na(.data[[g]]), is.finite(.data[[y]]))
  k <- n_distinct(d0[[g]])
  if (k < 2) {
    return(tibble(block="income_group_4", indicator=y, test="Kruskal_Wallis", status="SKIPPED",
                  reason=paste0("Grouping factor has <2 levels (k=",k,") after filtering."),
                  statistic=NA_real_, df=NA_real_, p_value=NA_real_, comparison=NA_character_, z=NA_real_, p_adj=NA_real_,
                  n_total=nrow(d0), effect_r=NA_real_))
  }
  f <- as.formula(paste0(y," ~ ",g))
  kw <- kruskal.test(f, data=d0)
  dunn <- suppressWarnings(FSA::dunnTest(f, data=d0, method="bonferroni"))$res %>%
    as_tibble() %>%
    transmute(block="income_group_4", indicator=y, test="Dunn_Bonferroni", status="OK", reason=NA_character_,
              statistic=NA_real_, df=NA_real_, p_value=NA_real_, comparison=Comparison, z=Z, p_adj=P.adj,
              n_total=nrow(d0), effect_r=NA_real_)
  bind_rows(
    tibble(block="income_group_4", indicator=y, test="Kruskal_Wallis", status="OK", reason=NA_character_,
           statistic=unname(kw$statistic), df=unname(kw$parameter), p_value=kw$p.value,
           comparison=NA_character_, z=NA_real_, p_adj=NA_real_, n_total=nrow(d0), effect_r=NA_real_),
    dunn
  )
}

safe_mwu_r <- function(df, y, g = "income_bloc") {
  d0 <- df %>% select(all_of(g), all_of(y)) %>% filter(!is.na(.data[[g]]), is.finite(.data[[y]]))
  k <- n_distinct(d0[[g]])
  if (k != 2) {
    return(tibble(block="income_bloc_2", indicator=y, test="Mann_Whitney", status="SKIPPED",
                  reason=paste0("Grouping factor must have exactly 2 levels (k=",k,") after filtering."),
                  statistic=NA_real_, df=NA_real_, p_value=NA_real_, comparison=NA_character_, z=NA_real_, p_adj=NA_real_,
                  n_total=nrow(d0), effect_r=NA_real_))
  }
  f <- as.formula(paste0(y," ~ ",g))
  wt <- wilcox.test(f, data=d0, exact=FALSE)
  eff <- rstatix::wilcox_effsize(d0, formula=f) %>% transmute(effect_r = effsize)
  tibble(block="income_bloc_2", indicator=y, test="Mann_Whitney", status="OK", reason=NA_character_,
         statistic=NA_real_, df=NA_real_, p_value=wt$p.value, comparison=NA_character_, z=NA_real_, p_adj=NA_real_,
         n_total=nrow(d0), effect_r=eff$effect_r[1])
}

indicators_test <- c("TP","CPP","MNCS","PPtop10")
tests_out <- bind_rows(
  bind_rows(lapply(indicators_test, function(v) safe_kw_dunn(country_full, v, g="income_group_std"))),
  bind_rows(lapply(indicators_test, function(v) safe_mwu_r(country_full, v, g="income_bloc")))
) %>% select(block, indicator, test, status, reason, statistic, df, p_value, comparison, z, p_adj, n_total, effect_r)

readr::write_csv(tests_out, paths$out_tests)

# ----------------------------
# 10) Checks + Hashes (com verificação forte)
# ----------------------------
critical_outs <- c(
  paths$out_article,
  paths$out_country_full, paths$out_country_frac,
  paths$out_income_full, paths$out_robust, paths$out_tests,
  paths$out_income_unm, paths$out_cells_E0, paths$out_income_sum,
  paths$log_file, paths$checks_file
)
for (p in critical_outs) assert_true(fs::file_exists(p), paste0("Falha: output não foi criado: ", p))

assert_true(all(c("income_group_std","income_bloc") %in% names(country_full)),
            "Falha: TableS25 (country_full) não contém income_group_std/income_bloc.")
assert_true(all(c("income_group_std","income_bloc") %in% names(country_frac)),
            "Falha: TableS26 (country_frac) não contém income_group_std/income_bloc.")

write_report_section("SUMMARY", c(
  paste0("Country input: ", fs::path_rel(country_input_path, start = project_root)),
  paste0("Income file used: ", fs::path_rel(income_path, start = project_root)),
  paste0("Income mapping share (countries): ", round(readr::read_csv(paths$out_income_sum, show_col_types = FALSE)$share_income_mapped[1], 6)),
  "",
  paste0("WROTE: ", fs::path_rel(paths$out_article, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_country_full, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_country_frac, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_income_full, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_robust, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_tests, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_income_unm, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_cells_E0, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_income_sum, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$log_file, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$checks_file, start = project_root))
))

hash_targets <- unique(c(
  paths$params_yml, paths$in_article, paths$in_refsets,
  country_input_path, income_path,
  critical_outs
))
hash_targets <- unique(hash_targets[file.exists(hash_targets)])

update_hashes_compat(project_root, hash_targets, paths$hashes_file, script_id, run_id)

# verificação forte: hashes contém outputs críticos (por coluna file OU filepath_relativo)
assert_true(fs::file_exists(paths$hashes_file), "hashes_sha256.csv não existe após update_hashes (hard fail).")
H <- suppressWarnings(readr::read_csv(paths$hashes_file, col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE))
if (!("file" %in% names(H)) && ("filepath_relativo" %in% names(H))) H$file <- H$filepath_relativo
if (!("filepath_relativo" %in% names(H)) && ("file" %in% names(H))) H$filepath_relativo <- H$file

critical_rel <- gsub("\\\\", "/", fs::path_rel(critical_outs, start = project_root))
missing_in_hashes <- setdiff(critical_rel, H$file)
assert_true(length(missing_in_hashes) == 0,
            paste0("hashes_sha256.csv NÃO contém outputs críticos: ",
                   paste(missing_in_hashes, collapse = " | "),
                   " (hard fail)."))

log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: ", script_id, " concluído.")
