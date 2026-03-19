############################################################
# 06_01_00_compute_journal_concentration_hhi_rankfreq_v1.3.4.R
#
# Patch v1.3.4 (melhoria efetiva solicitada):
#   - TableS41_journal_ranking_full.csv passa a refletir o universo
#     PÓS-normalização segura de títulos (clusters), alinhando-se ao
#     n_journals reportado em TableS42/TableS42b e ao smoke test.
#   - Adiciona TableS43b_journal_title_normalization_clusters.csv
#     com diagnóstico dos clusters (normalização conservadora).
#
# Mantém:
#   - outputs e schemas esperados (smoke test v1.5.1)
#   - auditabilidade (logs/checks/hashes schema file/sha256/computed_at)
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Dependências (com modo NO_INSTALL)
# ----------------------------
install_if_missing <- function(pkgs) {
  no_install <- Sys.getenv("SCIENT_AUDIT_NO_INSTALL", unset = "0") == "1"
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    if (no_install) {
      stop(paste0("Pacotes ausentes e SCIENT_AUDIT_NO_INSTALL=1: ", paste(missing, collapse = ", ")), call. = FALSE)
    }
    install.packages(missing, dependencies = TRUE)
  }
}

install_if_missing(c("fs","yaml","readr","digest","dplyr","stringr","tibble","ggplot2"))
suppressPackageStartupMessages({
  library(fs); library(yaml); library(readr); library(digest)
  library(dplyr); library(stringr); library(tibble)
  library(ggplot2)
})

# ----------------------------
# 1) Projeto + paths
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = getwd())
project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)

script_id <- "06_01_00_compute_journal_concentration_hhi_rankfreq_v1.3.4"
run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")

paths <- list(
  params_yml = file.path(project_root, "01_config", "params.yml"),
  
  canon_rds = file.path(project_root, "02_intermediate", "M_merged_dedup_canonical.rds"),
  canon_csv = file.path(project_root, "02_intermediate", "M_merged_dedup_canonical.csv"),
  
  out_tables = file.path(project_root, "03_outputs", "tables"),
  out_figs   = file.path(project_root, "03_outputs", "figures"),
  
  out_table4  = file.path(project_root, "03_outputs", "tables", "Table4_top20_journals_by_TP.csv"),
  out_table4b = file.path(project_root, "03_outputs", "tables", "Table4b_top20_journals_by_TP_excluding_unknown.csv"),
  
  out_S41  = file.path(project_root, "03_outputs", "tables", "TableS41_journal_ranking_full.csv"),
  out_S42  = file.path(project_root, "03_outputs", "tables", "TableS42_journal_concentration_HHI.csv"),
  out_S42b = file.path(project_root, "03_outputs", "tables", "TableS42b_journal_concentration_HHI_sensitivity.csv"),
  out_S43  = file.path(project_root, "03_outputs", "tables", "TableS43_unknown_journal_bucket_diagnostics.csv"),
  
  # NOVO (diagnóstico da normalização por clusters; não é requerido pelo smoke test, mas é útil/auditável)
  out_S43b = file.path(project_root, "03_outputs", "tables", "TableS43b_journal_title_normalization_clusters.csv"),
  
  fig6_png = file.path(project_root, "03_outputs", "figures", "Figure6_journal_rank_frequency_loglog.png"),
  fig6_cap = file.path(project_root, "03_outputs", "figures", "Figure6_journal_rank_frequency_loglog_caption.txt"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  
  hashes_file = file.path(project_root, "04_audit", "hashes", "hashes_sha256.csv"),
  log_file    = file.path(project_root, "04_audit", "logs", paste0(script_id, ".log")),
  checks_file = file.path(project_root, "04_audit", "reports", paste0(script_id, "_checks.txt"))
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(paths$out_tables); ensure_dir(paths$out_figs)
ensure_dir(paths$audit_logs); ensure_dir(paths$audit_reports); ensure_dir(paths$audit_hashes)

# cria/zera logs e checks no começo (garante criação mesmo se falhar depois)
writeLines(character(), paths$log_file, useBytes = TRUE)
writeLines(character(), paths$checks_file, useBytes = TRUE)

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
    paste0("Script: ", script_id)
  )
  cat(paste0(hdr, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
  cat(paste0(lines, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
}

# ----------------------------
# 2) Utilitários: params + hashes (schema file/sha256/computed_at)
# ----------------------------
get_param <- function(x, dotted_key, default = NULL) {
  parts <- strsplit(dotted_key, "\\.", fixed = FALSE)[[1]]
  cur <- x
  for (p in parts) {
    if (is.list(cur) && !is.null(cur[[p]])) cur <- cur[[p]] else return(default)
  }
  cur
}

sha256_file <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

update_hashes <- function(files, hash_csv, project_root) {
  files <- unique(files[file.exists(files)])
  files_abs <- normalizePath(files, winslash = "/", mustWork = TRUE)
  root_abs  <- normalizePath(project_root, winslash = "/", mustWork = TRUE)
  
  files_rel <- fs::path_rel(files_abs, start = root_abs)
  files_rel <- gsub("\\\\", "/", files_rel)
  
  df_new <- tibble(
    file = as.character(files_rel),
    sha256 = vapply(files_abs, sha256_file, character(1)),
    computed_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  ) %>% arrange(file)
  
  req <- c("file","sha256","computed_at")
  if (file.exists(hash_csv)) {
    df_old <- readr::read_csv(
      hash_csv,
      col_types = readr::cols(
        file = readr::col_character(),
        sha256 = readr::col_character(),
        computed_at = readr::col_character()
      ),
      show_col_types = FALSE
    )
    if (!all(req %in% names(df_old))) {
      stop_logged("hashes_sha256.csv existe, mas schema inválido (esperado: file, sha256, computed_at).")
    }
    df_out <- df_old %>%
      select(any_of(req)) %>%
      filter(!file %in% df_new$file) %>%
      bind_rows(df_new) %>%
      arrange(file)
  } else {
    df_out <- df_new
  }
  readr::write_csv(df_out, hash_csv)
  invisible(df_out)
}

# ----------------------------
# 3) Carregar params + canônico
# ----------------------------
log_msg("Project root: ", project_root)
log_msg("Script: ", script_id)

params <- list()
if (fs::file_exists(paths$params_yml)) {
  params <- yaml::read_yaml(paths$params_yml)
  log_msg("Loaded params.yml: ", fs::path_rel(paths$params_yml, start = project_root))
} else {
  log_msg("WARNING: params.yml not found (ok) -> using defaults.")
}

year_start <- as.integer(get_param(params, "analysis.window_year_start", default = 1980))
year_end   <- as.integer(get_param(params, "analysis.window_year_end", default = 2025))
assert_true(is.finite(year_start) && is.finite(year_end) && year_start <= year_end,
            "analysis.window_year_start/end inválidos.")

rankfreq_tail_top_n <- as.integer(get_param(params, "journal.rankfreq_tail_top_n", default = 50))
if (!is.finite(rankfreq_tail_top_n) || rankfreq_tail_top_n < 2) rankfreq_tail_top_n <- 50L

unknown_bucket_label <- as.character(get_param(params, "journal.unknown_bucket_label", default = "Unknown/NA"))
if (is.na(unknown_bucket_label) || !nzchar(str_trim(unknown_bucket_label))) unknown_bucket_label <- "Unknown/NA"

canon_path <- if (fs::file_exists(paths$canon_rds)) paths$canon_rds else paths$canon_csv
assert_true(fs::file_exists(canon_path), paste0("Canônico não encontrado: ", canon_path))

canon <- if (grepl("\\.rds$", canon_path, ignore.case = TRUE)) readRDS(canon_path) else readr::read_csv(canon_path, show_col_types = FALSE)
assert_true(is.data.frame(canon) && nrow(canon) > 0, "Canônico inválido/0 linhas.")
assert_true("paper_id" %in% names(canon), "Canônico não tem paper_id.")

write_report_section("INPUTS", c(
  paste0("canonical: ", fs::path_rel(canon_path, start = project_root)),
  paste0("analysis window: ", year_start, "–", year_end),
  paste0("rankfreq_tail_top_n: ", rankfreq_tail_top_n),
  paste0("unknown_bucket_label: ", unknown_bucket_label)
))

# ----------------------------
# 4) Detectar coluna de journal + ano
# ----------------------------
pick_col_ci <- function(df, candidates) {
  nms <- names(df)
  nms_low <- tolower(nms)
  for (cand in candidates) {
    i <- match(tolower(cand), nms_low)
    if (!is.na(i)) return(nms[i])
  }
  NA_character_
}

year_col <- pick_col_ci(canon, c("year","py","publication_year"))
assert_true(!is.na(year_col), "Canônico: não encontrei coluna de ano (candidates: year/py/publication_year).")

journal_col <- pick_col_ci(canon, c("source_title","sourcetitle","journal","so","source","source_title_clean","source.title"))
assert_true(!is.na(journal_col),
            "Canônico: não encontrei coluna de journal/source_title (candidates: source_title/journal/SO/source...).")

log_msg("Detected columns: year='", year_col, "'; journal='", journal_col, "'")

write_report_section("COLUMN_MAPPING", c(
  paste0("paper_id: paper_id"),
  paste0("year: ", year_col),
  paste0("journal_raw: ", journal_col)
))

# ----------------------------
# 5) Base: janela + journal raw limpo
# ----------------------------
X <- canon %>%
  transmute(
    paper_id = as.character(.data$paper_id),
    year = suppressWarnings(as.integer(.data[[year_col]])),
    journal_raw = as.character(.data[[journal_col]])
  )

assert_true(all(!is.na(X$paper_id) & nzchar(X$paper_id)), "paper_id vazio/NA no canônico (hard fail).")

Xw <- X %>%
  filter(is.finite(year), year >= year_start, year <= year_end) %>%
  distinct(paper_id, .keep_all = TRUE)

n_papers_window <- nrow(Xw)
assert_true(n_papers_window > 0, "0 papers na janela analítica (ver year_start/year_end).")

# ----------------------------
# 6) Normalização segura (CONSERVADORA) + clusters
# ----------------------------
clean_journal_raw <- function(x) {
  s <- str_squish(as.character(x))
  s[is.na(s) | s == ""] <- unknown_bucket_label
  
  s_low <- tolower(s)
  is_unk <- s_low %in% c("unknown", "unknown/na", "unknown/na.", "na", "n/a", "unknown / na") |
    str_detect(s_low, "^unknown\\b") |
    str_detect(s_low, "^n/?a\\b")
  s[is_unk] <- unknown_bucket_label
  s
}

# Normalização segura: apenas transformações "semântica-zero" (no sentido editorial):
# - trim/squish
# - casefold (upper)
# - unificar '&' -> 'AND'
# - remover pontuação redundante (.,;:()[]{}'"` etc) -> espaço
# - colapsar espaços
# - NÃO faz fuzzy, NÃO remove stopwords, NÃO expande abreviações
journal_key_safe <- function(x) {
  s <- clean_journal_raw(x)
  # preserve unknown as a dedicated key
  s[ s == unknown_bucket_label ] <- unknown_bucket_label
  
  z <- toupper(s)
  z <- str_replace_all(z, "&", " AND ")
  # pontuação -> espaço (conservador)
  z <- str_replace_all(z, "[\\.,;:!\\?\\(\\)\\[\\]\\{\\}<>\"'`]", " ")
  # hífens e barras: também virar espaço (freq. em títulos; seguro)
  z <- str_replace_all(z, "[-/]+", " ")
  z <- str_squish(z)
  
  # garantir unknown bucket estável
  z[ z == "" | is.na(z) ] <- toupper(unknown_bucket_label)
  z
}

Xw <- Xw %>%
  mutate(
    journal_raw2 = clean_journal_raw(journal_raw),
    journal_key  = journal_key_safe(journal_raw2),
    is_unknown   = (journal_raw2 == unknown_bucket_label)
  )

# Clusters por journal_key: escolher "representative title" = variante mais frequente (TP),
# e em empate escolhe lexicograficamente (determinístico).
cluster_tbl <- Xw %>%
  group_by(journal_key, journal_raw2) %>%
  summarise(TP_variant = n(), .groups = "drop") %>%
  group_by(journal_key) %>%
  mutate(
    n_variants = n(),
    TP_key = sum(TP_variant)
  ) %>%
  arrange(journal_key, desc(TP_variant), journal_raw2) %>%
  mutate(is_rep = row_number() == 1) %>%
  ungroup()

rep_map <- cluster_tbl %>%
  filter(is_rep) %>%
  transmute(
    journal_key = journal_key,
    journal = journal_raw2,             # representative journal title (human-readable)
    n_variants = n_variants,
    TP_key = TP_key
  )

# Diagnóstico detalhado dos clusters (TableS43b)
clusters_out <- cluster_tbl %>%
  group_by(journal_key) %>%
  summarise(
    journal_rep = journal_raw2[which.max(ifelse(is_rep, 1e18, 0) + TP_variant)], # robusto/determinístico
    n_variants = max(n_variants),
    TP_total = sum(TP_variant),
    variants = paste0(
      journal_raw2[order(-TP_variant, journal_raw2)],
      " (", TP_variant[order(-TP_variant, journal_raw2)], ")",
      collapse = " | "
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(TP_total), journal_rep)

readr::write_csv(clusters_out, paths$out_S43b)

# Atribuir journal (representative) por paper via join com rep_map
Xw2 <- Xw %>%
  select(paper_id, year, journal_key, journal_raw2, is_unknown) %>%
  left_join(rep_map %>% select(journal_key, journal), by = "journal_key") %>%
  mutate(
    journal = ifelse(is.na(journal) | !nzchar(journal), journal_raw2, journal),
    is_unknown = (journal == unknown_bucket_label)
  )

assert_true(all(!is.na(Xw2$journal) & nzchar(Xw2$journal)), "Falha: journal vazio após normalização (hard fail).")

# ----------------------------
# 7) Ranking por journal (AGORA PÓS-NORMALIZAÇÃO)  <-- melhoria efetiva
# ----------------------------
rank_all <- Xw2 %>%
  group_by(journal) %>%
  summarise(TP = n(), .groups = "drop") %>%
  mutate(
    share = TP / sum(TP),
    is_unknown = journal == unknown_bucket_label
  ) %>%
  arrange(desc(TP), journal) %>%
  mutate(rank = row_number()) %>%
  select(rank, journal, TP, share, is_unknown)

assert_true(sum(rank_all$TP) == n_papers_window,
            "Inconsistência: soma TP por journal != n_papers_window (hard fail).")

# TableS41 (pós-normalização)
readr::write_csv(rank_all %>% select(rank, journal, TP, share), paths$out_S41)

# Table4 (Top20 incluindo unknown)
top20_including <- rank_all %>%
  select(rank, journal, TP, share) %>%
  slice_head(n = 20)
readr::write_csv(top20_including, paths$out_table4)

# Table4b (Top20 excluindo unknown)
rank_excl_unknown <- rank_all %>%
  filter(!is_unknown) %>%
  arrange(desc(TP), journal) %>%
  mutate(rank = row_number())

top20_excluding <- rank_excl_unknown %>%
  select(rank, journal, TP, share) %>%
  slice_head(n = 20)
readr::write_csv(top20_excluding, paths$out_table4b)

# ----------------------------
# 8) Métricas: HHI + rankfreq slope
# ----------------------------
hhi_from_TP <- function(tp) {
  tp <- tp[is.finite(tp) & tp > 0]
  if (length(tp) == 0) return(NA_real_)
  s <- tp / sum(tp)
  sum(s^2)
}

rankfreq_slope_log10 <- function(tp, tail_top_n) {
  tp <- tp[is.finite(tp) & tp > 0]
  tp <- sort(tp, decreasing = TRUE)
  n <- length(tp)
  if (n < 2) return(list(slope = NA_real_, r2 = NA_real_, top_n_effective = n))
  
  top_n_eff <- min(as.integer(tail_top_n), n)
  if (!is.finite(top_n_eff) || top_n_eff < 2) return(list(slope = NA_real_, r2 = NA_real_, top_n_effective = top_n_eff))
  
  tp_tail <- tp[seq_len(top_n_eff)]
  r <- seq_len(top_n_eff)
  
  df <- data.frame(x = log10(r), y = log10(tp_tail))
  fit <- stats::lm(y ~ x, data = df)
  
  slope <- as.numeric(stats::coef(fit)[["x"]])
  r2 <- as.numeric(summary(fit)$r.squared)
  
  list(slope = slope, r2 = r2, top_n_effective = top_n_eff)
}

metrics_one_scenario <- function(df_rank, scenario_label) {
  tp <- df_rank$TP
  n_journals <- nrow(df_rank)
  n_papers <- sum(tp)
  
  hhi01 <- hhi_from_TP(tp)
  rf <- rankfreq_slope_log10(tp, tail_top_n = rankfreq_tail_top_n)
  
  tibble(
    scenario = scenario_label,
    metric = c(
      "n_papers_in_window",
      "n_journals",
      "HHI_0_1",
      "HHI_0_10000",
      "rankfreq_tail_top_n_requested",
      "rankfreq_tail_top_n_effective",
      "rankfreq_slope_log10_TP_vs_log10_rank",
      "rankfreq_r2"
    ),
    value = c(
      as.character(n_papers),
      as.character(n_journals),
      ifelse(is.finite(hhi01), format(hhi01, digits = 16, scientific = TRUE), NA_character_),
      ifelse(is.finite(hhi01), format(hhi01 * 10000, digits = 16, scientific = TRUE), NA_character_),
      as.character(rankfreq_tail_top_n),
      as.character(rf$top_n_effective),
      ifelse(is.finite(rf$slope), format(rf$slope, digits = 16, scientific = TRUE), NA_character_),
      ifelse(is.finite(rf$r2), format(rf$r2, digits = 16, scientific = TRUE), NA_character_)
    )
  )
}

# ----------------------------
# 9) Diagnóstico explícito do bucket Unknown/NA (TableS43)
# ----------------------------
n_unknown <- sum(rank_all$is_unknown %in% TRUE) %>% { # journals unknown? errado.
  # corrigir: n_unknown papers, não journals
  sum(Xw2$is_unknown %in% TRUE)
}
share_unknown <- n_unknown / n_papers_window
n_journals_total <- n_distinct(rank_all$journal)
n_journals_excl  <- n_distinct(rank_excl_unknown$journal)

unknown_diag <- tibble(
  n_papers_in_window = n_papers_window,
  n_papers_unknown_na_journal = n_unknown,
  share_unknown_na_journal = share_unknown,
  n_journals_total_including_unknown = n_journals_total,
  n_journals_total_excluding_unknown = n_journals_excl
)
readr::write_csv(unknown_diag, paths$out_S43)

# ----------------------------
# 10) Métricas: PRIMARY (TableS42) + Sensibilidade (TableS42b)
# ----------------------------
sens_incl <- metrics_one_scenario(rank_all %>% select(rank, journal, TP, share), "including_unknown") %>%
  bind_rows(tibble(
    scenario = "including_unknown",
    metric = c("n_papers_unknown_na_journal", "share_unknown_na_journal"),
    value = c(as.character(n_unknown), format(share_unknown, digits = 16, scientific = TRUE))
  ))

sens_excl <- metrics_one_scenario(rank_excl_unknown %>% select(rank, journal, TP, share), "excluding_unknown")

S42b <- bind_rows(sens_incl, sens_excl)
readr::write_csv(S42b, paths$out_S42b)

S42_primary <- sens_incl %>%
  filter(!.data$metric %in% c("n_papers_unknown_na_journal","share_unknown_na_journal")) %>%
  select(metric, value) %>%
  bind_rows(
    tibble(metric = "n_papers_unknown_na_journal", value = as.character(n_unknown)),
    tibble(metric = "share_unknown_na_journal", value = format(share_unknown, digits = 16, scientific = TRUE))
  )

readr::write_csv(S42_primary, paths$out_S42)

# ----------------------------
# 11) Figura 6 (log-log) — usando ggplot2 (mais robusto)
# ----------------------------
df_plot <- rank_all %>% arrange(rank)

# Para o fit: usa o mesmo tail_top_n em TP ordenado (rank_all já está em rank)
tp_sorted <- sort(df_plot$TP, decreasing = TRUE)
n_eff <- min(rankfreq_tail_top_n, length(tp_sorted))
n_eff <- ifelse(is.finite(n_eff) && n_eff >= 2, n_eff, NA_integer_)

fit_slope <- NA_real_
fit_r2 <- NA_real_

if (!is.na(n_eff)) {
  r_tail <- seq_len(n_eff)
  df_tail <- data.frame(
    x = log10(r_tail),
    y = log10(tp_sorted[seq_len(n_eff)])
  )
  fit <- stats::lm(y ~ x, data = df_tail)
  fit_slope <- as.numeric(coef(fit)[["x"]])
  fit_r2 <- as.numeric(summary(fit)$r.squared)
}

p_fig <- ggplot(df_plot, aes(x = log10(rank), y = log10(TP))) +
  geom_point(size = 0.9, alpha = 0.65) +
  labs(
    x = "log10(rank)",
    y = "log10(publications per journal)",
    title = "Journal rank–frequency (log–log)"
  ) +
  theme_minimal(base_size = 11)

# linha do fit na cauda (desenhar em coordenadas log10 diretamente)
if (!is.na(n_eff)) {
  r_tail <- seq_len(n_eff)
  x_tail <- log10(r_tail)
  y_hat <- as.numeric(coef(stats::lm(log10(tp_sorted[seq_len(n_eff)]) ~ log10(r_tail)))[1]) +
    as.numeric(coef(stats::lm(log10(tp_sorted[seq_len(n_eff)]) ~ log10(r_tail)))[2]) * x_tail
  
  df_line <- data.frame(x = x_tail, y = y_hat)
  p_fig <- p_fig +
    geom_line(data = df_line, aes(x = x, y = y), linewidth = 0.8) +
    annotate(
      "text",
      x = max(df_plot$rank, na.rm = TRUE) %>% log10() * 0.7,
      y = max(log10(df_plot$TP), na.rm = TRUE) * 0.95,
      label = paste0("tail n = ", n_eff, "\n",
                     "slope = ", signif(fit_slope, 4), "\n",
                     "R2 = ", signif(fit_r2, 4)),
      hjust = 0
    )
}

ggsave(paths$fig6_png, plot = p_fig, width = 9.0, height = 6.5, dpi = 200)

cap <- c(
  "Figure 6. Journal rank–frequency distribution (log–log scale).",
  paste0("Journals were ranked by decreasing number of publications (", year_start, "–", year_end, ")."),
  "Journal titles were aggregated using a conservative (safe) normalization that removes trivial formatting differences (case, whitespace, punctuation, '&' vs 'and').",
  paste0("The line indicates a linear fit to the upper tail of the distribution (top n = ", ifelse(is.na(n_eff), "NA", n_eff), " journals), ",
         "using log10(publications) regressed on log10(rank)."),
  paste0("A sensitivity analysis excluding the '", unknown_bucket_label, "' bucket is reported in TableS42b, ",
         "and the bucket size is reported in TableS43. Normalization cluster diagnostics are reported in TableS43b.")
)
writeLines(cap, paths$fig6_cap, useBytes = TRUE)

# ----------------------------
# 12) Checks/report
# ----------------------------
hhi_incl_01 <- as.numeric(S42b$value[S42b$scenario == "including_unknown" & S42b$metric == "HHI_0_1"][1])
hhi_excl_01 <- as.numeric(S42b$value[S42b$scenario == "excluding_unknown" & S42b$metric == "HHI_0_1"][1])
delta_hhi <- hhi_incl_01 - hhi_excl_01

slope_incl <- S42b$value[S42b$scenario == "including_unknown" & S42b$metric == "rankfreq_slope_log10_TP_vs_log10_rank"][1]
slope_excl <- S42b$value[S42b$scenario == "excluding_unknown" & S42b$metric == "rankfreq_slope_log10_TP_vs_log10_rank"][1]

# alinhar a melhoria: nrow(S41) == n_journals INCLUDING_UNKNOWN no PRIMARY
n_journals_primary <- as.integer(S42_primary$value[S42_primary$metric == "n_journals"][1])
assert_true(is.finite(n_journals_primary), "TableS42 n_journals não numérico (hard fail).")
assert_true(nrow(rank_all) == n_journals_primary,
            paste0("Falha de consistência (hard fail): nrow(TableS41)=", nrow(rank_all),
                   " != TableS42 n_journals=", n_journals_primary,
                   " (TableS41 deve ser pós-normalização)."))

write_report_section("SUMMARY", c(
  paste0("Analysis window: ", year_start, "–", year_end),
  paste0("N papers in window: ", n_papers_window),
  paste0("N journals (including unknown, POST-normalization): ", n_journals_total),
  paste0("N journals (excluding unknown, POST-normalization): ", n_journals_excl),
  paste0("Unknown bucket label: ", unknown_bucket_label),
  paste0("Unknown bucket n_papers: ", n_unknown),
  paste0("Unknown bucket share_papers: ", signif(share_unknown, 6)),
  "",
  "Sensitivity (including vs excluding unknown):",
  paste0("HHI_0_1 including_unknown: ", format(hhi_incl_01, digits = 12)),
  paste0("HHI_0_1 excluding_unknown: ", format(hhi_excl_01, digits = 12)),
  paste0("delta_hhi (incl - excl): ", format(delta_hhi, digits = 12)),
  paste0("slope including_unknown: ", as.character(slope_incl)),
  paste0("slope excluding_unknown: ", as.character(slope_excl)),
  "",
  "Normalization clusters (safe):",
  paste0("n_raw_titles (clusters input): ", nrow(cluster_tbl %>% distinct(journal_raw2))),
  paste0("n_clusters_post_normalization: ", nrow(rank_all)),
  "",
  "WROTE:",
  paste0(" - ", fs::path_rel(paths$out_table4, start = project_root)),
  paste0(" - ", fs::path_rel(paths$out_table4b, start = project_root)),
  paste0(" - ", fs::path_rel(paths$out_S41, start = project_root)),
  paste0(" - ", fs::path_rel(paths$out_S42, start = project_root)),
  paste0(" - ", fs::path_rel(paths$out_S42b, start = project_root)),
  paste0(" - ", fs::path_rel(paths$out_S43, start = project_root)),
  paste0(" - ", fs::path_rel(paths$out_S43b, start = project_root)),
  paste0(" - ", fs::path_rel(paths$fig6_png, start = project_root)),
  paste0(" - ", fs::path_rel(paths$fig6_cap, start = project_root))
))

# invariantes finais (existência e não-vazio)
critical_outs <- c(
  paths$out_table4, paths$out_table4b, paths$out_S41, paths$out_S42, paths$out_S42b, paths$out_S43, paths$out_S43b,
  paths$fig6_png, paths$fig6_cap,
  paths$log_file, paths$checks_file
)
for (p in critical_outs) {
  assert_true(fs::file_exists(p), paste0("Falha: output não foi criado: ", p))
  assert_true(fs::file_info(p)$size > 0, paste0("Falha: output criado mas vazio: ", p))
}

# ----------------------------
# 13) Hashes SHA256 (schema file/sha256/computed_at)
# ----------------------------
# tentativa best-effort de incluir o script se existir no root
this_script_path <- file.path(project_root, "06_01_00_compute_journal_concentration_hhi_rankfreq_v1.3.4.R")

hash_targets <- unique(c(
  if (fs::file_exists(paths$params_yml)) paths$params_yml else character(0),
  canon_path,
  paths$out_table4, paths$out_table4b, paths$out_S41, paths$out_S42, paths$out_S42b, paths$out_S43, paths$out_S43b,
  paths$fig6_png, paths$fig6_cap,
  paths$log_file, paths$checks_file,
  if (fs::file_exists(this_script_path)) this_script_path else character(0)
))
hash_targets <- unique(hash_targets[file.exists(hash_targets)])

update_hashes(hash_targets, paths$hashes_file, project_root = project_root)
assert_true(fs::file_exists(paths$hashes_file), "hashes_sha256.csv não existe após update_hashes (hard fail).")

log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: ", script_id, " concluído.")
