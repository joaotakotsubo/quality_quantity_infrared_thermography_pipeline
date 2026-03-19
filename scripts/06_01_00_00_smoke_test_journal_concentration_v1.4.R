############################################################
# 06_01_00_00_smoke_test_journal_concentration_v1.5.2.R
#
# Smoke test (console-first) para o módulo 06_01 (v1.3+ / v1.3.4+):
#
# (a) Exige outputs (hard fail):
#     - 03_outputs/tables/Table4_top20_journals_by_TP.csv
#     - 03_outputs/tables/Table4b_top20_journals_by_TP_excluding_unknown.csv
#     - 03_outputs/tables/TableS41_journal_ranking_full.csv
#     - 03_outputs/tables/TableS42_journal_concentration_HHI.csv
#     - 03_outputs/tables/TableS42b_journal_concentration_HHI_sensitivity.csv
#     - 03_outputs/tables/TableS43_unknown_journal_bucket_diagnostics.csv
#     - 03_outputs/figures/Figure6_journal_rank_frequency_loglog.png
#     - 03_outputs/figures/Figure6_journal_rank_frequency_loglog_caption.txt
#
# (b) Valida invariantes (hard fail):
#     - schemas mínimos (Table4/4b/S41/S42/S42b/S43)
#     - ranks em S41: 1..N sem buracos/duplicatas; TP>0; share em [0,1]
#     - sum(TP) em S41 == n_papers_in_window (S42)
#     - nrow(S41) == n_journals (S42)   <-- melhoria efetiva (pós-normalização)
#     - cenários including_unknown e excluding_unknown em S42b
#     - cross-check: TableS42(HHI_0_1) == TableS42b(including_unknown, HHI_0_1)
#     - Table4 é consistente com S41 (top 20)
#     - Table4b não contém unknown bucket (respeita params.yml: journal.unknown_bucket_label)
#       e é consistente com S41 (mesmos TP/share para os journals listados)
#     - arquivos de figura/caption com size > 0
#
# (c) OK/WARN (sem hard fail):
#     - unknown bucket: n_unknown e share_unknown (thresholds em params.yml; defaults)
#     - delta_hhi e delta_slope (incl - excl) com thresholds em params.yml; defaults
#
# (d) Opcional (WARN-only; não quebra pipeline antigo):
#     - Se existir TableS43b_journal_title_normalization_clusters.csv:
#         valida schema mínimo e consistência básica (TP_total soma == n_papers_in_window)
#
# WARN thresholds via 01_config/params.yml (defaults):
#   journal.unknown_share_warning               (default 0.05)
#   journal.unknown_n_warning                   (default NA -> desativado)
#   journal.sensitivity_warn_delta_hhi_abs      (default 0.001)
#   journal.sensitivity_warn_delta_slope_abs    (default 0.1)
#   journal.unknown_bucket_label                (default "Unknown/NA")
#
# Requisitos:
#  - SCIENT_AUDIT_PROJECT_ROOT (opcional; default getwd())
############################################################

options(stringsAsFactors = FALSE)

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(fs)
  library(yaml)
})

# ----------------------------
# 0) Root + paths
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = getwd())
cat("\n[SMOKE] Project root:", project_root, "\n")

p_params <- file.path(project_root, "01_config", "params.yml")

p_top20  <- file.path(project_root, "03_outputs", "tables", "Table4_top20_journals_by_TP.csv")
p_top20b <- file.path(project_root, "03_outputs", "tables", "Table4b_top20_journals_by_TP_excluding_unknown.csv")
p_rank   <- file.path(project_root, "03_outputs", "tables", "TableS41_journal_ranking_full.csv")
p_hhi    <- file.path(project_root, "03_outputs", "tables", "TableS42_journal_concentration_HHI.csv")
p_sens   <- file.path(project_root, "03_outputs", "tables", "TableS42b_journal_concentration_HHI_sensitivity.csv")
p_unk    <- file.path(project_root, "03_outputs", "tables", "TableS43_unknown_journal_bucket_diagnostics.csv")
p_fig6   <- file.path(project_root, "03_outputs", "figures", "Figure6_journal_rank_frequency_loglog.png")
p_cap6   <- file.path(project_root, "03_outputs", "figures", "Figure6_journal_rank_frequency_loglog_caption.txt")

# opcional (normalização por clusters)
p_s43b <- file.path(project_root, "03_outputs", "tables", "TableS43b_journal_title_normalization_clusters.csv")

outs_required <- c(p_top20, p_top20b, p_rank, p_hhi, p_sens, p_unk, p_fig6, p_cap6)

cat("\n[SMOKE] Outputs existence (REQUIRED):\n")
for (p in outs_required) {
  cat(" - ", fs::path_rel(p, start = project_root), ":", file.exists(p), "\n")
}
stopifnot(all(file.exists(outs_required)))

# Extra hard-check: size > 0 (especialmente figura/caption)
cat("\n[SMOKE] Outputs non-empty (size > 0):\n")
for (p in outs_required) {
  sz <- fs::file_info(p)$size
  cat(" - ", fs::path_rel(p, start = project_root), " size:", sz, "\n")
  stopifnot(is.finite(sz) && sz > 0)
}

# ----------------------------
# 1) Params.yml (thresholds e unknown label)
# ----------------------------
get_param <- function(x, dotted_key, default = NULL) {
  parts <- strsplit(dotted_key, "\\.", fixed = FALSE)[[1]]
  cur <- x
  for (p in parts) {
    if (is.list(cur) && !is.null(cur[[p]])) cur <- cur[[p]] else return(default)
  }
  cur
}

params <- list()
if (file.exists(p_params)) {
  params <- yaml::read_yaml(p_params)
} else {
  cat("\n[SMOKE][WARN] params.yml não encontrado; usando defaults de WARN e unknown label.\n")
}

unknown_bucket_label <- as.character(get_param(params, "journal.unknown_bucket_label", default = "Unknown/NA"))
if (is.na(unknown_bucket_label) || !nzchar(trimws(unknown_bucket_label))) unknown_bucket_label <- "Unknown/NA"

thr_unknown_share   <- suppressWarnings(as.numeric(get_param(params, "journal.unknown_share_warning", default = 0.05)))
thr_unknown_n       <- suppressWarnings(as.numeric(get_param(params, "journal.unknown_n_warning", default = NA)))
thr_delta_hhi_abs   <- suppressWarnings(as.numeric(get_param(params, "journal.sensitivity_warn_delta_hhi_abs", default = 0.001)))
thr_delta_slope_abs <- suppressWarnings(as.numeric(get_param(params, "journal.sensitivity_warn_delta_slope_abs", default = 0.1)))

# sanity (WARN-only)
if (!is.finite(thr_unknown_share) || thr_unknown_share <= 0 || thr_unknown_share >= 1) {
  cat("\n[SMOKE][WARN] journal.unknown_share_warning inválido; usando default 0.05\n")
  thr_unknown_share <- 0.05
}
if (!is.finite(thr_unknown_n)) {
  thr_unknown_n <- NA_real_ # disabled
} else if (thr_unknown_n < 0) {
  cat("\n[SMOKE][WARN] journal.unknown_n_warning inválido (<0); desativando (NA)\n")
  thr_unknown_n <- NA_real_
}
if (!is.finite(thr_delta_hhi_abs) || thr_delta_hhi_abs <= 0) {
  cat("\n[SMOKE][WARN] journal.sensitivity_warn_delta_hhi_abs inválido; usando default 0.001\n")
  thr_delta_hhi_abs <- 0.001
}
if (!is.finite(thr_delta_slope_abs) || thr_delta_slope_abs <= 0) {
  cat("\n[SMOKE][WARN] journal.sensitivity_warn_delta_slope_abs inválido; usando default 0.1\n")
  thr_delta_slope_abs <- 0.1
}

cat("\n[SMOKE] Config:\n")
cat(" - unknown_bucket_label                    :", shQuote(unknown_bucket_label), "\n")
cat(" - journal.unknown_share_warning           :", thr_unknown_share, "\n")
cat(" - journal.unknown_n_warning               :", ifelse(is.na(thr_unknown_n), "NA (disabled)", thr_unknown_n), "\n")
cat(" - journal.sensitivity_warn_delta_hhi_abs  :", thr_delta_hhi_abs, "\n")
cat(" - journal.sensitivity_warn_delta_slope_abs:", thr_delta_slope_abs, "\n")

# ----------------------------
# 2) Helpers
# ----------------------------
num_strict <- function(x, label = "value", allow_na = FALSE) {
  if (length(x) != 1) stop(paste0("[SMOKE] num_strict expected scalar for ", label), call. = FALSE)
  if (is.na(x) || !nzchar(trimws(as.character(x)))) {
    if (allow_na) return(NA_real_)
    stop(paste0("[SMOKE] Missing numeric for ", label), call. = FALSE)
  }
  s <- trimws(as.character(x))
  ok <- grepl("^[+-]?((\\d+\\.?\\d*)|(\\d*\\.?\\d+))([eE][+-]?\\d+)?$", s)
  if (!ok) stop(paste0("[SMOKE] Non-numeric '", s, "' for ", label), call. = FALSE)
  out <- suppressWarnings(as.numeric(s))
  if (!is.finite(out)) stop(paste0("[SMOKE] Parsed non-finite for ", label, ": ", s), call. = FALSE)
  out
}

smoke_ok   <- function(msg) cat("[SMOKE][OK] ", msg, "\n", sep = "")
smoke_warn <- function(msg) cat("[SMOKE][WARN] ", msg, "\n", sep = "")

status_ok_warn <- function(rule_id, ok, detail_ok, detail_warn) {
  if (isTRUE(ok)) smoke_ok(paste0(rule_id, " - ", detail_ok)) else smoke_warn(paste0(rule_id, " - ", detail_warn))
}

get_mv_value <- function(df_mv, metric_name) {
  v <- df_mv %>% filter(.data$metric == metric_name) %>% pull(.data$value)
  if (length(v) == 0) NA_character_ else as.character(v[1])
}

get_sens_value <- function(df_sens, scenario_name, metric_name) {
  v <- df_sens %>%
    filter(.data$scenario == scenario_name, .data$metric == metric_name) %>%
    pull(.data$value)
  if (length(v) == 0) NA_character_ else as.character(v[1])
}

is_unknown_bucket <- function(x, unk_label) {
  tolower(trimws(as.character(x))) == tolower(trimws(as.character(unk_label)))
}

# ----------------------------
# 3) Load + schema checks (hard fail)
# ----------------------------
top20  <- readr::read_csv(p_top20,  show_col_types = FALSE)
top20b <- readr::read_csv(p_top20b, show_col_types = FALSE)
rank   <- readr::read_csv(p_rank,   show_col_types = FALSE)
hhi    <- readr::read_csv(p_hhi,    show_col_types = FALSE)
sens   <- readr::read_csv(p_sens,   show_col_types = FALSE)
unk    <- readr::read_csv(p_unk,    show_col_types = FALSE)

cat("\n[SMOKE] Dimensions:\n")
cat(" - Table4   :", nrow(top20),  "rows x", ncol(top20),  "cols\n")
cat(" - Table4b  :", nrow(top20b), "rows x", ncol(top20b), "cols\n")
cat(" - TableS41 :", nrow(rank),   "rows x", ncol(rank),   "cols\n")
cat(" - TableS42 :", nrow(hhi),    "rows x", ncol(hhi),    "cols\n")
cat(" - TableS42b:", nrow(sens),   "rows x", ncol(sens),   "cols\n")
cat(" - TableS43 :", nrow(unk),    "rows x", ncol(unk),    "cols\n")

req_top  <- c("rank","journal","TP","share")
req_rank <- c("rank","journal","TP","share")  # fortalecendo: S41 precisa ter rank/share (pipeline atual)
req_hhi  <- c("metric","value")
req_sens <- c("scenario","metric","value")
req_unk  <- c("n_papers_in_window","n_papers_unknown_na_journal","share_unknown_na_journal")

stopifnot(length(setdiff(req_top,  names(top20)))  == 0)
stopifnot(length(setdiff(req_top,  names(top20b))) == 0)
stopifnot(length(setdiff(req_rank, names(rank)))   == 0)
stopifnot(length(setdiff(req_hhi,  names(hhi)))    == 0)
stopifnot(length(setdiff(req_sens, names(sens)))   == 0)
stopifnot(length(setdiff(req_unk,  names(unk)))    == 0)
stopifnot(nrow(unk) >= 1)
stopifnot(nrow(rank) > 10)

smoke_ok("INV-1 schemas mínimos presentes e TableS41 > 10 journals")

# ----------------------------
# 3b) Invariantes fortes da TableS41 (hard fail)
# ----------------------------
rank2 <- rank %>%
  mutate(
    rank = suppressWarnings(as.integer(.data$rank)),
    TP = suppressWarnings(as.integer(.data$TP)),
    share = suppressWarnings(as.numeric(.data$share)),
    journal = as.character(.data$journal)
  )

stopifnot(all(!is.na(rank2$rank)))
stopifnot(all(rank2$rank >= 1))
stopifnot(length(unique(rank2$rank)) == nrow(rank2))
stopifnot(setequal(rank2$rank, seq_len(nrow(rank2))))
stopifnot(all(!is.na(rank2$journal) & nzchar(trimws(rank2$journal))))
stopifnot(all(!is.na(rank2$TP) & rank2$TP > 0))
stopifnot(all(!is.na(rank2$share) & rank2$share >= 0 & rank2$share <= 1))

# ordem consistente: se ordenarmos por rank, TP é não-crescente (pode empatar; não precisa ser estritamente)
rank2_ord <- rank2 %>% arrange(.data$rank)
stopifnot(all(diff(rank2_ord$TP) <= 0))

smoke_ok("INV-1b TableS41: ranks 1..N, TP>0, share in [0,1], TP non-increasing by rank")

# ----------------------------
# 4) Scenarios presence + deltas (hard fail for required numeric)
# ----------------------------
scens <- sort(unique(as.character(sens$scenario)))
cat("\n[SMOKE] Scenarios in TableS42b:\n")
cat(" - ", paste(scens, collapse = "; "), "\n")

stopifnot("including_unknown" %in% scens)
stopifnot("excluding_unknown" %in% scens)
smoke_ok("INV-2 cenários including_unknown e excluding_unknown presentes em TableS42b")

hhi_incl_s <- get_sens_value(sens, "including_unknown", "HHI_0_1")
hhi_excl_s <- get_sens_value(sens, "excluding_unknown", "HHI_0_1")

slope_incl_s <- get_sens_value(sens, "including_unknown", "rankfreq_slope_log10_TP_vs_log10_rank")
slope_excl_s <- get_sens_value(sens, "excluding_unknown", "rankfreq_slope_log10_TP_vs_log10_rank")

hhi_incl <- num_strict(hhi_incl_s, "HHI_0_1 including_unknown")
hhi_excl <- num_strict(hhi_excl_s, "HHI_0_1 excluding_unknown")

slope_incl <- if (is.na(slope_incl_s) || !nzchar(trimws(slope_incl_s))) NA_real_ else num_strict(slope_incl_s, "slope including_unknown")
slope_excl <- if (is.na(slope_excl_s) || !nzchar(trimws(slope_excl_s))) NA_real_ else num_strict(slope_excl_s, "slope excluding_unknown")

delta_hhi <- hhi_incl - hhi_excl
delta_slope <- slope_incl - slope_excl

cat("\n[SMOKE] Sensitivity deltas (incl - excl):\n")
cat(" - HHI_0_1 including_unknown :", format(hhi_incl, digits = 12), "\n")
cat(" - HHI_0_1 excluding_unknown :", format(hhi_excl, digits = 12), "\n")
cat(" - delta_hhi                 :", format(delta_hhi, digits = 12), "\n")
cat(" - slope including_unknown   :", ifelse(is.na(slope_incl), "NA", format(slope_incl, digits = 12)), "\n")
cat(" - slope excluding_unknown   :", ifelse(is.na(slope_excl), "NA", format(slope_excl, digits = 12)), "\n")
cat(" - delta_slope               :", ifelse(is.na(delta_slope), "NA", format(delta_slope, digits = 12)), "\n")

status_ok_warn(
  rule_id = "WARN-DELTA-1 |delta_hhi| threshold",
  ok = is.finite(delta_hhi) && abs(delta_hhi) <= thr_delta_hhi_abs,
  detail_ok = paste0("OK (", signif(abs(delta_hhi), 6), " <= ", thr_delta_hhi_abs, ")"),
  detail_warn = paste0("WARN (", signif(abs(delta_hhi), 6), " > ", thr_delta_hhi_abs, ")")
)

if (is.finite(delta_slope)) {
  status_ok_warn(
    rule_id = "WARN-DELTA-2 |delta_slope| threshold",
    ok = abs(delta_slope) <= thr_delta_slope_abs,
    detail_ok = paste0("OK (", signif(abs(delta_slope), 6), " <= ", thr_delta_slope_abs, ")"),
    detail_warn = paste0("WARN (", signif(abs(delta_slope), 6), " > ", thr_delta_slope_abs, ")")
  )
} else {
  smoke_warn("WARN-DELTA-2 delta_slope is NA (tail insuficiente em um cenário); ver TableS42b")
}

# ----------------------------
# 5) Cross-check PRIMARY vs SENS including_unknown (hard fail)
# ----------------------------
hhi_primary_s <- get_mv_value(hhi, "HHI_0_1")
hhi_primary <- num_strict(hhi_primary_s, "TableS42 HHI_0_1")
stopifnot(abs(hhi_primary - hhi_incl) < 1e-12)
smoke_ok("INV-3 cross-check TableS42(HHI_0_1) == TableS42b(including_unknown)")

# n_journals + n_papers_in_window (hard fail) + consistência com S41
n_journals_s <- get_mv_value(hhi, "n_journals")
n_journals <- num_strict(n_journals_s, "TableS42 n_journals")
stopifnot(is.finite(n_journals) && n_journals > 10)

n_papers_s <- get_mv_value(hhi, "n_papers_in_window")
n_papers <- num_strict(n_papers_s, "TableS42 n_papers_in_window")
stopifnot(is.finite(n_papers) && n_papers > 0)

# NOVO hard invariant (melhoria): S41 deve estar alinhada com S42
stopifnot(nrow(rank2) == as.integer(n_journals))
stopifnot(sum(rank2$TP) == as.integer(n_papers))

smoke_ok(paste0("INV-4 TableS42 n_journals == nrow(S41) (", format(n_journals, scientific = FALSE), ")"))
smoke_ok(paste0("INV-4b sum(TP in S41) == n_papers_in_window (", format(n_papers, scientific = FALSE), ")"))

# ----------------------------
# 6) Unknown bucket (TableS43): OK/WARN (sem hard fail)
# ----------------------------
u1 <- unk %>% slice_head(n = 1)

n_window <- suppressWarnings(as.numeric(u1$n_papers_in_window[1]))
n_unknown <- suppressWarnings(as.numeric(u1$n_papers_unknown_na_journal[1]))
share_unknown <- suppressWarnings(as.numeric(u1$share_unknown_na_journal[1]))

cat("\n[SMOKE] Unknown bucket diagnostics (TableS43):\n")
cat(" - unknown_bucket_label        :", shQuote(unknown_bucket_label), "\n")
cat(" - n_papers_in_window          :", ifelse(is.finite(n_window), format(n_window, scientific = FALSE), "NA"), "\n")
cat(" - n_papers_unknown_na_journal :", ifelse(is.finite(n_unknown), format(n_unknown, scientific = FALSE), "NA"), "\n")
cat(" - share_unknown_na_journal    :", ifelse(is.finite(share_unknown), format(share_unknown, digits = 12), "NA"), "\n")

# sanity estrutural (hard fail leve)
if (is.finite(n_window) && is.finite(n_unknown)) stopifnot(n_unknown <= n_window)

if (is.finite(share_unknown)) {
  status_ok_warn(
    rule_id = "WARN-UNK-1 share_unknown_na_journal threshold",
    ok = share_unknown <= thr_unknown_share,
    detail_ok = paste0("OK (", signif(share_unknown, 6), " <= ", thr_unknown_share, ")"),
    detail_warn = paste0("WARN (", signif(share_unknown, 6), " > ", thr_unknown_share, ")")
  )
} else {
  smoke_warn("WARN-UNK-1 share_unknown_na_journal is NA/non-finite (cannot evaluate threshold)")
}

if (is.finite(thr_unknown_n)) {
  if (is.finite(n_unknown)) {
    status_ok_warn(
      rule_id = "WARN-UNK-2 n_unknown threshold",
      ok = n_unknown <= thr_unknown_n,
      detail_ok = paste0("OK (", format(n_unknown, scientific = FALSE), " <= ", thr_unknown_n, ")"),
      detail_warn = paste0("WARN (", format(n_unknown, scientific = FALSE), " > ", thr_unknown_n, ")")
    )
  } else {
    smoke_warn("WARN-UNK-2 n_unknown is NA/non-finite (cannot evaluate threshold)")
  }
} else {
  smoke_ok("WARN-UNK-2 n_unknown threshold disabled (journal.unknown_n_warning is NA)")
}

# share consistency (WARN-only)
if (is.finite(n_window) && n_window > 0 && is.finite(n_unknown) && is.finite(share_unknown)) {
  share_calc <- n_unknown / n_window
  diff_share <- abs(share_calc - share_unknown)
  status_ok_warn(
    rule_id = "WARN-UNK-3 share_unknown consistency (n_unknown/n_window)",
    ok = diff_share <= 1e-10,
    detail_ok = paste0("OK (abs diff=", signif(diff_share, 3), ")"),
    detail_warn = paste0("WARN (abs diff=", signif(diff_share, 3), "; verificar TableS43)")
  )
}

# ----------------------------
# 7) Table4 e Table4b invariants (hard fail)
# ----------------------------

# 7a) Table4 deve ser top20 do S41 por rank (comparar linha-a-linha)
rank_top20 <- rank2_ord %>% select(rank, journal, TP, share) %>% slice_head(n = 20)
top20_ord  <- top20 %>%
  transmute(
    rank = as.integer(rank),
    journal = as.character(journal),
    TP = as.integer(TP),
    share = as.numeric(share)
  ) %>% arrange(rank)

stopifnot(nrow(top20_ord) == 20)
stopifnot(identical(rank_top20$rank, top20_ord$rank))
stopifnot(identical(rank_top20$journal, top20_ord$journal))
stopifnot(identical(rank_top20$TP, top20_ord$TP))
stopifnot(all(abs(rank_top20$share - top20_ord$share) < 1e-12))

smoke_ok("INV-5 Table4 == top20 de TableS41 (rank/journal/TP/share)")

# 7b) Table4b: não conter unknown bucket (hard fail)
top20b_ord <- top20b %>%
  transmute(
    rank = as.integer(rank),
    journal = as.character(journal),
    TP = as.integer(TP),
    share = as.numeric(share)
  ) %>% arrange(rank)

has_unknown_in_4b <- any(vapply(top20b_ord$journal, is_unknown_bucket, logical(1), unk_label = unknown_bucket_label))
stopifnot(!has_unknown_in_4b)
smoke_ok(paste0("INV-6 Table4b exclui unknown bucket (label=", shQuote(unknown_bucket_label), ")"))

# 7c) Table4b consistência com S41: para cada journal, TP/share devem bater com S41
rank_lookup <- rank2_ord %>% select(journal, TP, share)

check_4b <- top20b_ord %>%
  left_join(rank_lookup, by = "journal", suffix = c("_4b", "_s41"))

stopifnot(all(!is.na(check_4b$TP_s41)))
stopifnot(all(check_4b$TP_4b == check_4b$TP_s41))
stopifnot(all(abs(check_4b$share_4b - check_4b$share_s41) < 1e-12))

smoke_ok("INV-6b Table4b journals batem TP/share com TableS41")

# Informativo: se unknown aparece como #1 no Table4 (WARN-only)
top1 <- top20_ord %>% arrange(.data$rank) %>% slice_head(n = 1) %>% pull(.data$journal)
if (!is.na(top1) && nzchar(trimws(top1))) {
  status_ok_warn(
    rule_id = "WARN-INFO-1 Unknown bucket is top1 in Table4",
    ok = !is_unknown_bucket(top1, unknown_bucket_label),
    detail_ok = paste0("OK (top1_journal=", top1, ")"),
    detail_warn = paste0("WARN (top1_journal=", top1, "; sensibilidade justificada)")
  )
}

# ----------------------------
# 8) Opcional: TableS43b clusters (WARN-only; não quebra pipeline)
# ----------------------------
if (file.exists(p_s43b)) {
  s43b <- readr::read_csv(p_s43b, show_col_types = FALSE)
  cat("\n[SMOKE] Optional S43b present:", fs::path_rel(p_s43b, start = project_root), "\n")
  cat("[SMOKE] S43b dimensions:", nrow(s43b), "rows x", ncol(s43b), "cols\n")
  
  # schema mínimo esperado (conservador)
  req_s43b <- c("TP_total")
  if (!all(req_s43b %in% names(s43b))) {
    smoke_warn("S43b schema inesperado (faltou TP_total). Ignorando validações de consistência (WARN-only).")
  } else {
    tp_total_sum <- suppressWarnings(sum(as.numeric(s43b$TP_total), na.rm = TRUE))
    if (is.finite(tp_total_sum)) {
      status_ok_warn(
        rule_id = "WARN-S43b-1 sum(TP_total) == n_papers_in_window",
        ok = abs(tp_total_sum - n_papers) < 1e-8,
        detail_ok = paste0("OK (", format(tp_total_sum, scientific = FALSE), " == ", format(n_papers, scientific = FALSE), ")"),
        detail_warn = paste0("WARN (sum TP_total=", format(tp_total_sum, scientific = FALSE),
                             " != n_papers_in_window=", format(n_papers, scientific = FALSE), ")")
      )
    } else {
      smoke_warn("WARN-S43b-1 sum(TP_total) não finito (cannot evaluate)")
    }
  }
} else {
  smoke_warn("Optional S43b não encontrado (ok). Se você estiver usando normalização v1.3.4+, ele deve existir.")
}

# ----------------------------
# 9) Quick previews
# ----------------------------
cat("\n[SMOKE] Top 5 journals by TP (Table4):\n")
print(top20_ord %>% arrange(.data$rank) %>% slice_head(n = 5))

cat("\n[SMOKE] Top 5 journals by TP EXCLUDING unknown bucket (Table4b):\n")
print(top20b_ord %>% arrange(.data$rank) %>% slice_head(n = 5))

cat("\n[SMOKE] PASS ✅\n")
