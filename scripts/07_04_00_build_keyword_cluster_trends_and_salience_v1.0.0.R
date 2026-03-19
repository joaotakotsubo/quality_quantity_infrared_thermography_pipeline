###############################################################################
# 07_04_00_build_keyword_cluster_trends_and_salience_v1.0.0.R
#
# Scient_Audit — Thematic structure (keywords): cluster prevalence + trends
#
# Purpose (Results-ready):
# - Assign each paper to a dominant keyword-cluster (Louvain as main partition)
# - Produce prevalence + salience tables and time-trend datasets for figures
#
# v1.0.0:
# - audit-robust: logging does NOT keep an open file connection (append-to-file).
# - session-robust: best-effort close stale open connections to
#   <project_root>/04_audit/logs/*.log from previous runs, and suppress
#   "closing unused connection" warnings during cleanup.
# - warning capture: warnings are logged and listed in checks report.
# - hash registry append type-stable + backups (same pattern as 07_02/07_03).
#
# Inputs (02_intermediate):
# - keywords_long_clean.rds (preferred) OR keywords_long_clean.csv
#   required cols: paper_id, keyword_clean, year (year strongly recommended)
# - keyword_clusters_louvain.csv (from 07_03)
#
# Outputs (03_outputs/tables):
# - Table7_cluster_prevalence_main.csv
# - TableSxx_cluster_trends_by_year_primary.csv          (if year available)
# - TableSxx_cluster_trends_by_period_primary.csv        (if year available)
# - TableSxx_cluster_salience_metrics.csv
# - TableSxx_top_terms_within_primary_cluster.csv
#
# Outputs (03_outputs/figures/data):
# - Figure_cluster_trends_primary_by_year.csv            (if year available)
# - Figure_cluster_trends_primary_by_period.csv          (if year available)
#
# Intermediate (02_intermediate):
# - paper_primary_keyword_cluster_louvain.csv
#
# Audit outputs:
# - 04_audit/logs/<SCRIPT_ID>.log
# - 04_audit/reports/<SCRIPT_ID>_checks.txt
# - 04_audit/session/<SCRIPT_ID>_sessionInfo.txt
# - 04_audit/hashes/hashes_sha256.csv (+ backups)
###############################################################################

options(stringsAsFactors = FALSE)
SCRIPT_ID <- "07_04_00_build_keyword_cluster_trends_and_salience_v1.0.0"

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
  p("02_intermediate"),
  p("03_outputs","tables"),
  p("03_outputs","figures","data"),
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
  invisible(NULL) # do not muffle
}

log_msg("Starting ", SCRIPT_ID)
log_msg("Project root: ", project_root)
if (!is.null(n_closed) && is.numeric(n_closed) && n_closed > 0) {
  log_msg("Closed stale audit log connections: n=", as.integer(n_closed))
}

# ------------------------------ Main (with warning capture) -------------------
withCallingHandlers({
  
  # ------------------------------ Params -------------------------------------
  params_path <- p("01_config","params.yml")
  if (!file.exists(params_path)) stop("params.yml not found: ", params_path, "\nHard fail.")
  params <- yaml::read_yaml(params_path)
  
  set_seed_flag <- isTRUE(get_param(params, c("reproducibility","set_seed"), TRUE))
  seed_value <- as.integer(get_param(params, c("reproducibility","seed"), 12345))
  if (set_seed_flag) { set.seed(seed_value); log_msg("Seed set to: ", seed_value) }
  
  analytic_start <- as.integer(get_param(params, c("period","analytic_start"), 1980))
  analytic_end   <- as.integer(get_param(params, c("period","analytic_end"), 2025))
  analytic_start <- as.integer(get_param(params, c("main_period_start"), analytic_start))
  analytic_end   <- as.integer(get_param(params, c("main_period_end"), analytic_end))
  
  top_terms_per_cluster <- as.integer(get_param(params, c("keywords","communities","top_terms_per_cluster"), 15L))
  # Assignment guardrails (safe defaults)
  min_cluster_coverage <- as.numeric(get_param(params, c("keywords","clusters","min_cluster_coverage"), 0.20))
  stopifnot(top_terms_per_cluster >= 5, min_cluster_coverage >= 0, min_cluster_coverage <= 1)
  
  # Trend binning: "year" or "decade" or "custom_width"
  trend_bin <- as.character(get_param(params, c("keywords","clusters","trend_bin"), "year"))
  custom_width <- as.integer(get_param(params, c("keywords","clusters","trend_bin_width"), 5L))
  if (!trend_bin %in% c("year","decade","custom_width")) {
    log_msg("WARN: keywords:clusters:trend_bin invalid; defaulting to 'year'")
    trend_bin <- "year"
  }
  if (custom_width < 1) custom_width <- 5L
  
  log_msg("Params: analytic_start=", analytic_start, " | analytic_end=", analytic_end)
  log_msg("Params: top_terms_per_cluster=", top_terms_per_cluster,
          " | min_cluster_coverage=", sprintf("%.3f", min_cluster_coverage),
          " | trend_bin=", trend_bin,
          if (trend_bin=="custom_width") paste0(" (width=", custom_width, ")") else "")
  
  # ------------------------------ Inputs -------------------------------------
  kw_clean_rds <- p("02_intermediate","keywords_long_clean.rds")
  kw_clean_csv <- p("02_intermediate","keywords_long_clean.csv")
  
  if (file.exists(kw_clean_rds)) {
    log_msg("Reading: ", kw_clean_rds)
    kw <- as.data.table(readRDS(kw_clean_rds))
    kw_in <- kw_clean_rds
  } else if (file.exists(kw_clean_csv)) {
    log_msg("WARN: keywords_long_clean.rds missing; falling back to CSV: ", kw_clean_csv)
    kw <- fread(kw_clean_csv)
    kw_in <- kw_clean_csv
  } else {
    stop("Missing keywords_long_clean input (.rds or .csv) in 02_intermediate/. Hard fail.")
  }
  
  clusters_path <- p("02_intermediate","keyword_clusters_louvain.csv")
  if (!file.exists(clusters_path)) stop("Missing clusters file: ", clusters_path, "\nHard fail.")
  cl <- fread(clusters_path)
  
  # ------------------------------ Validate schema ----------------------------
  need_kw <- c("paper_id","keyword_clean")
  if (!all(need_kw %in% names(kw))) {
    stop("keywords_long_clean missing required columns: ",
         paste(setdiff(need_kw, names(kw)), collapse=", "),
         "\nHard fail.")
  }
  has_year <- "year" %in% names(kw)
  if (!has_year) {
    log_msg("WARN: 'year' column not found in keywords_long_clean; trend tables will NOT be produced.")
  }
  
  # clusters file columns (from 07_03 outputs)
  # Expect either [term, cluster_id, ...] or also algorithm column
  if (!("term" %in% names(cl))) stop("keyword_clusters_louvain.csv missing 'term' column. Hard fail.")
  if (!("cluster_id" %in% names(cl))) stop("keyword_clusters_louvain.csv missing 'cluster_id' column. Hard fail.")
  if ("algorithm" %in% names(cl)) {
    # keep louvain only (defensive)
    cl <- cl[tolower(algorithm) == "louvain"]
    if (nrow(cl) == 0) stop("No rows with algorithm=='louvain' in clusters file. Hard fail.")
  }
  cl <- cl[, .(term = as.character(term), cluster_id = as.integer(cluster_id))]
  if (anyNA(cl$cluster_id)) stop("cluster_id has NA after coercion. Hard fail.")
  if (anyDuplicated(cl$term) > 0) stop("Duplicate terms in clusters mapping. Hard fail.")
  
  # ------------------------------ Clean + filter keywords ---------------------
  kw <- kw[, .(
    paper_id = as.character(paper_id),
    year = if (has_year) suppressWarnings(as.integer(year)) else NA_integer_,
    keyword_clean = as.character(keyword_clean)
  )]
  kw <- kw[!is.na(paper_id) & nzchar(paper_id)]
  kw <- kw[!is.na(keyword_clean) & nzchar(keyword_clean)]
  kw <- unique(kw, by = c("paper_id","year","keyword_clean"))
  
  n_rows_in <- nrow(kw)
  n_docs_in <- uniqueN(kw$paper_id)
  log_msg("Loaded keywords_long_clean: n_rows=", n_rows_in, " | n_docs=", n_docs_in)
  
  if (has_year) {
    before <- uniqueN(kw$paper_id)
    kw <- kw[!is.na(year) & year >= analytic_start & year <= analytic_end]
    after <- uniqueN(kw$paper_id)
    log_msg("Filtered to analytic period [", analytic_start, "-", analytic_end, "]: docs ", before, " -> ", after)
    if (nrow(kw) == 0) stop("After period filtering, keywords table is empty. Hard fail.")
  }
  
  # Join cluster mapping (only clustered terms)
  setkey(cl, term)
  kw[, term := keyword_clean]
  kw_cl <- merge(kw, cl, by="term", all.x=FALSE, all.y=FALSE)  # drops unclustered terms
  if (nrow(kw_cl) == 0) stop("No keywords matched cluster terms; kw_cl empty. Hard fail.")
  
  # Coverage per paper: how many keywords in the paper are cluster-mapped
  kw_totals <- kw[, .(total_keywords = uniqueN(keyword_clean)), by=.(paper_id, year)]
  kw_cov <- kw_cl[, .(clustered_keywords = .N), by=.(paper_id, year)]
  cov <- merge(kw_totals, kw_cov, by=c("paper_id","year"), all.x=TRUE)
  cov[is.na(clustered_keywords), clustered_keywords := 0L]
  cov[, coverage := ifelse(total_keywords > 0, clustered_keywords / total_keywords, 0)]
  cov[, coverage := as.numeric(coverage)]
  
  # Enforce minimal coverage for making a primary assignment
  # (papers below threshold can still contribute to "any cluster" prevalence if desired,
  #  but we mark primary as NA / mixed)
  log_msg("Coverage stats: median=", sprintf("%.3f", median(cov$coverage)),
          " | p10=", sprintf("%.3f", as.numeric(quantile(cov$coverage, 0.10, names=FALSE))),
          " | p90=", sprintf("%.3f", as.numeric(quantile(cov$coverage, 0.90, names=FALSE))),
          " | min=", sprintf("%.3f", min(cov$coverage)),
          " | max=", sprintf("%.3f", max(cov$coverage)))
  
  # ------------------------------ Paper -> primary cluster --------------------
  # Count clustered keyword hits by (paper, cluster)
  paper_cluster_counts <- kw_cl[, .(cluster_hits = .N), by=.(paper_id, year, cluster_id)]
  setorder(paper_cluster_counts, paper_id, year, -cluster_hits, cluster_id)
  
  # Determine max per paper and ties
  max_hits <- paper_cluster_counts[, .(max_hits = max(cluster_hits)), by=.(paper_id, year)]
  pc2 <- merge(paper_cluster_counts, max_hits, by=c("paper_id","year"))
  pc2[, is_max := (cluster_hits == max_hits)]
  ties <- pc2[is_max == TRUE, .N, by=.(paper_id, year)]
  setnames(ties, "N", "n_tied_max")
  
  primary <- pc2[is_max == TRUE]
  # if tied >1, mark as mixed
  primary <- merge(primary, ties, by=c("paper_id","year"), all.x=TRUE)
  primary[n_tied_max > 1, cluster_id := NA_integer_]
  
  # attach coverage + totals
  primary <- merge(primary, cov, by=c("paper_id","year"), all.x=TRUE)
  primary[, eligible_primary := (coverage >= min_cluster_coverage)]
  primary[eligible_primary == FALSE, cluster_id := NA_integer_]
  
  # Keep one row per paper (if tie -> could be multiple rows; after NA, keep first)
  setorder(primary, paper_id, year, cluster_id)
  primary_one <- primary[, .SD[1], by=.(paper_id, year)]
  primary_one[, primary_cluster_id := cluster_id]
  primary_one[, primary_cluster_hits := max_hits]
  primary_one[, mixed_or_unassigned :=
                is.na(primary_cluster_id) | !eligible_primary | (n_tied_max > 1)]
  
  # Add a human-readable label
  primary_one[, primary_cluster_label :=
                fifelse(mixed_or_unassigned, "mixed_or_unassigned",
                        paste0("cluster_", primary_cluster_id))]
  
  # Output intermediate per-paper assignments
  out_paper_assign <- p("02_intermediate","paper_primary_keyword_cluster_louvain.csv")
  out_paper_dt <- primary_one[, .(
    paper_id,
    year,
    primary_cluster_id,
    primary_cluster_label,
    primary_cluster_hits,
    total_keywords,
    clustered_keywords,
    coverage,
    eligible_primary,
    n_tied_max,
    mixed_or_unassigned
  )]
  fwrite(out_paper_dt, out_paper_assign)
  log_msg("Wrote: ", out_paper_assign, " | n_papers=", nrow(out_paper_dt),
          " | unassigned_or_mixed=", sum(out_paper_dt$mixed_or_unassigned))
  
  # ------------------------------ Cluster prevalence --------------------------
  # Primary prevalence: count papers with primary assignment
  papers_primary <- out_paper_dt[!is.na(primary_cluster_id) & eligible_primary == TRUE]
  n_papers_total <- nrow(out_paper_dt)
  n_papers_primary_total <- nrow(papers_primary)
  
  prev_primary <- papers_primary[, .(n_papers_primary = .N), by=primary_cluster_id]
  prev_primary[, share_papers_primary := n_papers_primary / n_papers_total]
  
  # Any-cluster prevalence: paper counted for a cluster if it has >=1 clustered keyword hit in that cluster
  any_prev <- unique(paper_cluster_counts[, .(paper_id, year, cluster_id)])
  any_prev <- any_prev[, .(n_papers_any = uniqueN(paper_id)), by=cluster_id]
  any_prev[, share_papers_any := n_papers_any / n_papers_total]
  
  # Salience by keyword hits (clustered keyword hits)
  sal <- paper_cluster_counts[, .(sum_cluster_hits = sum(cluster_hits)), by=cluster_id]
  sal[, share_cluster_hits := sum_cluster_hits / sum(sal$sum_cluster_hits)]
  
  # Merge to one table
  table_prev <- merge(prev_primary, any_prev, by.x="primary_cluster_id", by.y="cluster_id", all=TRUE)
  setnames(table_prev, "primary_cluster_id", "cluster_id")
  table_prev <- merge(table_prev, sal, by="cluster_id", all=TRUE)
  table_prev[is.na(n_papers_primary), n_papers_primary := 0L]
  table_prev[is.na(share_papers_primary), share_papers_primary := 0]
  table_prev[is.na(n_papers_any), n_papers_any := 0L]
  table_prev[is.na(share_papers_any), share_papers_any := 0]
  table_prev[is.na(sum_cluster_hits), sum_cluster_hits := 0L]
  table_prev[is.na(share_cluster_hits), share_cluster_hits := 0]
  
  # ------------------------------ Top terms within primary clusters -----------
  # Use only papers with eligible primary assignment, then compute term paper-frequency within that subset.
  # Join back kw_cl to know which terms appear in those papers.
  eligible_papers <- papers_primary[, .(paper_id, year, primary_cluster_id)]
  setkey(eligible_papers, paper_id, year)
  kw_cl2 <- merge(kw_cl, eligible_papers, by=c("paper_id","year"), all=FALSE)
  
  # term paper-frequency by (primary_cluster_id, term)
  term_df_in_primary <- kw_cl2[, .(df_papers_in_primary = uniqueN(paper_id)),
                               by=.(primary_cluster_id, term)]
  setorder(term_df_in_primary, primary_cluster_id, -df_papers_in_primary, term)
  
  top_terms <- term_df_in_primary[, .SD[1:min(top_terms_per_cluster, .N)], by=primary_cluster_id]
  top_terms[, rank_in_cluster := seq_len(.N), by=primary_cluster_id]
  setcolorder(top_terms, c("primary_cluster_id","rank_in_cluster","term","df_papers_in_primary"))
  
  # concat for main prevalence table
  top_concat <- top_terms[, .(top_terms_concat = paste(term, collapse="; ")), by=primary_cluster_id]
  setnames(top_concat, "primary_cluster_id", "cluster_id")
  
  table_prev <- merge(table_prev, top_concat, by="cluster_id", all.x=TRUE)
  table_prev[is.na(top_terms_concat), top_terms_concat := ""]
  setorder(table_prev, -n_papers_primary, -n_papers_any, -sum_cluster_hits, cluster_id)
  
  # Output Results tables
  out_table7 <- p("03_outputs","tables","Table7_cluster_prevalence_main.csv")
  fwrite(table_prev[, .(
    cluster_id,
    n_papers_primary,
    share_papers_primary,
    n_papers_any,
    share_papers_any,
    sum_cluster_hits,
    share_cluster_hits,
    top_terms_concat
  )], out_table7)
  log_msg("Wrote: ", out_table7)
  
  out_salience <- p("03_outputs","tables","TableSxx_cluster_salience_metrics.csv")
  fwrite(table_prev[, .(
    cluster_id,
    n_papers_primary,
    share_papers_primary,
    n_papers_any,
    share_papers_any,
    sum_cluster_hits,
    share_cluster_hits
  )], out_salience)
  log_msg("Wrote: ", out_salience)
  
  out_top_terms <- p("03_outputs","tables","TableSxx_top_terms_within_primary_cluster.csv")
  fwrite(top_terms, out_top_terms)
  log_msg("Wrote: ", out_top_terms)
  
  # ------------------------------ Trends (if year available) ------------------
  if (has_year) {
    
    # primary trends by year
    by_year <- papers_primary[, .(n_papers_primary = .N),
                              by=.(year, cluster_id = primary_cluster_id)]
    all_years <- sort(unique(out_paper_dt$year))
    # share relative to all papers in that year (not only eligible primary)
    denom_year <- out_paper_dt[, .(n_papers_year = .N), by=year]
    by_year <- merge(by_year, denom_year, by="year", all.x=TRUE)
    by_year[, share_papers_primary := n_papers_primary / n_papers_year]
    setorder(by_year, year, -n_papers_primary, cluster_id)
    
    out_tr_year <- p("03_outputs","tables","TableSxx_cluster_trends_by_year_primary.csv")
    fwrite(by_year[, .(year, cluster_id, n_papers_primary, share_papers_primary, n_papers_year)], out_tr_year)
    log_msg("Wrote: ", out_tr_year)
    
    fig_year <- p("03_outputs","figures","data","Figure_cluster_trends_primary_by_year.csv")
    fwrite(by_year[, .(year, cluster_id, share_papers_primary)], fig_year)
    log_msg("Wrote: ", fig_year)
    
    # period binning helper
    bin_period <- function(y, mode, width) {
      y <- as.integer(y)
      if (mode == "year") {
        return(as.character(y))
      }
      if (mode == "decade") {
        start <- (y %/% 10L) * 10L
        end <- start + 9L
        return(paste0(start, "-", end))
      }
      # custom width
      start <- (y %/% width) * width
      end <- start + (width - 1L)
      return(paste0(start, "-", end))
    }
    
    out_paper_dt[, period_bin := bin_period(year, trend_bin, custom_width)]
    papers_primary2 <- merge(
      out_paper_dt[!is.na(primary_cluster_id) & eligible_primary == TRUE,
                   .(paper_id, year, period_bin, cluster_id = primary_cluster_id)],
      unique(out_paper_dt[, .(paper_id, year, period_bin)]),
      by=c("paper_id","year","period_bin"),
      all=FALSE
    )
    
    by_period <- papers_primary2[, .(n_papers_primary = uniqueN(paper_id)),
                                 by=.(period_bin, cluster_id)]
    denom_period <- out_paper_dt[, .(n_papers_period = uniqueN(paper_id)), by=period_bin]
    by_period <- merge(by_period, denom_period, by="period_bin", all.x=TRUE)
    by_period[, share_papers_primary := n_papers_primary / n_papers_period]
    setorder(by_period, period_bin, -n_papers_primary, cluster_id)
    
    out_tr_period <- p("03_outputs","tables","TableSxx_cluster_trends_by_period_primary.csv")
    fwrite(by_period[, .(period_bin, cluster_id, n_papers_primary, share_papers_primary, n_papers_period)], out_tr_period)
    log_msg("Wrote: ", out_tr_period)
    
    fig_period <- p("03_outputs","figures","data","Figure_cluster_trends_primary_by_period.csv")
    fwrite(by_period[, .(period_bin, cluster_id, share_papers_primary)], fig_period)
    log_msg("Wrote: ", fig_period)
  }
  
  # ------------------------------ Checks report ------------------------------
  n_unassigned <- sum(out_paper_dt$mixed_or_unassigned)
  share_unassigned <- n_unassigned / nrow(out_paper_dt)
  
  top5 <- table_prev[1:min(5, .N)]
  slice_warn_block <- if (length(warn_msgs) > 0) c("WARNINGS (captured):", paste0(" - ", warn_msgs)) else c("WARNINGS (captured): <none>")
  
  checks <- c(
    paste0("SCRIPT_ID: ", SCRIPT_ID),
    paste0("PROJECT_ROOT: ", project_root),
    "",
    "INPUTS:",
    paste0(" - keywords_long_clean: ", kw_in),
    " - 02_intermediate/keyword_clusters_louvain.csv",
    " - 01_config/params.yml",
    "",
    "PARAMETERS:",
    paste0(" - analytic_start: ", analytic_start),
    paste0(" - analytic_end: ", analytic_end),
    paste0(" - top_terms_per_cluster: ", top_terms_per_cluster),
    paste0(" - min_cluster_coverage: ", sprintf("%.3f", min_cluster_coverage)),
    paste0(" - year_available_in_kw: ", has_year),
    "",
    "COUNTS:",
    paste0(" - n_papers_total: ", n_papers_total),
    paste0(" - n_papers_primary_assigned (eligible): ", n_papers_primary_total),
    paste0(" - n_papers_mixed_or_unassigned: ", n_unassigned, " (", sprintf("%.2f%%", 100*share_unassigned), ")"),
    "",
    "TOP 5 CLUSTERS (by n_papers_primary):",
    paste(capture.output(print(as.data.frame(top5[, .(
      cluster_id, n_papers_primary, share_papers_primary, n_papers_any, sum_cluster_hits
    )]), row.names=FALSE)), collapse="\n"),
    "",
    "OUTPUTS (key):",
    " - 02_intermediate/paper_primary_keyword_cluster_louvain.csv",
    " - 03_outputs/tables/Table7_cluster_prevalence_main.csv",
    " - 03_outputs/tables/TableSxx_cluster_salience_metrics.csv",
    " - 03_outputs/tables/TableSxx_top_terms_within_primary_cluster.csv",
    paste0(" - Trends written: ", has_year),
    "",
    slice_warn_block,
    "",
    "HARD CHECKS: OK"
  )
  write_checks(checks)
  writeLines(capture.output(sessionInfo()), con=sess_path, useBytes=TRUE)
  
  # ------------------------------ Hash registry ------------------------------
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
        registry_path,
        show_col_types = FALSE,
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
  
  # Collect outputs written (some may not exist if year missing)
  out_files <- c(
    params_path,
    kw_in,
    clusters_path,
    p("02_intermediate","paper_primary_keyword_cluster_louvain.csv"),
    p("03_outputs","tables","Table7_cluster_prevalence_main.csv"),
    p("03_outputs","tables","TableSxx_cluster_salience_metrics.csv"),
    p("03_outputs","tables","TableSxx_top_terms_within_primary_cluster.csv"),
    p("03_outputs","tables","TableSxx_cluster_trends_by_year_primary.csv"),
    p("03_outputs","tables","TableSxx_cluster_trends_by_period_primary.csv"),
    p("03_outputs","figures","data","Figure_cluster_trends_primary_by_year.csv"),
    p("03_outputs","figures","data","Figure_cluster_trends_primary_by_period.csv"),
    log_path, checks_path, sess_path
  )
  
  update_hash_registry(out_files, hash_registry_path)
  log_msg("Updated hashes registry: ", hash_registry_path)
  
  log_msg("Completed ", SCRIPT_ID)
  
}, warning = warn_hook)
###############################################################################
