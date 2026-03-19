###############################################################################
# 07_03_00_detect_keyword_communities_robustness_v1.0.4.R
#
# Scient_Audit — Thematic structure (keywords): community detection + robustness
#
# v1.0.4:
# - IMPROVEMENT (audit-robust): logging does NOT keep an open file connection.
# - IMPROVEMENT (session-robust): proactively closes stale open connections to
#   <project_root>/04_audit/logs/*.log from previous runs (best-effort),
#   and suppresses "closing unused connection" warnings.
# - Keeps v1.0.3 behavior: Leiden wrapper prefers `resolution` when available
#   (igraph 2.1.0+), warning capture into log + checks.
###############################################################################

options(stringsAsFactors = FALSE)
SCRIPT_ID <- "07_03_00_detect_keyword_communities_robustness_v1.0.4"

# ------------------------------- Packages ------------------------------------
required_pkgs <- c("yaml","data.table","dplyr","readr","stringr","stringi",
                   "assertthat","digest","lubridate","igraph")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing packages: ", paste(missing_pkgs, collapse=", "),
       "\nInstall and re-run. Hard fail.")
}
library(yaml); library(data.table); library(dplyr); library(readr)
library(stringr); library(stringi); library(assertthat); library(digest)
library(lubridate); library(igraph)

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
  p("04_audit","logs"),
  p("04_audit","reports"),
  p("04_audit","hashes"),
  p("04_audit","hashes","backups"),
  p("04_audit","session")
)
invisible(lapply(dir_needed, function(d) if (!dir.exists(d)) dir.create(d, recursive=TRUE, showWarnings=FALSE)))

# ------------------------ Close stale audit log connections -------------------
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

# close stale connections from previous runs in SAME session (best-effort)
suppressWarnings({
  n_closed <- close_stale_audit_log_connections(project_root)
})

# no open file connection for logging
if (file.exists(log_path)) file.remove(log_path)

log_msg <- function(...) {
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  msg <- paste0("[", ts, "] ", paste0(..., collapse=""))
  cat(msg, "\n")
  cat(msg, "\n", file=log_path, append=TRUE)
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
  
  walktrap_steps <- as.integer(get_param(params, c("keywords","communities","walktrap_steps"), 4L))
  leiden_resolution <- as.numeric(get_param(params, c("keywords","communities","leiden_resolution"), 1.0))
  leiden_iterations <- as.integer(get_param(params, c("keywords","communities","leiden_iterations"), 2L))
  top_terms_per_cluster <- as.integer(get_param(params, c("keywords","communities","top_terms_per_cluster"), 15L))
  stopifnot(walktrap_steps >= 2, leiden_resolution > 0, leiden_iterations >= 1, top_terms_per_cluster >= 5)
  
  log_msg("Community params: walktrap_steps=", walktrap_steps,
          " | leiden_resolution=", leiden_resolution,
          " | leiden_iterations=", leiden_iterations,
          " | top_terms_per_cluster=", top_terms_per_cluster)
  
  # Leiden availability
  has_cluster_leiden <- exists("cluster_leiden", where = asNamespace("igraph"), inherits = FALSE)
  if (!has_cluster_leiden) {
    stop(paste(
      "Leiden is required by Methods (robustness check) but is not available in this environment.",
      "igraph::cluster_leiden() not found in installed igraph.",
      "",
      "Audit-safe required action:",
      " - Update igraph: install.packages('igraph')",
      "",
      "Hard fail.",
      sep="\n"
    ))
  }
  log_msg("Leiden backend: igraph::cluster_leiden() available = TRUE")
  
  call_cluster_leiden_safe <- function(g, weights, resolution, iterations, seed) {
    fml <- names(formals(igraph::cluster_leiden))
    args <- list(g = g, weights = weights)
    
    if ("resolution" %in% fml) {
      args$resolution <- resolution
    } else if ("resolution_parameter" %in% fml) {
      args$resolution_parameter <- resolution
    } else {
      stop("igraph::cluster_leiden() has no recognized resolution argument. Hard fail.")
    }
    
    if ("n_iterations" %in% fml) {
      args$n_iterations <- iterations
    } else if ("iterations" %in% fml) {
      args$iterations <- iterations
    } else {
      log_msg("INFO: igraph::cluster_leiden() has no iterations argument; using defaults.")
    }
    
    if ("objective_function" %in% fml) {
      args$objective_function <- "modularity"
    } else if ("objective" %in% fml) {
      args$objective <- "modularity"
    } else {
      log_msg("INFO: igraph::cluster_leiden() has no objective argument; using defaults.")
    }
    
    if ("seed" %in% fml) {
      args$seed <- seed
      log_msg("Leiden: passing seed supported by this igraph (seed=", seed, ").")
    } else {
      log_msg("Leiden: 'seed' not supported by this igraph; relying on set.seed(", seed, ").")
    }
    
    do.call(igraph::cluster_leiden, args)
  }
  
  # ------------------------------ Inputs -------------------------------------
  nodes_path <- p("02_intermediate","keyword_cooccurrence_nodes.csv")
  edges_path <- p("02_intermediate","keyword_cooccurrence_edges.csv")
  mat_path   <- p("02_intermediate","keyword_cooccurrence_matrix.rds")  # optional
  
  if (!file.exists(nodes_path)) stop("Missing nodes: ", nodes_path, "\nHard fail.")
  if (!file.exists(edges_path)) stop("Missing edges: ", edges_path, "\nHard fail.")
  if (!file.exists(mat_path))   log_msg("INFO: matrix not found (optional): ", mat_path)
  
  nodes <- fread(nodes_path)
  edges <- fread(edges_path)
  
  need_nodes <- c("term","df_papers","strength")
  if (!all(need_nodes %in% names(nodes))) stop("Nodes missing required cols: ", paste(setdiff(need_nodes, names(nodes)), collapse=", "), "\nHard fail.")
  need_edges <- c("term1","term2","weight")
  if (!all(need_edges %in% names(edges))) stop("Edges missing required cols: ", paste(setdiff(need_edges, names(edges)), collapse=", "), "\nHard fail.")
  
  if (nrow(nodes) < 2) stop("n_nodes < 2. Hard fail.")
  if (nrow(edges) < 1) stop("n_edges < 1. Hard fail.")
  
  edges[, term1 := as.character(term1)]
  edges[, term2 := as.character(term2)]
  edges[, weight := suppressWarnings(as.integer(weight))]
  
  if (anyNA(edges$weight)) stop("Edge weights contain NA after integer coercion. Hard fail.")
  if (any(edges$weight < 1)) stop("Edge weights must be >= 1. Hard fail.")
  if (any(edges$term1 == edges$term2)) stop("Self-loops detected in edges. Hard fail.")
  
  bad_order <- edges$term1 > edges$term2
  if (any(bad_order)) {
    tmp <- edges$term1[bad_order]
    edges$term1[bad_order] <- edges$term2[bad_order]
    edges$term2[bad_order] <- tmp
    log_msg("WARN: edges had non-canonical ordering; normalized term1<term2.")
  }
  edges <- edges[, .(weight = sum(weight)), by=.(term1, term2)]
  setorder(edges, -weight, term1, term2)
  
  nodes[, term := as.character(term)]
  node_set <- nodes$term
  if (anyDuplicated(node_set) > 0) stop("Duplicate terms in nodes file. Hard fail.")
  
  edges <- edges[term1 %in% node_set & term2 %in% node_set]
  if (nrow(edges) < 1) stop("All edges dropped after restricting to node set. Hard fail.")
  
  log_msg("Loaded network: n_nodes=", nrow(nodes), " | n_edges=", nrow(edges), " | total_weight=", sum(edges$weight))
  
  # ------------------------------ igraph -------------------------------------
  g <- graph_from_data_frame(edges, directed = FALSE, vertices = data.frame(name = node_set))
  E(g)$weight <- edges$weight
  if (is.directed(g)) stop("Graph is directed (unexpected). Hard fail.")
  if (any(is.loop(g))) stop("Graph contains loops. Hard fail.")
  if (vcount(g) != nrow(nodes)) stop("Graph vertex count != nodes count. Hard fail.")
  
  # ------------------------------ ARI ----------------------------------------
  adjusted_rand_index <- function(x, y) {
    stopifnot(length(x) == length(y))
    x <- as.integer(as.factor(x))
    y <- as.integer(as.factor(y))
    tab <- table(x, y)
    n <- sum(tab)
    if (n < 2) return(NA_real_)
    comb2 <- function(z) z * (z - 1) / 2
    sum_comb_tab <- sum(comb2(tab))
    sum_comb_rows <- sum(comb2(rowSums(tab)))
    sum_comb_cols <- sum(comb2(colSums(tab)))
    total_pairs <- comb2(n)
    expected <- (sum_comb_rows * sum_comb_cols) / total_pairs
    max_index <- (sum_comb_rows + sum_comb_cols) / 2
    denom <- (max_index - expected)
    if (denom == 0) return(NA_real_)
    (sum_comb_tab - expected) / denom
  }
  
  # ------------------------------ Communities --------------------------------
  louv <- cluster_louvain(g, weights = E(g)$weight)
  mem_louv <- membership(louv)
  Q_louv <- modularity(g, mem_louv, weights = E(g)$weight)
  
  leiden_comm <- call_cluster_leiden_safe(
    g = g, weights = E(g)$weight,
    resolution = leiden_resolution,
    iterations = leiden_iterations,
    seed = seed_value
  )
  mem_leid <- membership(leiden_comm)
  Q_leid <- modularity(g, mem_leid, weights = E(g)$weight)
  
  wt <- cluster_walktrap(g, weights = E(g)$weight, steps = walktrap_steps)
  mem_wt <- membership(wt)
  Q_wt <- modularity(g, mem_wt, weights = E(g)$weight)
  
  check_partition <- function(mem, label) {
    if (length(mem) != vcount(g)) stop(label, ": membership length != n_nodes. Hard fail.")
    if (anyNA(mem)) stop(label, ": membership has NA. Hard fail.")
    k <- length(unique(mem))
    if (k < 2) stop(label, ": n_clusters < 2. Hard fail.")
    k
  }
  k_louv <- check_partition(mem_louv, "Louvain")
  k_leid <- check_partition(mem_leid, "Leiden")
  k_wt   <- check_partition(mem_wt,   "Walktrap")
  
  if (!is.finite(Q_louv) || !is.finite(Q_leid) || !is.finite(Q_wt)) stop("Non-finite modularity detected. Hard fail.")
  
  ari_louv_leid <- adjusted_rand_index(mem_louv, mem_leid)
  ari_louv_wt   <- adjusted_rand_index(mem_louv, mem_wt)
  ari_leid_wt   <- adjusted_rand_index(mem_leid, mem_wt)
  
  if (!is.finite(ari_louv_leid) || !is.finite(ari_louv_wt) || !is.finite(ari_leid_wt)) stop("ARI computation non-finite. Hard fail.")
  if (any(c(ari_louv_leid, ari_louv_wt, ari_leid_wt) < -1 | c(ari_louv_leid, ari_louv_wt, ari_leid_wt) > 1)) stop("ARI out of [-1,1]. Hard fail.")
  
  agreement <- data.table(
    partition_a = c("louvain","louvain","leiden"),
    partition_b = c("leiden","walktrap","walktrap"),
    adjusted_rand_index = c(ari_louv_leid, ari_louv_wt, ari_leid_wt)
  )
  
  # ------------------------------ Outputs ------------------------------------
  nodes_dt <- as.data.table(nodes)
  setkey(nodes_dt, term)
  
  mk_assign <- function(mem, algo_label) {
    out <- data.table(term = names(mem), cluster_id = as.integer(mem))
    out <- merge(out, nodes_dt, by="term", all.x=TRUE)
    if (anyNA(out$df_papers) || anyNA(out$strength)) stop("Node metrics missing after merge for ", algo_label, ". Hard fail.")
    out[, algorithm := algo_label]
    setcolorder(out, c("algorithm","term","cluster_id","df_papers","strength"))
    setorder(out, cluster_id, -df_papers, -strength, term)
    out
  }
  
  assign_louv <- mk_assign(mem_louv, "louvain")
  assign_leid <- mk_assign(mem_leid, "leiden")
  assign_wt   <- mk_assign(mem_wt,   "walktrap")
  
  out_louv <- p("02_intermediate","keyword_clusters_louvain.csv")
  out_leid <- p("02_intermediate","keyword_clusters_leiden.csv")
  out_wt   <- p("02_intermediate","keyword_clusters_walktrap.csv")
  
  fwrite(assign_louv, out_louv)
  fwrite(assign_leid, out_leid)
  fwrite(assign_wt,   out_wt)
  
  log_msg("Wrote: ", out_louv, " | n_terms=", nrow(assign_louv), " | n_clusters=", k_louv, " | Q=", sprintf("%.6f", Q_louv))
  log_msg("Wrote: ", out_leid, " | n_terms=", nrow(assign_leid), " | n_clusters=", k_leid, " | Q=", sprintf("%.6f", Q_leid))
  log_msg("Wrote: ", out_wt,   " | n_terms=", nrow(assign_wt),   " | n_clusters=", k_wt,   " | Q=", sprintf("%.6f", Q_wt))
  
  cluster_size_stats <- function(assign_dt) {
    sz <- assign_dt[, .N, by=cluster_id][order(N)]
    data.table(
      n_clusters = nrow(sz),
      min_cluster_size = min(sz$N),
      median_cluster_size = as.integer(stats::median(sz$N)),
      max_cluster_size = max(sz$N)
    )
  }
  
  sum_louv <- cluster_size_stats(assign_louv)[, algorithm := "louvain"][, modularity_Q := Q_louv]
  sum_leid <- cluster_size_stats(assign_leid)[, algorithm := "leiden"][, modularity_Q := Q_leid]
  sum_wt   <- cluster_size_stats(assign_wt)[, algorithm := "walktrap"][, modularity_Q := Q_wt]
  
  rob_sum <- rbindlist(list(sum_louv, sum_leid, sum_wt), use.names=TRUE, fill=TRUE)
  setcolorder(rob_sum, c("algorithm","n_clusters","modularity_Q","min_cluster_size","median_cluster_size","max_cluster_size"))
  setorder(rob_sum, -modularity_Q, algorithm)
  
  rob_sum_path <- p("02_intermediate","keyword_cluster_robustness_summary.csv")
  fwrite(rob_sum, rob_sum_path)
  
  ari_path <- p("02_intermediate","keyword_partition_agreement_ari.csv")
  fwrite(agreement, ari_path)
  
  log_msg("Wrote: ", rob_sum_path)
  log_msg("Wrote: ", ari_path)
  
  cluster_summary <- function(assign_dt, top_k) {
    top_terms <- assign_dt[, .SD[order(-df_papers, -strength, term)][1:min(top_k, .N)], by=cluster_id]
    top_terms[, top_terms_concat := paste(term, collapse="; "), by=cluster_id]
    top_concat <- unique(top_terms[, .(cluster_id, top_terms_concat)])
    
    sum_dt <- assign_dt[, .(
      n_terms = .N,
      sum_df_papers = sum(df_papers),
      sum_strength = sum(strength)
    ), by=cluster_id][order(-n_terms, -sum_df_papers, cluster_id)]
    
    out <- merge(sum_dt, top_concat, by="cluster_id", all.x=TRUE)
    out[, algorithm := unique(assign_dt$algorithm)]
    setcolorder(out, c("algorithm","cluster_id","n_terms","sum_df_papers","sum_strength","top_terms_concat"))
    out
  }
  
  table6 <- cluster_summary(assign_louv, top_terms_per_cluster)
  table6_path <- p("03_outputs","tables","Table6_cluster_summary_main_louvain.csv")
  fwrite(table6, table6_path)
  
  tops_louv <- assign_louv[, .SD[order(-df_papers, -strength, term)][1:min(top_terms_per_cluster, .N)], by=cluster_id]
  tops_louv[, rank_in_cluster := seq_len(.N), by=cluster_id]
  setcolorder(tops_louv, c("algorithm","cluster_id","rank_in_cluster","term","df_papers","strength"))
  tops_path <- p("03_outputs","tables","TableSxx_top_terms_by_cluster_louvain.csv")
  fwrite(tops_louv, tops_path)
  
  rob_out_path <- p("03_outputs","tables","TableSxx_robustness_louvain_leiden_walktrap.csv")
  fwrite(rob_sum, rob_out_path)
  
  rob_ari_wide <- data.table(
    comparison = c("louvain_vs_leiden","louvain_vs_walktrap","leiden_vs_walktrap"),
    adjusted_rand_index = agreement$adjusted_rand_index
  )
  rob_out2 <- rbindlist(list(
    rob_sum[, .(section="modularity_and_clusters", algorithm, n_clusters, modularity_Q,
                min_cluster_size, median_cluster_size, max_cluster_size)],
    rob_ari_wide[, .(section="partition_agreement_ari",
                     algorithm = comparison, n_clusters = NA_integer_,
                     modularity_Q = adjusted_rand_index,
                     min_cluster_size = NA_integer_, median_cluster_size = NA_integer_, max_cluster_size = NA_integer_)]
  ), use.names=TRUE, fill=TRUE)
  rob_out2_path <- p("03_outputs","tables","TableSxx_robustness_louvain_leiden_walktrap_with_ari.csv")
  fwrite(rob_out2, rob_out2_path)
  
  log_msg("Wrote: ", table6_path)
  log_msg("Wrote: ", tops_path)
  log_msg("Wrote: ", rob_out_path)
  log_msg("Wrote: ", rob_out2_path)
  
  # ------------------------------ Checks report ------------------------------
  slice_warn_block <- if (length(warn_msgs) > 0) c("WARNINGS (captured):", paste0(" - ", warn_msgs)) else c("WARNINGS (captured): <none>")
  
  checks <- c(
    paste0("SCRIPT_ID: ", SCRIPT_ID),
    paste0("PROJECT_ROOT: ", project_root),
    "",
    "INPUTS:",
    " - 02_intermediate/keyword_cooccurrence_nodes.csv",
    " - 02_intermediate/keyword_cooccurrence_edges.csv",
    paste0(" - 02_intermediate/keyword_cooccurrence_matrix.rds present: ", file.exists(mat_path)),
    " - 01_config/params.yml",
    "",
    "PARAMETERS:",
    paste0(" - walktrap_steps: ", walktrap_steps),
    paste0(" - leiden_resolution: ", leiden_resolution),
    paste0(" - leiden_iterations: ", leiden_iterations),
    paste0(" - top_terms_per_cluster: ", top_terms_per_cluster),
    "",
    "PARTITIONS:",
    paste0(" - Louvain: n_clusters=", k_louv, " | Q=", sprintf("%.6f", Q_louv)),
    paste0(" - Leiden:  n_clusters=", k_leid, " | Q=", sprintf("%.6f", Q_leid)),
    paste0(" - Walktrap:n_clusters=", k_wt,   " | Q=", sprintf("%.6f", Q_wt)),
    "",
    "AGREEMENT (ARI):",
    paste0(" - louvain vs leiden: ", sprintf("%.6f", ari_louv_leid)),
    paste0(" - louvain vs walktrap: ", sprintf("%.6f", ari_louv_wt)),
    paste0(" - leiden vs walktrap: ", sprintf("%.6f", ari_leid_wt)),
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
      backup_path <- file.path(dirname(registry_path), "backups", paste0("hashes_sha256_backup_", tsb, ".csv"))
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
        registry_path, show_col_types = FALSE,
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
  files_to_hash <- c(
    params_path, nodes_path, edges_path,
    p("02_intermediate","keyword_clusters_louvain.csv"),
    p("02_intermediate","keyword_clusters_leiden.csv"),
    p("02_intermediate","keyword_clusters_walktrap.csv"),
    p("02_intermediate","keyword_cluster_robustness_summary.csv"),
    p("02_intermediate","keyword_partition_agreement_ari.csv"),
    p("03_outputs","tables","Table6_cluster_summary_main_louvain.csv"),
    p("03_outputs","tables","TableSxx_top_terms_by_cluster_louvain.csv"),
    p("03_outputs","tables","TableSxx_robustness_louvain_leiden_walktrap.csv"),
    p("03_outputs","tables","TableSxx_robustness_louvain_leiden_walktrap_with_ari.csv"),
    log_path, checks_path, sess_path
  )
  
  update_hash_registry(files_to_hash, hash_registry_path)
  log_msg("Updated hashes registry: ", hash_registry_path)
  log_msg("Completed ", SCRIPT_ID)
  
}, warning = warn_hook)
###############################################################################
