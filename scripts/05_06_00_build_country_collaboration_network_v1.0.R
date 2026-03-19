############################################################
# 05_06_00_build_country_collaboration_network_v1.1.1.R
#
# Fix v1.1 (mantido):
#   - assortativity_TP e assortativity_MNCS calculadas no subgrafo
#     induzido por complete cases (atributos finitos).
#   - adiciona n_nodes_used e n_edges_used para cada assortativity
#     em TableS39_network_global_metrics.csv
#
# FIX v1.1.1 (NOVO):
#   - update_hashes() compatível com ledger antigo (filepath_relativo) e novo (file)
#   - leitura robusta (todas colunas como character) para evitar conflitos de tipos
#   - preserva colunas extras do hashes_sha256.csv (não sobrescreve/não apaga)
#   - verificação forte usa coluna "file" mesmo se ledger antigo só tiver filepath_relativo
############################################################

options(stringsAsFactors = FALSE)

# ----------------------------
# 0) Dependências (respeita SCIENT_AUDIT_NO_INSTALL=1)
# ----------------------------
install_if_missing <- function(pkgs) {
  no_install <- Sys.getenv("SCIENT_AUDIT_NO_INSTALL", unset = "0") == "1"
  missing <- pkgs[!vapply(pkgs, requireNamespace, FUN.VALUE = logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    if (no_install) stop("Pacotes ausentes e SCIENT_AUDIT_NO_INSTALL=1: ", paste(missing, collapse=", "), call.=FALSE)
    install.packages(missing, dependencies = TRUE)
  }
}
install_if_missing(c("fs","yaml","readr","digest","dplyr","stringr","tibble","igraph","ggplot2","ggraph","ggrepel"))
library(fs); library(yaml); library(readr); library(digest)
library(dplyr); library(stringr); library(tibble)
library(igraph); library(ggplot2); library(ggraph); library(ggrepel)

# ----------------------------
# 1) Projeto + paths
# ----------------------------
project_root <- Sys.getenv("SCIENT_AUDIT_PROJECT_ROOT", unset = getwd())

paths <- list(
  params_yml = file.path(project_root, "01_config", "params.yml"),
  in_long    = file.path(project_root, "02_intermediate", "paper_country_long.csv"),
  in_nodes   = file.path(project_root, "02_intermediate", "TableS25_country_impact_full.csv"),
  
  out_tables_dir = file.path(project_root, "03_outputs", "tables"),
  out_figs_dir   = file.path(project_root, "03_outputs", "figures"),
  
  out_table3 = file.path(project_root, "03_outputs", "tables", "Table3_country_collaboration_metrics.csv"),
  out_edges  = file.path(project_root, "03_outputs", "tables", "TableS37_country_collaboration_edges_full.csv"),
  out_intl   = file.path(project_root, "03_outputs", "tables", "TableS38_country_international_collaboration.csv"),
  out_global = file.path(project_root, "03_outputs", "tables", "TableS39_network_global_metrics.csv"),
  out_join   = file.path(project_root, "03_outputs", "tables", "TableS40_network_node_attribute_join_diagnostics.csv"),
  
  fig5 = file.path(project_root, "03_outputs", "figures", "Figure5_country_collaboration_core_network.png"),
  cap5 = file.path(project_root, "03_outputs", "figures", "Figure5_country_collaboration_core_network_caption.txt"),
  
  audit_logs    = file.path(project_root, "04_audit", "logs"),
  audit_reports = file.path(project_root, "04_audit", "reports"),
  audit_hashes  = file.path(project_root, "04_audit", "hashes"),
  hashes_file   = file.path(project_root, "04_audit", "hashes", "hashes_sha256.csv"),
  
  log_file    = file.path(project_root, "04_audit", "logs", "05_06_00_build_country_collaboration_network_v1.1.1.log"),
  checks_file = file.path(project_root, "04_audit", "reports", "05_06_00_build_country_collaboration_network_v1.1.1_checks.txt")
)

ensure_dir <- function(p) if (!fs::dir_exists(p)) fs::dir_create(p, recurse = TRUE)
ensure_dir(paths$out_tables_dir); ensure_dir(paths$out_figs_dir)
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
  hdr <- c("", paste0("==== ", title, " ===="),
           paste0("Timestamp: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
           paste0("RunID: ", run_id))
  cat(paste0(hdr, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
  cat(paste0(lines, collapse = "\n"), "\n", file = paths$checks_file, append = TRUE)
}

sha256_file <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

# ----------------------------
# Hash ledger compat (antigo e novo)  <-- FIX v1.1.1
# ----------------------------
normalize_rel <- function(files, project_root) {
  files <- unique(files[file.exists(files)])
  if (length(files) == 0) return(character(0))
  files_abs <- normalizePath(files, winslash = "/", mustWork = TRUE)
  root_abs  <- normalizePath(project_root, winslash = "/", mustWork = TRUE)
  rel <- fs::path_rel(files_abs, start = root_abs)
  gsub("\\\\", "/", rel)
}

read_hash_ledger <- function(hash_csv) {
  if (!file.exists(hash_csv)) return(NULL)
  readr::read_csv(
    hash_csv,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
}

coerce_ledger_to_min_schema <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(df)
  
  # compat: filepath_relativo -> file
  if (!("file" %in% names(df)) && ("filepath_relativo" %in% names(df))) {
    df$file <- df$filepath_relativo
  }
  if (!("file" %in% names(df))) df$file <- NA_character_
  if (!("sha256" %in% names(df))) df$sha256 <- NA_character_
  
  if (!("computed_at" %in% names(df))) {
    if ("mtime" %in% names(df)) df$computed_at <- df$mtime else df$computed_at <- NA_character_
  }
  
  df$file <- gsub("\\\\", "/", as.character(df$file))
  df$sha256 <- as.character(df$sha256)
  df$computed_at <- as.character(df$computed_at)
  df
}

update_hashes <- function(files, hash_csv, project_root, script_id, run_id) {
  files <- unique(files[file.exists(files)])
  if (length(files) == 0) stop_logged("update_hashes: nenhum arquivo existente para hashear.")
  
  abs <- normalizePath(files, winslash = "/", mustWork = TRUE)
  rel <- normalize_rel(files, project_root)
  info <- fs::file_info(abs)
  
  # df_new inclui compat (filepath_relativo) + colunas úteis (mantidas como character)
  df_new <- tibble::tibble(
    file = as.character(rel),
    filepath_relativo = as.character(rel),
    sha256 = vapply(abs, sha256_file, character(1)),
    bytes = as.character(info$size),
    mtime = as.character(info$modification_time),
    computed_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    script = as.character(script_id),
    run_id = as.character(run_id)
  ) %>% arrange(file)
  
  df_old_raw <- read_hash_ledger(hash_csv)
  if (is.null(df_old_raw) || nrow(df_old_raw) == 0) {
    readr::write_csv(df_new, hash_csv)
    assert_true(file.exists(hash_csv), "Falha ao criar hashes_sha256.csv.")
    return(invisible(df_new))
  }
  
  # alinhar colunas sem usar all_of(across) em colunas inexistentes
  extra_in_old <- setdiff(names(df_old_raw), names(df_new))
  if (length(extra_in_old) > 0) {
    for (cn in extra_in_old) df_new[[cn]] <- NA_character_
  }
  extra_in_new <- setdiff(names(df_new), names(df_old_raw))
  df_old_ext <- df_old_raw
  if (length(extra_in_new) > 0) {
    for (cn in extra_in_new) df_old_ext[[cn]] <- NA_character_
  }
  
  # garantir coluna file no old (se só tinha filepath_relativo)
  if (!("file" %in% names(df_old_ext)) && ("filepath_relativo" %in% names(df_old_ext))) {
    df_old_ext$file <- df_old_ext$filepath_relativo
  }
  df_old_ext$file <- gsub("\\\\", "/", as.character(df_old_ext$file))
  
  # tudo como character
  df_old_ext <- df_old_ext %>% mutate(across(everything(), as.character))
  df_new     <- df_new     %>% mutate(across(everything(), as.character))
  
  # remove antigos dos mesmos files e adiciona novos
  df_out <- df_old_ext %>%
    filter(!(file %in% df_new$file)) %>%
    bind_rows(df_new) %>%
    arrange(file, computed_at)
  
  # manter último registro por file
  df_out <- df_out[!duplicated(df_out$file, fromLast = TRUE), ]
  
  readr::write_csv(df_out, hash_csv)
  assert_true(file.exists(hash_csv), "Falha ao atualizar hashes_sha256.csv.")
  invisible(df_out)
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
# 2) Validar inputs + params
# ----------------------------
script_id <- "05_06_00_build_country_collaboration_network_v1.1.1"
log_msg("Script: ", script_id)
log_msg("Project root: ", project_root)

assert_true(file.exists(paths$params_yml), paste0("params.yml não encontrado: ", paths$params_yml))
assert_true(file.exists(paths$in_long), paste0("paper_country_long.csv não encontrado: ", paths$in_long))
assert_true(file.exists(paths$in_nodes), paste0("TableS25_country_impact_full.csv não encontrado: ", paths$in_nodes))

params <- yaml::read_yaml(paths$params_yml)

edge_min_weight <- as.numeric(get_param(params, "collaboration.edge_min_weight", default = 1))
core_edge_quantile <- as.numeric(get_param(params, "collaboration.core_edge_quantile", default = 0.95))
core_min_edges <- as.integer(get_param(params, "collaboration.core_min_edges", default = 200))
core_max_edges <- as.integer(get_param(params, "collaboration.core_max_edges", default = 500))
betw_weight_mode <- as.character(get_param(params, "collaboration.betweenness_weight_mode", default = "inverse"))

assert_true(is.finite(edge_min_weight) && edge_min_weight >= 1, "collaboration.edge_min_weight inválido (>=1).")
assert_true(is.finite(core_edge_quantile) && core_edge_quantile > 0 && core_edge_quantile < 1, "collaboration.core_edge_quantile inválido (0<q<1).")
assert_true(is.finite(core_min_edges) && core_min_edges >= 50, "collaboration.core_min_edges inválido (>=50).")
assert_true(is.finite(core_max_edges) && core_max_edges >= core_min_edges, "collaboration.core_max_edges inválido (>= core_min_edges).")
assert_true(betw_weight_mode %in% c("inverse","none"), "collaboration.betweenness_weight_mode inválido (inverse|none).")

write_report_section("INPUTS", c(
  paste0("paper_country_long: ", fs::path_rel(paths$in_long, start = project_root)),
  paste0("node attributes (TableS25): ", fs::path_rel(paths$in_nodes, start = project_root)),
  paste0("edge_min_weight: ", edge_min_weight),
  paste0("core_edge_quantile: ", core_edge_quantile),
  paste0("core_min_edges: ", core_min_edges),
  paste0("core_max_edges: ", core_max_edges),
  paste0("betweenness_weight_mode: ", betw_weight_mode)
))

# ----------------------------
# 3) Carregar LONG e schema checks
# ----------------------------
L <- readr::read_csv(paths$in_long, show_col_types = FALSE)
need_long <- c("paper_id","country","n_countries_doc","weight_full","weight_fractional","flag_international")
miss_long <- setdiff(need_long, names(L))
assert_true(length(miss_long) == 0,
            paste0("paper_country_long.csv faltando colunas: ", paste(miss_long, collapse=", ")))

L <- L %>%
  transmute(
    paper_id = as.character(paper_id),
    country  = str_squish(as.character(country)),
    n_countries_doc = as.integer(n_countries_doc),
    weight_full = as.numeric(weight_full),
    weight_fractional = as.numeric(weight_fractional),
    flag_international = as.logical(flag_international)
  ) %>%
  filter(!is.na(paper_id) & nzchar(paper_id) & !is.na(country) & nzchar(country))

assert_true(all(L$weight_full == 1), "Falha: weight_full != 1 detectado.")
assert_true(all(L$weight_fractional > 0), "Falha: weight_fractional <= 0 detectado.")
assert_true(!anyDuplicated(paste(L$paper_id, L$country, sep="||")), "Falha: duplicatas paper_id×country no LONG.")

# ----------------------------
# 4) Colaboração internacional por país
# ----------------------------
tp_by_country <- L %>%
  group_by(country) %>%
  summarise(TP_country_full = sum(weight_full), .groups="drop")

intl_by_country <- L %>%
  filter(flag_international %in% TRUE) %>%
  group_by(country) %>%
  summarise(TP_intl_full = sum(weight_full), .groups="drop")

intl_country <- tp_by_country %>%
  left_join(intl_by_country, by="country") %>%
  mutate(
    TP_intl_full = ifelse(is.na(TP_intl_full), 0, TP_intl_full),
    share_intl_full_recomputed = ifelse(TP_country_full > 0, TP_intl_full / TP_country_full, NA_real_)
  ) %>%
  arrange(desc(TP_country_full), country)

readr::write_csv(intl_country, paths$out_intl)

# ----------------------------
# 5) Edgelist país–país (full edge counting)
# ----------------------------
papers_intl <- L %>%
  filter(flag_international %in% TRUE) %>%
  select(paper_id, country) %>%
  distinct()

country_sets <- papers_intl %>%
  group_by(paper_id) %>%
  summarise(countries = list(sort(unique(country))), .groups="drop")

make_pairs <- function(vec) {
  k <- length(vec)
  if (k < 2) return(tibble::tibble(country_i=character(0), country_j=character(0)))
  idx <- utils::combn(vec, 2, simplify = TRUE)
  tibble::tibble(country_i = idx[1,], country_j = idx[2,])
}

edges <- country_sets %>%
  mutate(pairs = lapply(countries, make_pairs)) %>%
  select(paper_id, pairs) %>%
  tidyr::unnest(pairs)

edges_w <- edges %>%
  group_by(country_i, country_j) %>%
  summarise(w = n_distinct(paper_id), .groups="drop") %>%
  filter(w >= edge_min_weight) %>%
  arrange(desc(w), country_i, country_j)

assert_true(nrow(edges_w) > 0, "Rede vazia após filtro de peso mínimo (edge_min_weight).")
assert_true(all(edges_w$w > 0), "Falha: existem pesos de aresta <= 0.")
assert_true(all(edges_w$country_i < edges_w$country_j), "Falha: edgelist não está estritamente ordenada (country_i < country_j).")

readr::write_csv(edges_w, paths$out_edges)

# ----------------------------
# 6) Grafo + atributos de nós
# ----------------------------
nodes_attr <- readr::read_csv(paths$in_nodes, show_col_types = FALSE) %>%
  transmute(
    country = str_squish(as.character(country)),
    TP = as.numeric(TP),
    MNCS = as.numeric(MNCS),
    PPtop10 = as.numeric(PPtop10),
    share_intl_reported = as.numeric(share_intl),
    income_bloc = as.character(income_bloc),
    income_group_std = as.character(income_group_std)
  ) %>%
  distinct(country, .keep_all = TRUE)

countries_in_network <- sort(unique(c(edges_w$country_i, edges_w$country_j)))

join_diag <- tibble(country = countries_in_network) %>%
  left_join(nodes_attr, by="country") %>%
  mutate(has_attr = is.finite(TP) | is.finite(MNCS) | is.finite(PPtop10))

readr::write_csv(join_diag %>% arrange(desc(has_attr), country), paths$out_join)

g <- igraph::graph_from_data_frame(
  d = edges_w %>% rename(weight = w),
  directed = FALSE,
  vertices = tibble(country = countries_in_network) %>% left_join(nodes_attr, by="country")
)

assert_true(!igraph::is_directed(g), "Falha: grafo deveria ser não-direcionado.")
assert_true(!any(igraph::which_loop(g)), "Falha: loops detectados no grafo.")
assert_true(igraph::ecount(g) == nrow(edges_w), "Falha: nº de arestas no grafo != nº de linhas no edgelist filtrado.")

# ----------------------------
# 7) Métricas por país
# ----------------------------
deg <- igraph::degree(g, mode = "all", loops = FALSE)
strg <- igraph::strength(g, mode = "all", loops = FALSE, weights = igraph::E(g)$weight)

if (betw_weight_mode == "inverse") {
  w <- igraph::E(g)$weight
  w_inv <- ifelse(w > 0, 1 / w, Inf)
  betw <- igraph::betweenness(g, directed = FALSE, weights = w_inv, normalized = TRUE)
} else {
  betw <- igraph::betweenness(g, directed = FALSE, weights = NA, normalized = TRUE)
}

country_metrics <- tibble(
  country = igraph::V(g)$name,
  degree = as.numeric(deg),
  strength = as.numeric(strg),
  betweenness = as.numeric(betw),
  TP = as.numeric(igraph::vertex_attr(g, "TP")),
  MNCS = as.numeric(igraph::vertex_attr(g, "MNCS")),
  PPtop10 = as.numeric(igraph::vertex_attr(g, "PPtop10")),
  income_bloc = as.character(igraph::vertex_attr(g, "income_bloc")),
  income_group_std = as.character(igraph::vertex_attr(g, "income_group_std"))
) %>%
  arrange(desc(strength), country)

readr::write_csv(country_metrics, paths$out_table3)

# ----------------------------
# 8) Métricas globais + assortativity (FIX v1.1 mantido)
# ----------------------------
dens <- igraph::edge_density(g, loops = FALSE)
clust <- igraph::transitivity(g, type = "global", isolates = "zero")

assort_numeric_complete <- function(g_in, attr_name) {
  x <- as.numeric(igraph::vertex_attr(g_in, attr_name))
  keep <- is.finite(x)
  n_keep <- sum(keep)
  
  out <- list(value = NA_real_, n_nodes_used = n_keep, n_edges_used = NA_real_)
  if (n_keep < 10) return(out)
  
  x_keep <- x[keep]
  if (length(unique(x_keep)) < 2) return(out)
  
  g2 <- igraph::induced_subgraph(g_in, vids = igraph::V(g_in)[keep])
  out$n_edges_used <- igraph::ecount(g2)
  if (igraph::vcount(g2) < 3 || igraph::ecount(g2) < 1) return(out)
  
  x2 <- as.numeric(igraph::vertex_attr(g2, attr_name))
  if (!all(is.finite(x2))) return(out)
  
  out$value <- igraph::assortativity(g2, x2, directed = FALSE)
  out
}

aTP <- assort_numeric_complete(g, "TP")
aMN <- assort_numeric_complete(g, "MNCS")

global_metrics <- tibble(
  metric = c(
    "n_nodes","n_edges","edge_min_weight_filter","density","global_clustering",
    "assortativity_TP","assortativity_TP_n_nodes_used","assortativity_TP_n_edges_used",
    "assortativity_MNCS","assortativity_MNCS_n_nodes_used","assortativity_MNCS_n_edges_used"
  ),
  value  = c(
    igraph::vcount(g), igraph::ecount(g), edge_min_weight, dens, clust,
    aTP$value, aTP$n_nodes_used, aTP$n_edges_used,
    aMN$value, aMN$n_nodes_used, aMN$n_edges_used
  )
)
readr::write_csv(global_metrics, paths$out_global)

# ----------------------------
# 9) Subgrafo core + figura
# ----------------------------
w_all <- igraph::E(g)$weight
thr <- as.numeric(stats::quantile(w_all, probs = core_edge_quantile, names = FALSE, type = 7))
thr <- max(thr, edge_min_weight)

edges_core <- edges_w %>%
  filter(w >= thr) %>%
  arrange(desc(w), country_i, country_j)

if (nrow(edges_core) < core_min_edges) {
  edges_core <- edges_w %>% arrange(desc(w), country_i, country_j) %>% slice_head(n = core_min_edges)
}
if (nrow(edges_core) > core_max_edges) {
  edges_core <- edges_core %>% slice_head(n = core_max_edges)
}

g_core <- igraph::graph_from_data_frame(
  d = edges_core %>% rename(weight = w),
  directed = FALSE,
  vertices = tibble(country = sort(unique(c(edges_core$country_i, edges_core$country_j)))) %>%
    left_join(nodes_attr, by = "country")
)

assert_true(igraph::vcount(g_core) >= 5, "Subgrafo core muito pequeno (<5 nós). Ajuste parâmetros de core.")
assert_true(igraph::ecount(g_core) >= 5, "Subgrafo core muito pequeno (<5 arestas). Ajuste parâmetros de core.")

set.seed(12345)
p <- ggraph(g_core, layout = "fr") +
  geom_edge_link(aes(width = weight), alpha = 0.6, show.legend = FALSE) +
  geom_node_point(aes(size = TP), alpha = 0.8, show.legend = FALSE, na.rm = TRUE) +
  geom_node_text(aes(label = name), size = 2.5, repel = TRUE) +
  theme_void()

ggsave(paths$fig5, plot = p, dpi = 300, width = 8.5, height = 6.5, units = "in")

writeLines(
  c(
    "Figure 5. Core country–country collaboration network (internationally co-authored papers).",
    "Nodes represent countries; edges represent co-authored papers between country pairs, weighted by the number of shared papers.",
    "The core subgraph is defined deterministically using an edge-weight quantile threshold with bounds on the number of edges for readability.",
    "Node size is proportional to TP (full counting) from the country-level impact table; layout uses a force-directed algorithm."
  ),
  paths$cap5,
  useBytes = TRUE
)

# ----------------------------
# 10) Checks finais + auditoria
# ----------------------------
critical_outs <- c(
  paths$out_table3, paths$out_edges, paths$out_intl, paths$out_global, paths$out_join,
  paths$fig5, paths$cap5,
  paths$log_file, paths$checks_file
)
for (p2 in critical_outs) {
  assert_true(file.exists(p2), paste0("Output não foi criado: ", p2))
  assert_true(fs::file_info(p2)$size > 0, paste0("Output criado mas vazio: ", p2))
}

write_report_section("SUMMARY", c(
  paste0("Network nodes: ", igraph::vcount(g), " | edges: ", igraph::ecount(g)),
  paste0("Assortativity TP: ", aTP$value, " | nodes_used=", aTP$n_nodes_used, " | edges_used=", aTP$n_edges_used),
  paste0("Assortativity MNCS: ", aMN$value, " | nodes_used=", aMN$n_nodes_used, " | edges_used=", aMN$n_edges_used),
  paste0("Core nodes: ", igraph::vcount(g_core), " | core edges: ", igraph::ecount(g_core)),
  paste0("WROTE: ", fs::path_rel(paths$out_table3, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_edges, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_intl, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_global, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$out_join, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$fig5, start = project_root)),
  paste0("WROTE: ", fs::path_rel(paths$cap5, start = project_root))
))

# ----------------------------
# 11) Hashes SHA256 + verificação forte (compat)
# ----------------------------
hash_targets <- unique(c(paths$params_yml, paths$in_long, paths$in_nodes, critical_outs))
hash_targets <- unique(hash_targets[file.exists(hash_targets)])

update_hashes(hash_targets, paths$hashes_file, project_root, script_id, run_id)

H_raw <- read_hash_ledger(paths$hashes_file)
assert_true(!is.null(H_raw) && nrow(H_raw) > 0, "hashes_sha256.csv não pôde ser lido após update_hashes.")
H2 <- coerce_ledger_to_min_schema(H_raw)

crit_rel <- c(
  fs::path_rel(paths$out_global, start = project_root),
  fs::path_rel(paths$fig5, start = project_root)
)
missing_hash <- setdiff(crit_rel, H2$file)
assert_true(length(missing_hash) == 0,
            paste0("hashes_sha256.csv NÃO contém outputs críticos: ",
                   paste(missing_hash, collapse = " | "),
                   " (hard fail)."))

log_msg("UPDATED: ", paths$hashes_file)
log_msg("OK: ", script_id, " concluído.")
