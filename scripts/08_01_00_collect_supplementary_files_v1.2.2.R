# 08_01_00_collect_supplementary_files_v1.2.2.R
# Collect derived artefacts for Supplementary package (A–G)
# v1.2.2
#
# Inputs (expected):
# - Project anchor: 01_config/params.yml
# - Controlled vocabularies:
#   - 01_config/country_dictionary.csv
#   - 00_raw/worldbank/country_income_clean.csv
#   - 01_config/thesaurus_keywords.csv
#   - a field crosswalk/registry CSV somewhere in project (glob)
# - Derived datasets:
#   - 02_intermediate/article_impact_normalized.csv
#   - 02_intermediate/paper_country_long.csv
#   - 02_intermediate/field_year_reference_sets.csv
#   - paper_field_long*.csv somewhere in project (optional; glob)
# - Networks:
#   - country edges/nodes CSV somewhere in project (nodes optional)
#   - 02_intermediate/keyword_cooccurrence_edges.csv
#   - 02_intermediate/keyword_cooccurrence_nodes.csv
#
# Outputs (written):
# - 03_outputs/submission/scientometrics/supplementary/{appendices,tables,figures,datasets,controlled_vocabularies,networks,audit,manifest}/
# - manifest/Supplementary_inclusion_list.csv
# - 04_audit/logs/08_01_00_*.log
# - 04_audit/reports/08_01_00_*_checks.txt
# - 04_audit/session/08_01_00_*_sessionInfo.txt
# - 04_audit/hashes/hashes_sha256.csv (schema-stable update)
#
# Guarantees:
# - Hard guard: NEVER includes licensed raw exports under 00_raw/scopus or 00_raw/wos.
# - Inclusion list contains ONLY files that exist in the supplementary package folders.

suppressPackageStartupMessages({
  requireNamespace("fs", quietly = TRUE)
})

# ---------------------------
# Bootstrap: find project_root WITHOUT utils
# ---------------------------
bootstrap_find_project_root <- function(anchor = fs::path("01_config", "params.yml"), max_up = 10) {
  here <- fs::path_abs(getwd())
  p <- here
  for (i in seq_len(max_up + 1)) {
    if (fs::file_exists(fs::path(p, anchor))) return(p)
    parent <- fs::path_dir(p)
    if (identical(parent, p)) break
    p <- parent
  }
  stop(
    "Project root not found.\n",
    "Expected anchor: ", anchor, "\n",
    "Started from: ", here, "\n",
    "Action: run from within the project tree containing ", anchor, "."
  )
}

project_root_boot <- bootstrap_find_project_root()

# ---------------------------
# Robust source(): locate utils v1.1.1 inside the project
# ---------------------------
utils_name <- "08_00_00_supplementary_utils_v1.1.1.R"

utils_candidates <- c(
  fs::path(getwd(), utils_name),
  fs::path(project_root_boot, utils_name),
  fs::path(project_root_boot, "08_scripts", utils_name),
  fs::path(project_root_boot, "scripts", utils_name),
  fs::path(project_root_boot, "R", utils_name),
  fs::path(project_root_boot, "08", utils_name)
)

utils_path <- utils_candidates[fs::file_exists(utils_candidates)][1]

if (is.na(utils_path) || is.null(utils_path) || utils_path == "") {
  hits <- list.files(
    path = project_root_boot,
    pattern = paste0("^", gsub("\\.", "\\\\.", utils_name), "$"),
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(hits) == 0) {
    stop(
      "Could not find required utils script: ", utils_name, "\n",
      "Searched within project root: ", project_root_boot, "\n",
      "Action: save ", utils_name, " somewhere inside the project (recommended: project root or same folder as this script)."
    )
  }
  if (length(hits) > 1) {
    stop(
      "Multiple copies of utils found; ambiguity not allowed.\n",
      "Candidates:\n- ", paste(sort(hits), collapse = "\n- "), "\n",
      "Action: keep only ONE copy of ", utils_name, " inside the project."
    )
  }
  utils_path <- hits[[1]]
}

source(utils_path)

# ---------------------------
# Main logic (using utils)
# ---------------------------

suppressPackageStartupMessages({
  requireNamespace("readr", quietly = TRUE)
  requireNamespace("dplyr", quietly = TRUE)
  requireNamespace("stringr", quietly = TRUE)
  requireNamespace("tibble", quietly = TRUE)
  requireNamespace("glue", quietly = TRUE)
})

project_root <- sa_find_project_root()  # from utils
if (!identical(fs::path_abs(project_root), fs::path_abs(project_root_boot))) {
  stop(
    "Project root mismatch between bootstrap and utils.\n",
    "bootstrap: ", fs::path_abs(project_root_boot), "\n",
    "utils:     ", fs::path_abs(project_root)
  )
}

run <- sa_init_run(project_root, script_id = "08_01_00", script_slug = "collect_supplementary_files_v1.2.2")
on.exit(sa_finalize_run(run), add = TRUE)

supp_root <- fs::path(project_root, "03_outputs/submission/scientometrics/supplementary")
supp_dirs <- c("appendices", "tables", "figures", "datasets", "controlled_vocabularies",
               "networks", "audit", "manifest")
invisible(lapply(fs::path(supp_root, supp_dirs), fs::dir_create, recurse = TRUE))

# --- safe copy (skip self-copy) ---
sa_copy_checked_noself <- function(src, dst, required, project_root) {
  if (is.na(src) || is.null(src) || identical(src, "")) {
    msg <- "Missing source file: NA/empty"
    if (isTRUE(required)) stop(msg) else { warning(msg); return(FALSE) }
  }
  sa_forbid_raw_records(src, project_root)
  if (fs::file_exists(src) && fs::file_exists(dst)) {
    if (identical(fs::path_abs(src), fs::path_abs(dst))) return(TRUE)
  }
  sa_copy_checked(src, dst, required = required)
}

# --- resolve mapped sources ---
src_country_dict <- fs::path(project_root, "01_config/country_dictionary.csv")
src_income       <- fs::path(project_root, "00_raw/worldbank/country_income_clean.csv")
src_field_xwalk   <- sa_glob_first(project_root, c("**/field*crosswalk*.csv", "**/field*registry*.csv"))
src_kw_thesaurus  <- fs::path(project_root, "01_config/thesaurus_keywords.csv")

src_ds1 <- fs::path(project_root, "02_intermediate/article_impact_normalized.csv")
src_ds2 <- fs::path(project_root, "02_intermediate/paper_country_long.csv")
src_ds3 <- fs::path(project_root, "02_intermediate/field_year_reference_sets.csv")
src_ds4 <- sa_glob_first(project_root, c("**/paper_field_long*.csv", "**/paper_field*long*.csv"))

src_country_edges <- sa_glob_first(project_root, c(
  "**/EdgeListS1_country_country_collaboration.csv",
  "**/country*collab*edge*.csv",
  "**/country_country*edge*.csv",
  "**/country*collaboration*edge*.csv",
  "**/country*edgelist*.csv"
))
src_country_nodes <- sa_glob_first(project_root, c(
  "**/NodesS1_country_attributes.csv",
  "**/country*node*.csv",
  "**/country_country_nodes*.csv",
  "**/country*attributes*.csv",
  "**/country*metadata*.csv"
))

src_kw_edges <- fs::path(project_root, "02_intermediate/keyword_cooccurrence_edges.csv")
src_kw_nodes <- fs::path(project_root, "02_intermediate/keyword_cooccurrence_nodes.csv")

map <- tibble::tibble(
  id = c(
    "TableS4_country_dictionary",
    "TableS5_income_groups_worldbank_2025",
    "TableS6_field_crosswalk",
    "TableS7_keyword_thesaurus",
    "DatasetS1_article_impact_normalized",
    "DatasetS2_paper_country_long",
    "DatasetS3_field_year_reference_sets",
    "DatasetS4_paper_field_long",
    "NetworkS1_country_country_edges",
    "NetworkS1_country_country_nodes",
    "NetworkS2_keyword_edges",
    "NetworkS2_keyword_nodes"
  ),
  src = c(
    src_country_dict,
    src_income,
    src_field_xwalk,
    src_kw_thesaurus,
    src_ds1,
    src_ds2,
    src_ds3,
    src_ds4,
    src_country_edges,
    src_country_nodes,
    src_kw_edges,
    src_kw_nodes
  ),
  dst_rel = c(
    "controlled_vocabularies/TableS4_country_dictionary.csv",
    "controlled_vocabularies/TableS5_country_income_worldbank_2025.csv",
    "controlled_vocabularies/TableS6_field_crosswalk.csv",
    "controlled_vocabularies/TableS7_keyword_thesaurus.csv",
    "datasets/DatasetS1_article_impact_normalized.csv",
    "datasets/DatasetS2_paper_country_long.csv",
    "datasets/DatasetS3_field_year_reference_sets.csv",
    "datasets/DatasetS4_paper_field_long.csv",
    "networks/EdgeListS1_country_country_collaboration.csv",
    "networks/NodesS1_country_attributes.csv",
    "networks/EdgeListS2_keyword_cooccurrence.csv",
    "networks/NodesS2_keyword_attributes.csv"
  ),
  required = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE)
)

copied <- rep(FALSE, nrow(map))
mapped_copied_paths <- character(0)
missing_optional_ids <- character(0)

for (i in seq_len(nrow(map))) {
  id_i <- map$id[[i]]
  src_i <- map$src[[i]]
  dst_i <- fs::path(supp_root, map$dst_rel[[i]])
  req_i <- isTRUE(map$required[[i]])
  
  if (is.na(src_i) || is.null(src_i) || identical(src_i, "")) {
    msg <- paste0("Missing source for item '", id_i, "': src is NA/empty.")
    if (req_i) stop(msg) else { warning(msg); missing_optional_ids <- c(missing_optional_ids, id_i); next }
  }
  
  copied[i] <- sa_copy_checked_noself(src_i, dst_i, required = req_i, project_root = project_root)
  if (isTRUE(copied[i])) mapped_copied_paths <- c(mapped_copied_paths, dst_i)
}

# Optional copy-through (Tables/Figures/Appendices) + native supplementary files
table_globs    <- c("**/Table*.csv")
figure_globs   <- c("**/Figure*.png", "**/Figure*.tiff", "**/Figure*.pdf")
appendix_globs <- c("**/Appendix*.txt")

collect_candidates <- function(globs) {
  hits <- unique(unlist(lapply(globs, function(g) fs::dir_ls(project_root, recurse = TRUE, glob = g, type = "file"))))
  if (length(hits) == 0) return(character(0))
  rel <- fs::path_rel(hits, start = project_root)
  
  keep <- !stringr::str_detect(rel, "^00_raw/(scopus|wos)/")
  keep <- keep & !stringr::str_detect(rel, "^03_outputs/submission/scientometrics/supplementary/")
  hits[keep]
}

choose_latest_by_basename <- function(paths) {
  if (length(paths) == 0) return(tibble::tibble(path = character(0), basename = character(0), n_collisions = integer(0)))
  info <- fs::file_info(paths)
  df <- tibble::tibble(
    path = paths,
    basename = basename(paths),
    mtime = info$modification_time
  )
  
  best <- df |>
    dplyr::arrange(.data$basename, dplyr::desc(.data$mtime), .data$path) |>
    dplyr::group_by(.data$basename) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup()
  
  coll <- df |>
    dplyr::count(.data$basename, name = "n") |>
    dplyr::filter(.data$n > 1)
  
  best |>
    dplyr::left_join(coll, by = "basename") |>
    dplyr::mutate(n_collisions = dplyr::if_else(is.na(.data$n), 0L, as.integer(.data$n))) |>
    dplyr::select(.data$path, .data$basename, .data$n_collisions)
}

opt_tables <- choose_latest_by_basename(collect_candidates(table_globs))   |> dplyr::mutate(target_dir = "tables")
opt_figs   <- choose_latest_by_basename(collect_candidates(figure_globs))  |> dplyr::mutate(target_dir = "figures")
opt_apx    <- choose_latest_by_basename(collect_candidates(appendix_globs)) |> dplyr::mutate(target_dir = "appendices")

optional_selected <- dplyr::bind_rows(opt_tables, opt_figs, opt_apx)
collision_n <- sum(optional_selected$n_collisions > 1)

opt_copied <- character(0)
for (k in seq_len(nrow(optional_selected))) {
  src_k <- optional_selected$path[[k]]
  dst_k <- fs::path(supp_root, optional_selected$target_dir[[k]], optional_selected$basename[[k]])
  sa_forbid_raw_records(src_k, project_root)
  ok <- sa_copy_checked_noself(src_k, dst_k, required = FALSE, project_root = project_root)
  if (isTRUE(ok)) opt_copied <- c(opt_copied, dst_k)
}

native_dirs <- fs::path(supp_root, c("appendices", "tables", "figures", "datasets", "controlled_vocabularies", "networks", "audit"))
native_files <- unique(unlist(lapply(native_dirs, function(d) if (fs::dir_exists(d)) fs::dir_ls(d, recurse = TRUE, type = "file") else character(0))))
native_files <- native_files[!stringr::str_detect(fs::path_rel(native_files, start = supp_root), "^manifest/")]

included_paths <- unique(c(mapped_copied_paths, opt_copied, native_files))
included_paths <- included_paths[fs::file_exists(included_paths)]

incl_path <- fs::path(supp_root, "manifest", "Supplementary_inclusion_list.csv")
readr::write_csv(
  tibble::tibble(rel_path = fs::path_rel(included_paths, start = supp_root)),
  incl_path
)

incl <- readr::read_csv(incl_path, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character()))
incl_abs <- fs::path(supp_root, incl$rel_path)
missing_included <- incl$rel_path[!fs::file_exists(incl_abs)]
all_included_exist <- (length(missing_included) == 0)

checks <- c(
  glue::glue("utils_sourced_from: {utils_path}"),
  glue::glue("supp_root_exists: {fs::dir_exists(supp_root)}"),
  glue::glue("mapped_required_all_copied: {all(copied[map$required])}"),
  glue::glue("missing_optional_mapped_n: {length(missing_optional_ids)}"),
  glue::glue("optional_selected_n: {nrow(optional_selected)}"),
  glue::glue("optional_collisions_n: {collision_n}"),
  glue::glue("native_files_n: {length(native_files)}"),
  glue::glue("inclusion_list_written: {fs::file_exists(incl_path)}"),
  glue::glue("included_n_files: {nrow(incl)}"),
  glue::glue("all_included_exist: {all_included_exist}"),
  glue::glue("missing_included_relpaths: {ifelse(length(missing_included)==0,'(none)',paste(missing_included, collapse=';'))}")
)

sa_write_checks(run$report_path, checks)

if (!all_included_exist) {
  stop("Invariant failed: inclusion list references missing files. See checks report for relpaths.")
}

ledger_path <- fs::path(project_root, "04_audit/hashes/hashes_sha256.csv")
sa_append_hash_ledger_stable(
  c(included_paths, incl_path, run$session_path, run$report_path, run$log_path),
  ledger_path
)

cat("\nDONE 08_01_00 v1.2.2\n")
