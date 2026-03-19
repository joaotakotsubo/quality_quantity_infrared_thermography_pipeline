# 08_02_00_write_appendices_v1.2.0.R
# Build Supplementary Appendices (A/B)
# v1.2.0 (modernized: uses utils v1.1.1; robust bootstrap; consistent redaction; proper log finalize)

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
      "Action: save ", utils_name, " inside the project (recommended: project root)."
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

suppressPackageStartupMessages({
  requireNamespace("readr", quietly = TRUE)
  requireNamespace("dplyr", quietly = TRUE)
  requireNamespace("stringr", quietly = TRUE)
  requireNamespace("tibble", quietly = TRUE)
  requireNamespace("glue", quietly = TRUE)
})

project_root <- sa_find_project_root()
if (!identical(fs::path_abs(project_root), fs::path_abs(project_root_boot))) {
  stop(
    "Project root mismatch between bootstrap and utils.\n",
    "bootstrap: ", fs::path_abs(project_root_boot), "\n",
    "utils:     ", fs::path_abs(project_root)
  )
}

run <- sa_init_run(project_root, script_id = "08_02_00", script_slug = "write_appendices_v1.2.0")
on.exit(sa_finalize_run(run), add = TRUE)

# ---------------------------
# Outputs
# ---------------------------
supp_root <- fs::path(project_root, "03_outputs/submission/scientometrics/supplementary")
apx_dir <- fs::path(supp_root, "appendices")
fs::dir_create(apx_dir, recurse = TRUE)

appendix_a_path <- fs::path(apx_dir, "AppendixA_search_strategy_executed.txt")
appendix_b_path <- fs::path(apx_dir, "AppendixB_verification_reports_summary.txt")

# ---------------------------
# Appendix A — Search strategy (executed)
# ---------------------------
appendix_a <- c(
  "Appendix A — Search, retrieval, and corpus construction documentation",
  "",
  "Retrieval date (as executed): 05 December 2025 (CAPES Journals Portal, University of Sao Paulo).",
  "",
  "Scopus (Advanced search; field: TITLE-ABS-KEY):",
  "TITLE-ABS-KEY(",
  " (thermography OR \"infrared thermography\" OR \"thermal imaging\" OR thermology)",
  " AND",
  " (health OR medicine OR clinical OR \"sports medicine\" OR rehabilitation OR physiotherapy",
  "  OR \"physical therapy\" OR pain OR diagnosis OR screening OR oncology OR \"diabetic foot\"",
  "  OR wound OR vascular OR musculoskeletal)",
  ")",
  "AND (PUBYEAR > 1979)",
  "AND (LIMIT-TO(DOCTYPE, \"ar\") OR LIMIT-TO(DOCTYPE, \"re\"))",
  "",
  "Scopus refinement (subject areas): retain records indexed in at least one health-related category:",
  "Medicine; Biochemistry, Genetics and Molecular Biology; Health Professions; Neuroscience;",
  "Immunology and Microbiology; Nursing; Dentistry.",
  "",
  "Web of Science Core Collection (Topic field; TS):",
  "TS = (",
  " (thermography OR \"infrared thermography\" OR \"thermal imaging\" OR thermology)",
  " AND",
  " (health OR medicine OR clinical OR \"sports medicine\" OR rehabilitation OR physiotherapy",
  "  OR \"physical therapy\" OR pain OR diagnosis OR screening OR oncology OR \"diabetic foot\"",
  "  OR wound OR vascular OR musculoskeletal)",
  ")",
  "",
  "WoS settings:",
  "- Timespan: 1980–2025",
  "- Document types: Article OR Review",
  "- All WoS indices relevant to health sciences available under the institutional subscription.",
  "",
  "Notes:",
  "- PubMed/MEDLINE was consulted only for narrative context; not part of the quantitative corpus.",
  "- Deduplication and canonical corpus construction were performed in R (bibliometrix).",
  "- No licensed raw exports are redistributed in the Supplementary package; only derived artefacts are included."
)

appendix_a <- sa_sanitize_ascii(appendix_a)
writeLines(appendix_a, con = appendix_a_path)

# ---------------------------
# Appendix B — Verification reports summary (inventory + minimal extracts)
# ---------------------------
reports_dir <- fs::path(project_root, "04_audit/reports")
rep_files <- if (fs::dir_exists(reports_dir)) fs::dir_ls(reports_dir, glob = "*.txt", type = "file") else character(0)
rep_files <- sort(rep_files)

# Keep extracts intentionally short (audit-friendly but not verbose)
extract_n_lines <- 25L

summary_lines <- c(
  "Appendix B — Verification reports summary (auto-generated)",
  "",
  paste0("Generated at (UTC): ", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  "Source folder (relative to project root): 04_audit/reports/",
  ""
)

if (length(rep_files) == 0) {
  summary_lines <- c(summary_lines, "No audit reports found under 04_audit/reports/.")
} else {
  rels <- fs::path_rel(rep_files, start = project_root)
  
  summary_lines <- c(
    summary_lines,
    "Detected audit check reports (relative paths):",
    paste0("- ", rels),
    "",
    paste0("Extracted key lines (first ", extract_n_lines, " non-empty lines per report; absolute paths redacted):"),
    ""
  )
  
  for (f in rep_files) {
    rel <- fs::path_rel(f, start = project_root)
    
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    lines <- lines[nzchar(trimws(lines))]
    lines <- head(lines, extract_n_lines)
    
    # Redact absolute paths consistently using utils
    lines <- sa_redact_abs_paths(lines, project_root)
    lines <- sa_sanitize_ascii(lines)
    
    summary_lines <- c(
      summary_lines,
      paste0("---- ", rel, " ----"),
      if (length(lines) == 0) "(empty)" else lines,
      ""
    )
  }
  
  summary_lines <- c(
    summary_lines,
    "Note: Appendix B provides an inventory and minimal extracts of check reports; full artefacts remain under 04_audit/."
  )
}

summary_lines <- sa_sanitize_ascii(summary_lines)
writeLines(summary_lines, con = appendix_b_path)

# ---------------------------
# Checks (strict, submission-grade)
# ---------------------------
a_exists <- fs::file_exists(appendix_a_path)
b_exists <- fs::file_exists(appendix_b_path)

a_size <- if (a_exists) as.numeric(fs::file_info(appendix_a_path)$size) else 0
b_size <- if (b_exists) as.numeric(fs::file_info(appendix_b_path)$size) else 0

a_lines <- if (a_exists) readLines(appendix_a_path, warn = FALSE) else character(0)
b_lines <- if (b_exists) readLines(appendix_b_path, warn = FALSE) else character(0)

# Appendix A content sanity
a_has_titleabskey <- any(grepl("TITLE-ABS-KEY\\(", a_lines, fixed = FALSE))
a_has_ts          <- any(grepl("^TS\\s*=", a_lines))
a_has_date        <- any(grepl("05 December 2025", a_lines, fixed = TRUE))

# Appendix B content sanity + privacy
b_has_header <- length(b_lines) > 0 && grepl("^Appendix B", b_lines[1])

# Absolute path patterns that must NOT appear in deliverables
b_has_abs_paths <- any(grepl("/Users/|/home/|[A-Za-z]:\\\\", b_lines))

checks <- c(
  glue::glue("utils_sourced_from: {utils_path}"),
  glue::glue("appendixA_written: {a_exists}"),
  glue::glue("appendixA_bytes_gt_0: {a_size > 0}"),
  glue::glue("appendixA_has_TITLE_ABS_KEY: {a_has_titleabskey}"),
  glue::glue("appendixA_has_TS_equals: {a_has_ts}"),
  glue::glue("appendixA_has_retrieval_date: {a_has_date}"),
  glue::glue("appendixB_written: {b_exists}"),
  glue::glue("appendixB_bytes_gt_0: {b_size > 0}"),
  glue::glue("appendixB_has_header: {b_has_header}"),
  glue::glue("appendixB_contains_abs_paths: {b_has_abs_paths}"),
  glue::glue("audit_reports_detected_n: {length(rep_files)}"),
  glue::glue("extract_n_lines_per_report: {extract_n_lines}")
)

sa_write_checks(run$report_path, checks)

if (!a_exists || !b_exists || a_size == 0 || b_size == 0 || !a_has_titleabskey || !a_has_ts || !a_has_date || !b_has_header) {
  stop("Appendix integrity check failed. See checks report: ", run$report_path)
}
if (b_has_abs_paths) {
  stop("Appendix B still contains absolute paths after redaction (should be FALSE). See: ", run$report_path)
}

# ---------------------------
# Update global hash ledger
# ---------------------------
ledger_path <- fs::path(project_root, "04_audit/hashes/hashes_sha256.csv")
sa_append_hash_ledger_stable(
  c(appendix_a_path, appendix_b_path, run$session_path, run$report_path, run$log_path),
  ledger_path
)

cat("\nDONE 08_02_00 v1.2.0\n")
