# Infrared Thermography in Biomedical and Health-Related Research: Quality & Quantity Pipeline

This repository contains the R scripts used to support the article:

**Infrared Thermography in Biomedical and Health-Related Research: A Scientometric Study Based on Scopus and Web of Science (1980–2025)**

prepared for submission to **Quality & Quantity**.

## Scope

This public repository provides the reproducible computational layer used in the study, including:

- bibliographic import from Scopus and Web of Science exports;
- source enrichment and crosswalk construction;
- merge and deduplication across databases;
- country registry construction and World Bank income alignment;
- field crosswalk and field-year reference-set construction;
- normalized citation indicators (MNCS and PPtop10);
- country collaboration network construction;
- citation inequality analyses;
- journal concentration analyses;
- keyword community robustness and thematic trend analyses;
- supplementary-file collection and appendix generation.

## Repository structure

- `scripts/` — R scripts used in the article
- `docs/` — inventories and manuscript-oriented notes
- `files/` — location for raw bibliographic exports (not tracked publicly)
- `data/` — optional author-generated non-licensed materials
- `out/` — generated outputs (not tracked publicly)

## Scripts included

The current public bundle includes the following core scripts:

- `00_02_00_bootstrap_v1.1.R`
- `01_01_00_import_scopus_v1.1.R`
- `01_01_01_scopus_enrich_source_list_v1.2.R`
- `01_02_00_import_wos_v1.1.R`
- `02_01_00_merge_dedup_scopus_wos_v1.1.R`
- `03_00_00_build_country_registry_and_aliases_v1.2.1.R`
- `03_00_00_fix_country_dictionary_wb_alignment_v1.3.R`
- `03_01_00_build_countries_set_v2.2.R`
- `04_00_00_build_field_registry_and_crosswalk_v1.2.R`
- `05_02_00_compute_field_year_reference_sets_v1.0.R`
- `05_03_00_compute_MNCS_PPtop10_article_country_income_v1.4.R`
- `05_06_00_build_country_collaboration_network_v1.0.R`
- `05_07_00_compute_citation_inequality_gini_income_v1.2.R`
- `06_01_00_00_smoke_test_journal_concentration_v1.4.R`
- `06_01_00_compute_journal_concentration_hhi_rankfreq_v1.0.R`
- `07_03_00_detect_keyword_communities_robustness_v1.0.3.R`
- `07_04_00_build_keyword_cluster_trends_and_salience_v1.0.0.R`
- `07_06_00_build_keyword_cluster_glossary_and_labels_v1.0.3.R`
- `08_01_00_collect_supplementary_files_v1.2.2.R`
- `08_02_00_write_appendices_v1.2.0.R`

## Requirements

- R 4.x
- Recommended: RStudio
- Git
- GitHub CLI (`gh`) for repository creation and push

## Reproducibility note

This public repository does **not** include raw exports from subscription databases such as Scopus or Web of Science. To reproduce the workflow, users must rerun the database searches independently and place the licensed exports inside `files/` using filenames and structures compatible with the scripts.

## Suggested execution order

```bash
Rscript scripts/00_02_00_bootstrap_v1.1.R
Rscript scripts/01_01_00_import_scopus_v1.1.R
Rscript scripts/01_02_00_import_wos_v1.1.R
Rscript scripts/02_01_00_merge_dedup_scopus_wos_v1.1.R
Rscript scripts/03_00_00_build_country_registry_and_aliases_v1.2.1.R
Rscript scripts/03_00_00_fix_country_dictionary_wb_alignment_v1.3.R
Rscript scripts/03_01_00_build_countries_set_v2.2.R
Rscript scripts/04_00_00_build_field_registry_and_crosswalk_v1.2.R
Rscript scripts/05_02_00_compute_field_year_reference_sets_v1.0.R
Rscript scripts/05_03_00_compute_MNCS_PPtop10_article_country_income_v1.4.R
Rscript scripts/05_06_00_build_country_collaboration_network_v1.0.R
Rscript scripts/05_07_00_compute_citation_inequality_gini_income_v1.2.R
Rscript scripts/06_01_00_compute_journal_concentration_hhi_rankfreq_v1.0.R
Rscript scripts/07_03_00_detect_keyword_communities_robustness_v1.0.3.R
Rscript scripts/07_04_00_build_keyword_cluster_trends_and_salience_v1.0.0.R
Rscript scripts/07_06_00_build_keyword_cluster_glossary_and_labels_v1.0.3.R
Rscript scripts/08_01_00_collect_supplementary_files_v1.2.2.R
Rscript scripts/08_02_00_write_appendices_v1.2.0.R
```

## Citation

Please use `CITATION.cff`. If you later archive a release in Zenodo, cite the DOI in the manuscript.

## License

MIT License.
