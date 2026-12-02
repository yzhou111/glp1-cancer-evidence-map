# GLP-1 and cancer: PubMed data pipeline

This folder collects PubMed records and prepares article tables for the Shiny evidence map. The current rules are documented in [RULE_UPDATES.md](RULE_UPDATES.md). The original `RUN_NOTES.qmd` and PDF describe the earlier run; `RUN_NOTES_UPDATED.qmd` and PDF describe the revised rules.

## Setup

Run commands from this folder. R >= 4.1, Bash, and Rscript are required. Quarto and LaTeX are needed only for rendering the PDF report.

```bash
Rscript scripts/setup.R
Rscript tests/test_parser.R
Rscript tests/test_sites.R
Rscript tests/test_revised_rules.R
Rscript tests/test_workflow.R
Rscript tests/test_revised_workflow.R
```

The setup script installs or restores project packages with renv. Keep renv.lock, .Rprofile, and renv/activate.R in Git. Keep installed libraries, credentials, and raw data out of Git. No new R packages were added by this rule update.

## Reapply rules to an existing full run

```bash
bash rerun_rules.sh data data/runs/YOUR_PREVIOUS_RUN
quarto render RUN_NOTES_UPDATED.qmd --to pdf
```

This creates a new `rules-v3-...` run directory. It reuses the original selected PMIDs and XML cache without searching again. Old output tables, the original report, and review.csv remain unchanged. A pilot stays a pilot, so select a full run. The new report includes the original search time and the rebuild time. `reclassify_sites.sh` is now a compatibility wrapper for this command.

## Run a fresh PubMed search

```bash
export NCBI_EMAIL='your-real-email@example.edu'
bash update_data.sh config/query.txt data 5  # Optional five-record smoke test.
bash update_data.sh config/query.txt data    # Full current search.
Rscript scripts/check_data.R data/runs/YOUR_NEW_RUN
quarto render RUN_NOTES_UPDATED.qmd --to pdf
```

The query combines the GLP-1 terms with OR, the cancer stems with OR, and the two groups with AND. It uses [tiab], without MeSH expansion. The five-occurrence criterion runs in R AFTER download. This is not a full-text search. The counter vocabulary and precise matching behavior are in RULE_UPDATES.md and R/revised_rules.R.

API calls are sequential and conservatively rate-limited, with retries and timeouts. Do not run concurrent copies behind the same IP. PMIDs are deduplicated before downloading and again after parsing. The collector verifies response completeness and stops at 10,000 or more search matches; date partitioning or EDirect would be needed above that limit.

Existing XML is reused, not refreshed. New indexing or corrected abstracts may therefore not appear in old cached records. For a fresh metadata snapshot, use a new output directory and transfer review.csv deliberately if needed.

## Main outputs

| File | Contents |
|---|---|
| articles.csv / articles.rds | One row per retained PMID after the new filters. |
| articles_before_filters.csv / .rds | All parsed records, including rule flags and exclusions. |
| filter_audit.csv | Per-PMID title/abstract counts, pass flags, and exclusion reason. |
| excluded_articles.csv | Full records removed by the automatic rules. |
| filter_flow.csv | Retrieved, excluded, and retained counts. |
| article_cancer_sites.csv | One row per retained PMID and assigned site. |
| cancer_site_evidence.csv | Retained PMID, site, source (title/abstract), and matched expression. |
| unclassified_sites.csv | Retained articles with no assigned site. |
| country_improvements.csv | Country fills across all retrieved records, with a retained flag. |
| dashboard_candidates.csv | All retained articles with any existing screening decisions. |
| dashboard_reviewed.csv | Retained articles explicitly marked include in review.csv. |
| previously_included_now_filtered.csv | Previously included records excluded by the revised rules. |
| screening_new.csv | Retained PMIDs not yet present in review.csv. |
| quality_summary.csv | Missingness and classification counts. |
| manifest.json | Search metadata, selected/retrieved/retained counts, rule version and timestamps. |

Search count and retained count are now different by design. Inspect exclusions before concluding that a smaller output reflects missing downloads. MeSH is preserved as reference text only. Missing titles, including whitespace-only titles, are removed from the final table.

## Article fields and display labels

- `pmid`, `title`, `link`, `journal`: article identifier and citation fields.
- `publication_year`: journal issue year, then first year in MedlineDate, then ArticleDate. `year_source` records the choice; not necessarily first-online year.
- `first_author_affiliation`: all affiliations attached to the first listed author only. No fallback to later authors.
- `first_author_country`: explicit country/region match, or a US-address inference only if previously missing. Not study location or nationality. See country provenance columns.
- `cancer_site`: organ/site mentions separated by ` | `. Supports 31 labels, including Lung cancer, Breast cancer and Prostate cancer. Multiple labels are retained; unknown is NA. `cancer_type_mentions` is a compatibility field.
- `study_design_indexed`: selected PubMed Publication Types, not an abstract-based design classifier. Unspecified types stay unspecified.
- `abstract`, `mesh_terms`, `publication_types`: source text for checking. MeSH is not used for matching.

For cancer filters, join the long site table to the chosen article table by PMID and count distinct PMIDs. Categories overlap and their totals may exceed the number of articles. The UI should say **Cancer site mentioned**. Background, negated, benign-neoplasm, and some metastatic-site phrases may match; primary sites are not adjudicated. Bare organ names and the phrase lung metastases alone do not assign Lung cancer, but secondary lung tumors can. No metastasis exclusion is implemented.

## Manual review

Keep original outputs unchanged. Record proposed field corrections in a separate table with PMID, field, corrected value, evidence, reviewer, and date. Such a field-correction table is not yet automatically consumed by this pipeline.

Keep inclusion/exclusion decisions in `data/review.csv` with columns pmid, decision, reason. Valid decisions are include, exclude, pending, or blank. Never replace old decisions with screening_new.csv. After editing review.csv, rebuild using:

```bash
Rscript scripts/build.R data data/runs/YOUR_NEW_RUN
Rscript scripts/check_data.R data/runs/YOUR_NEW_RUN
```

The revised automatic filters apply before manual inclusion decisions. Manual review of the new output remains pending.

## Programming paradigms

Functional programming: small R functions parse one record, count terms, infer a missing country, and assign sites. `purrr::map()` applies those functions across records and rules.

Command-line programming: Bash accepts input/output paths, runs stages in order, logs output, and stops on errors. Both fresh-search and offline-rerun commands are available. API requests are not parallelized.

## Sources

- PubMed search help: https://pubmed.ncbi.nlm.nih.gov/help/
- E-utilities: https://www.ncbi.nlm.nih.gov/books/NBK25499/

Abstracts may be copyrighted; the default Git ignore rules keep raw text and cached XML local. Share the agreed review snapshot separately.
