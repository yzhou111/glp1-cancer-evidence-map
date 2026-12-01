# PubMed collection pipeline v2: organ/site classification

**Version 2 changes classification only. The PubMed query and API collection steps are unchanged.** Site labels are now standardized organ/site categories such as Lung cancer, Breast cancer, and Prostate cancer. Non-site histology names are kept separately. See `R/cancer_sites.R` for the complete editable dictionary.

This folder contains runnable R code and a shell entry point for the data collection part of a Shiny evidence map. It does not build or deploy the Shiny app. The output is a set of article-level tables ready to read in R.

## Search definition

`config/query.txt` joins all GLP-1 terms with OR and all cancer terms with OR, then joins the two groups with AND. Every term is tagged `[tiab]` (PubMed title/abstract field, which also includes author keywords). This searches bibliographic records, not full-text articles. There is no language, date, human-only, or publication-type restriction.

The team's drug list is retained. `glp1` is added as a spelling variant. The cancer block uses `cancer*`, `malignan*`, `neoplas*`, `carcinoma*`, `tumor*`, `tumour*`, and `sarcoma*`. This deliberately includes plurals and related endings: `malignan*` includes malignant/malignancy/malignancies and `neoplas*` includes neoplasm/neoplasms/neoplastic/neoplasia. These stems broaden the search beyond just plurals. `tumour*` includes British spelling. Individual drug names are not truncated.

PubMed's Automatic Term Mapping may expand untagged queries, but field tags and phrase/wildcard searches change that behavior. We use explicit fields and endings rather than assume singular words retrieve every plural. Each run saves the server's translated query and warnings. Review those warnings, particularly phrases not found, before treating a search as final.

This is a lexical search, not a comprehensive systematic-review strategy. A paper mentioning only a cancer name not covered by these stems (for example, lymphoma) may be missed. If the team prefers broader concept retrieval, consider adding `OR "Neoplasms"[Mesh]` inside the cancer block. That changes eligibility for retrieval: a paper may qualify through indexing even without a listed cancer word in its title/abstract/keywords. Do not add it silently after freezing the protocol.

The words GLP-1 also retrieve endogenous hormone/receptor and basic-science literature, not only drug exposure studies. A broad search does not establish relevance, causality, or an association with cancer. Tirzepatide is retained exactly as requested; decide and document the scope of multi-receptor agents and non-drug research before screening.

## Setup

Requirements: R >= 4.1, Bash, an internet connection, and Rscript available on PATH. Run commands from this folder. Setup installs packages into a project-local renv environment; it does not require Python.

```bash
Rscript scripts/setup.R
Rscript tests/test_parser.R
Rscript tests/test_sites.R
Rscript tests/test_workflow.R
export NCBI_EMAIL='your-real-email@example.edu'
# Optional: do not put API keys in source files or Git.
# export NCBI_API_KEY='your-key'
bash update_data.sh config/query.txt data 5
```

The last command is a five-record smoke test, not the complete dataset. Use a full run after reviewing the pilot:

```bash
bash update_data.sh config/query.txt data
```

Use the printed run path when referring to outputs. The script makes a unique run directory so a pilot cannot overwrite full-run outputs. Inspect `manifest.json`: `pilot_mode` must be false for the complete search. Share `renv.lock`, `.Rprofile`, and `renv/activate.R` with teammates after setup; they run the same setup script to restore the environment. Do not commit API keys, the installed library, or raw abstracts by default.

## Collection and deduplication

1. ESearch returns the matching PMIDs and total count. Save its complete response, exact query, query translation, and UTC timestamp.
2. Remove duplicate PMIDs before EFetch. Verify the unique count matches the reported total. A mismatch fails the run instead of producing a partial dataset.
3. Download missing records in batches of 100. Requests are sequential, separated by at least 0.55 seconds, with timeouts and bounded retries for transient failures. Do not run simultaneous copies behind one IP.
4. Verify each returned PMID set before caching individual XML records. An incomplete batch fails the run. Rerunning reuses completed files.
5. Parse one row per PMID using `purrr::map()` and `list_rbind()`. Deduplicate again defensively and check against selected PMIDs.
6. Save dashboard tables, data-quality counts, a run manifest, and R session information.

ESearch has a 10,000-record PubMed retrieval limit. This implementation conservatively stops at 10,000 matches (requests at most 9,999 IDs) rather than silently losing records. If reached, revise the collector to split the search by publication date (and deduplicate across overlapping partitions), or use NCBI EDirect. This version does not automatically implement that partitioning.

PMID deduplication removes duplicate records, not multiple papers from the same underlying study. Dashboard counts must be described as article counts.

## Caching and updates

`data/cache/PMID.xml` retains the original fetched record. Repeating a search downloads only newly encountered PMIDs; it does not refresh changed abstracts, affiliations, or indexing for existing PMIDs. The output includes the cache timestamp so this is visible. For a fresh metadata snapshot, use a NEW output directory, for example `data-refresh-20261201`. Copy the prior `review.csv` into that directory before building if you want to retain decisions. Do not overwrite older runs. A search date and a record's cached retrieval date are different quantities.

## Screening decisions

All search matches appear in `articles.csv` and `dashboard_candidates.csv`. They are not automatically included studies. On the first run, the program creates an empty `data/review.csv`; it NEVER rewrites that file afterward. `screening_new.csv` lists PMIDs not already in review.csv.

Add new PMID rows to `review.csv` with the following columns (keep PMIDs as text):

```csv
pmid,decision,reason
12345678,include,Addresses the project question
23456789,exclude,Incidental mention only
34567890,pending,
```

The example IDs above are illustrative, not screening decisions for real papers. Valid decisions are `include`, `exclude`, and `pending` (blank is also treated as pending). Duplicate/missing review PMIDs and invalid decisions fail validation. Do not replace an existing review.csv with a new screening file: append only unseen PMIDs so earlier decisions are preserved.

After editing review.csv, rebuild locally without another API call:

```bash
Rscript scripts/build.R data data/runs/YOUR_RUN_DIRECTORY
```

`dashboard_reviewed.csv` contains only explicitly included articles and may initially be empty. If the team chooses no screening, use the candidates table and label the product as a map of search results, not a reviewed evidence set. This differs from the proposal's commitment to screening.

## Output data dictionary

| Column | Definition and limitation |
|---|---|
| pmid | Unique PubMed identifier, stored as text. |
| title, link | Full extracted title including inline text; PubMed record URL. |
| publication_year | Journal issue year; fallback to first year in MedlineDate, then ArticleDate. Not necessarily first online publication year. |
| year_source | Which date field supplied the year. No submission/acceptance/indexing dates are substituted. |
| journal | Journal title; may be missing for book records. |
| record_type | PubmedArticle or PubmedBookArticle. |
| first_author | First listed author, including collective authors. Not necessarily the corresponding author. |
| first_author_affiliation | All affiliations attached to the first listed author, separated by ` | `. Never borrowed from another author. |
| first_author_country | Country/region names matched by a small explicit-name dictionary. Multiple matches are retained. Unknown is blank. This is not nationality or study location. |
| country_method | Documents the dictionary approach. Match coverage and precision need checking. |
| cancer_site | Standardized organ/site labels separated by ` | `. Missing means no site identified. |
| cancer_type_mentions | Compatibility field: same site labels, or Unclassified when no site is identified. |
| site_classification_status | Reason group for identified/unidentified sites; see below. |
| histology_mentions | Separately detected histology words, such as melanoma or lymphoma. These do not assign an organ by themselves. |
| overall_cancer_wording | True if explicit overall/all-cancer wording appears, even if sites are also identified. Not a confirmed study-scope label. |
| cancer_site_rule_version | organ-site-v2. |
| cancer_type_evidence | The matched text/MeSH descriptors behind the automatic labels. Background statements and negated statements can still match. |
| study_design_indexed | Selected Publication Types, possibly more than one. Missing labels remain unspecified; this is not a complete design classifier. |
| publication_types | All PubMed Publication Types, preserved verbatim. |
| mesh_terms, abstract | Source text retained for auditing; missing in some records. |
| record_cached_at_utc | Timestamp of cached XML, not publication or latest indexing date. |
| decision, reason | Human screening fields in dashboard tables only. |

Country matching is deliberately incomplete. It does not infer the United States from a state abbreviation or guess countries from cities. Country words inside institution names can still create false positives; inspect the raw affiliation before presenting a country analysis. The dictionary includes regional labels such as Hong Kong and Taiwan; label that filter Country/region of first-author affiliation.

## Organ/site rules and their limits

The classifier handles site-before-disease expressions (breast carcinoma), explicit modifiers (pancreatic ductal adenocarcinoma), reverse expressions (cancer of the breast), and known-organ enumerations (breast, lung and prostate cancers). Hyphens are normalized. Selected exact MeSH descriptors supplement text matching. The full set of labels, synonyms, and MeSH mappings is in `R/cancer_sites.R`.

Cancer/tumor/neoplasm are connecting words, not output categories. Bare organ names never assign a site. For example, “lung function in cancer patients” does not assign Lung cancer. A standalone melanoma is not automatically Skin cancer, and a standalone sarcoma is not assigned to bone. Explicit “skin melanoma” can assign Skin cancer. Ambiguous standalone abbreviations such as BC, PC, RCC, and PDAC are not expanded.

Supported categories cover lung, breast, prostate, pancreas, colorectal, thyroid, liver, stomach, esophagus, kidney, bladder, ovary, endometrium/uterus, cervix, oral cavity, pharynx, larynx, head/neck, brain/CNS, skin, gallbladder, bile duct, small intestine, anus, testis, penis, vulva, vagina, adrenal, bone, and soft tissue. Colorectal and endometrial/uterine are deliberately grouped. When a specific oral/pharyngeal/laryngeal subsite is identified, a broader Head and neck label is suppressed to reduce redundant labels.

Each match has a source (title, abstract, or MeSH) and a matched expression. MeSH can mention a benign neoplasm; text can be a background statement or negated result. This is a site-mention classifier, NOT a malignancy validator, primary-site adjudicator, or study-population classifier. “Breast cancer with lung metastases” assigns Breast cancer, not Lung cancer from the metastasis phrase alone. Complex descriptions of secondary tumors still need review. Shared-list parsing covers simple enumerations only, not arbitrary prose. Do not interpret increased coverage as verified accuracy.

No-site records receive one of these status messages (not cancer categories):

- `No site identified; abstract unavailable`: title/MeSH did not identify a site and the abstract is unavailable.
- `Histology mentioned; no site identified`: a histology term is detected but not linked to a recognized site.
- `Overall-cancer wording; no site identified`: explicit overall/all-cancer wording is present, but no site matched.
- `Unclassified; no site matched`: remaining unresolved records.

These categories do NOT prove a paper lacks a site. The separate `overall_cancer_wording` flag and `histology_mentions` field preserve overlapping signals even when the status reports only one reason. We intentionally do not label all unmatched records “Unspecified cancer site”, which would confuse missing detection with confirmed unspecified disease.

Publication types are useful for RCT/review/meta-analysis filters, but absence of a type is not evidence of absence. New records may lack indexing. Do not infer cohort, case-control, or cross-sectional design from an unspecified publication type. The UI label should be PubMed publication type (design proxy).

`article_cancer_sites.csv` is the preferred long table: one row per PMID and identified site, with columns `pmid` and `cancer_site`. Unclassified records are excluded from this table but retained in articles.csv. `article_cancer_mentions.csv` is a compatibility copy with the older column name. `cancer_site_evidence.csv` stores PMID/site/source/matched-text rows. `site_classification_summary.csv` counts status groups; `unclassified_sites.csv` contains all records with no identified site for inspection. Join to the selected article table and count distinct PMIDs. Multi-label counts can sum to more than the total number of articles. Handle country multi-label values similarly rather than treating a combined value as a single country.

## Reading results in Shiny

```r
# Run once when loading the app, not on each filter change.
articles <- readr::read_csv(
  "data/runs/YOUR_RUN_DIRECTORY/dashboard_reviewed.csv",
  col_types = readr::cols(pmid = readr::col_character())
)
# Filter articles using dashboard inputs. Use the long cancer table for
# multi-label selection and count dplyr::n_distinct(pmid).
```

The UI should show the search date, number of pending records, missing-data counts, and the automatic-label limitations. Keep API calls outside the reactive dashboard. This pipeline is the data backend; the Shiny interface is a separate step.

## Programming paradigms

- Functional programming: `parse_article()` transforms one XML record into one row. `map()` applies it to each record; `list_rbind()` combines rows. Rule dictionaries are also mapped over without copying parsing logic.
- Command-line programming: the Bash entry point takes a query file, output directory, and optional pilot limit; validates inputs; creates an isolated run directory; runs retrieval and transformation in order; logs both stages; and propagates failure using `set -euo pipefail`. It is more than opening R from a terminal.

Parallel computing is unnecessary at this scale and complicates shared API rate limits. Keep API calls sequential.

## References

- PubMed search syntax, field tags, and wildcards: https://pubmed.ncbi.nlm.nih.gov/help/
- NLM wildcard update: https://www.nlm.nih.gov/pubs/techbull/mj24/mj24_pubmed_wildcard.html
- E-utilities parameters and retrieval limits: https://www.ncbi.nlm.nih.gov/books/NBK25499/
- NCBI request limits: https://support.nlm.nih.gov/kbArticle/?pn=KA-05510

Abstracts may be copyrighted. Keep raw text out of the public repository by default and link users to PubMed. The supplied .gitignore excludes data/ only; add any custom output directory to your repository's ignore rules before staging files.

## Upgrade without repeating the search

Keep v2 beside the original `pubmed-pipeline` folder and run from v2:

```bash
bash reclassify_sites.sh ../pubmed-pipeline/data ../pubmed-pipeline/data/runs/YOUR_PREVIOUS_RUN
```

The shell script creates a NEW site-v2 run under the original output directory, copies the exact selected-PMID list and search metadata, reads existing cached XML, and runs the updated parser. It makes no API requests and leaves old tables and review.csv unchanged. A pilot remains a pilot: the copied manifest retains pilot_mode. Search timestamps describe the original search, while built_at_utc describes this rebuild. The source run is recorded in reclassified_from.txt.

For first-time use without a cache, run setup and the normal update_data.sh command. Never point the reclassification script at a nonexistent cache.

## Interpretation notes: multiple sites and metastases

The current implementation is retained intentionally. Its target is **cancer-related organ/site mentions**, not primary cancer sites. Suggested dashboard filter title: **Cancer site mentioned**.

- **Multiple labels:** All recognized sites across title, abstract, and selected MeSH descriptors are combined and deduplicated. The classifier does not select a main cancer, prioritize title matches, or distinguish the study question from background discussion. The documented head/neck subsite suppression still applies.
- **Counts:** A paper mentioning breast and lung cancer belongs to both categories. Count distinct PMIDs within each category and across the overall article set. Category counts and percentages need not sum to the overall total or 100%.
- **Metastatic-site ambiguity:** Bare organ names and the phrase “lung metastases” do not independently match a Lung cancer rule. Thus, for text alone, “breast cancer with lung metastases” returns Breast cancer. However, “secondary lung tumors originating from breast cancer” can return both Lung cancer and Breast cancer because “lung tumors” matches a rule. Additional MeSH matches may also assign a site. No rule interprets the direction of spread or reliably distinguishes primary from secondary tumors.
- **No metastasis exclusion:** The code does not automatically exclude metastatic papers or add a metastasis-ambiguity flag. Words such as “metastatic” do not establish that the following site is secondary. These are documented limitations, not implemented corrections.
- **Other context limits:** Negated findings, background mentions, benign neoplasms, and some secondary-site descriptions can receive labels. Unmatched synonyms, abbreviations, unusual wording, and missing metadata can leave a record unclassified. Unclassified does not mean that the paper contains no cancer-site information.
- **Auditability:** `cancer_site_evidence.csv` retains source and matched expressions. These are evidence for the rule match, not proof of the paper's disease focus or full contextual interpretation. No manual classification-accuracy estimate is available.

Suggested short dashboard note:

> Cancer-site labels are assigned automatically from titles, abstracts, and selected PubMed MeSH terms. A paper may have multiple labels. Labels indicate site mentions and do not distinguish primary cancer from metastatic involvement or background discussion. Counts represent unique articles within each category; categories may overlap. Unclassified records may still contain site information that the rules did not recognize.
