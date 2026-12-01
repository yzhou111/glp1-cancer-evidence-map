# Run from the pubmed-pipeline-v2 directory
# Usage: Rscript scripts/check_data.R data/runs/RUN_DIRECTORY

args <- commandArgs(trailingOnly = TRUE)

if (length(args) != 1L) {
  stop(
    "Usage: Rscript scripts/check_data.R data/runs/RUN_DIRECTORY"
  )
}

run_dir <- args[1]
articles_file <- file.path(run_dir, "articles.rds")

if (!file.exists(articles_file)) {
  stop("articles.rds was not found in: ", run_dir)
}

if (!file.exists(file.path(run_dir, "manifest.json"))) {
  stop("manifest.json was not found in: ", run_dir)
}

articles <- readRDS(articles_file)

manifest <- jsonlite::read_json(
  file.path(run_dir, "manifest.json"),
  simplifyVector = TRUE
)

manifest[c(
  "started_at_utc",
  "search_count",
  "selected_count",
  "pilot_mode",
  "status"
)]

# Treat NA and empty strings as missing.
is_missing <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

checks <- data.frame(
  check = c(
    "Full run completed",
    "Article count matches search count",
    "No missing PMIDs",
    "No duplicate PMIDs",
    "All titles present",
    "Links match PMIDs"
  ),
  passed = c(
    identical(manifest$pilot_mode, FALSE) &&
      identical(manifest$status, "complete"),
    
    nrow(articles) == as.integer(manifest$search_count),
    
    !any(is_missing(articles$pmid)),
    
    anyDuplicated(articles$pmid) == 0,
    
    !any(is_missing(articles$title)),
    
    all(
      articles$link ==
        paste0("https://pubmed.ncbi.nlm.nih.gov/", articles$pmid, "/"),
      na.rm = FALSE
    )
  )
)

checks

# check missingness and cancer sites
fields <- c(
  "title",
  "abstract",
  "publication_year",
  "journal",
  "first_author_affiliation",
  "first_author_country",
  "cancer_site"
)

missing_summary <- data.frame(
  field = fields,
  missing_n = vapply(
    articles[fields],
    function(x) sum(is_missing(x)),
    integer(1)
  )
)

missing_summary$missing_pct <- round(
  100 * missing_summary$missing_n / nrow(articles),
  1
)

missing_summary

# check site status and study design
site_status <- as.data.frame(
  table(articles$site_classification_status),
  stringsAsFactors = FALSE
)
names(site_status) <- c("status", "articles")

site_status

table(
  articles$study_design_indexed,
  useNA = "ifany"
)

sort(table(articles$publication_year, useNA = "ifany"))

# draft a report from the automated checks
missing_lines <- sprintf(
  "| %s | %d | %.1f%% |",
  missing_summary$field,
  missing_summary$missing_n,
  missing_summary$missing_pct
)

check_lines <- sprintf(
  "| %s | %s |",
  checks$check,
  ifelse(
    is.na(checks$passed),
    "Not determined",
    ifelse(checks$passed, "Passed", "Needs investigation")
  )
)

status_lines <- sprintf(
  "| %s | %d |",
  site_status$status,
  site_status$articles
)

all_checks_passed <- all(checks$passed %in% TRUE)

notes <- c(
  "# PubMed Data Check",
  "",
  "## Run summary",
  "",
  paste0("- Report date: ", format(Sys.Date(), "%Y-%m-%d")),
  paste0("- Search time: ", manifest$started_at_utc),
  paste0("- Run folder: ", basename(run_dir)),
  paste0("- Articles found: ", manifest$search_count),
  paste0("- Articles processed: ", nrow(articles)),
  paste0("- Pilot run: ", manifest$pilot_mode),
  paste0("- Run status: ", manifest$status),
  "",
  "## Automated checks",
  "",
  "| Check | Result |",
  "|---|---|",
  check_lines,
  "",
  if (all_checks_passed) {
    "All checks above passed."
  } else {
    "Some checks need follow-up. See the table above."
  },
  "",
  "## Missing values",
  "",
  "| Field | Missing | Percentage |",
  "|---|---:|---:|",
  missing_lines,
  "",
  "A blank value means the pipeline did not extract or assign it.",
  "The information may still be available in the article.",
  "",
  "## Cancer-site labels",
  "",
  "| Status | Articles |",
  "|---|---:|",
  status_lines,
  "",
  "A paper can have more than one cancer-site label.",
  "Labels reflect mentions in the title, abstract, or MeSH terms.",
  "They do not distinguish primary cancer from metastatic involvement.",
  "Background mentions can also receive a label.",
  "",
  "## Team review",
  "",
  "Manual review is pending. We plan to review all articles,",
  "starting with missing fields and cancer sites the rules did not identify.",
  "We will also check existing labels and record any corrections.",
  "",
  "Files for review:",
  "",
  "- `articles.csv`: all articles and extracted fields.",
  "- `unclassified_sites.csv`: articles without a cancer-site label.",
  "- `cancer_site_evidence.csv`: the text or MeSH term behind each label.",
  "",
  "Keep the original files unchanged. Record corrections in a separate",
  "table with the PMID, field, corrected value, source, reviewer, and date.",
  "Leave values unknown when the available information is not enough.",
  "",
  "## Next steps",
  "",
  "Share the CSV files with the team, agree on corrections, and update",
  "the dashboard data after review."
)

# add Quarto metadata to the report
qmd_content <- c(
  "---",
  'title: "PubMed Data Checks"',
  'author: "Yiyi Zhou"',
  paste0('date: "', format(Sys.Date(), "%Y-%m-%d"), '"'),
  "format:",
  "  pdf:",
  "    toc: true",
  "    geometry: margin=1in",
  "    fontsize: 11pt",
  "---",
  "",
  notes[-1]
)

notes_path <- "RUN_NOTES.qmd"

if (file.exists(notes_path)) {
  backup_path <- tempfile(
    pattern = "RUN_NOTES-backup-",
    tmpdir = run_dir,
    fileext = ".qmd"
  )
  
  if (!file.copy(notes_path, backup_path)) {
    stop("Could not back up the existing RUN_NOTES.qmd.")
  }
  
  message("Previous report backed up to: ", backup_path)
}

writeLines(qmd_content, notes_path)
# file.edit(notes_path)
message("Report saved to: ", normalizePath(notes_path))