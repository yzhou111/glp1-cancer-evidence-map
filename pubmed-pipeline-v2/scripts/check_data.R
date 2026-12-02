# Write a concise PDF-ready Quarto report. No API calls.
# Usage: Rscript scripts/check_data.R RUN_DIRECTORY [PREVIOUS_RUN_DIRECTORY]
suppressPackageStartupMessages({library(dplyr); library(readr); library(jsonlite)})
a <- commandArgs(trailingOnly=TRUE)
if(!length(a) || length(a)>2) stop("Usage: Rscript scripts/check_data.R RUN_DIRECTORY [PREVIOUS_RUN_DIRECTORY]")
run <- a[1]
m <- read_json(file.path(run,"manifest.json"),simplifyVector=TRUE)
if(is.null(m$rule_version)) stop("This report requires the revised build.R outputs.")
articles <- readRDS(file.path(run,"articles.rds"))
all_articles <- readRDS(file.path(run,"articles_before_filters.rds"))
evidence <- read_csv(file.path(run,"cancer_site_evidence.csv"),col_types=cols(.default=col_character()))
is_missing <- function(x) is.na(x) | trimws(as.character(x))==""
existing <- !is.na(all_articles$country_before_fallback)
checks <- tibble(check=c("Full run completed","Retrieved count matches search","Filter counts add up",
 "No missing or duplicate retained PMIDs","All retained titles present","All retained counts meet threshold",
 "Site evidence uses title/abstract only","Existing country values unchanged"),
 passed=c(identical(m$pilot_mode,FALSE)&&identical(m$status,"complete"),
 nrow(all_articles)==as.integer(m$search_count),
 nrow(all_articles)==m$excluded_missing_title+m$excluded_low_frequency_after_title+nrow(articles),
 !any(is_missing(articles$pmid))&&anyDuplicated(articles$pmid)==0,
 !any(is_missing(articles$title)),all(articles$cancer_mentions_total>=m$minimum_cancer_occurrences),
 all(evidence$source %in% c("title","abstract")),
 identical(all_articles$country_before_fallback[existing],all_articles$first_author_country[existing])))
write_csv(checks,file.path(run,"automated_checks.csv"))
fields <- c("abstract","publication_year","journal","first_author_affiliation","first_author_country","cancer_site")
missing <- tibble(field=c("Abstract","Publication year","Journal","First-author affiliation","First-author country","Cancer-site label"),
 n=vapply(articles[fields],function(x) sum(is_missing(x)),integer(1)))
missing$pct <- if(nrow(articles)) round(100*missing$n/nrow(articles),1) else NA_real_
write_csv(missing,file.path(run,"missing_summary.csv"))
flow <- read_csv(file.path(run,"filter_flow.csv"),show_col_types=FALSE)
comparison <- "The revised rules were applied to this run's downloaded records."
if(length(a)==2 && file.exists(file.path(a[2],"articles.rds"))) {
  previous <- readRDS(file.path(a[2],"articles.rds"))
  if(setequal(previous$pmid,all_articles$pmid)) {
    comparison <- paste0("The same ",nrow(previous)," articles were reprocessed; no new search was run. ",
      nrow(articles)," remain after the new filters.")
  } else {
    comparison <- "The input and previous final table contain different PMID sets; their counts are not a direct rule-only comparison."
  }
}
country_before <- sum(is.na(all_articles$country_before_fallback))
country_after <- sum(is.na(all_articles$first_author_country))
check_lines <- sprintf("| %s | %s |",checks$check,ifelse(is.na(checks$passed),"Unknown",ifelse(checks$passed,"Passed","Check needed")))
missing_lines <- sprintf("| %s | %d | %s |",missing$field,missing$n,ifelse(is.na(missing$pct),"N/A",paste0(missing$pct,"%")))
report <- c("---",'title: "PubMed Data Checks: Updated Rules"','author: "Yiyi Zhou"',
 paste0('date: "',format(Sys.Date(),"%Y-%m-%d"),'"'),"format:","  pdf:","    toc: false",
 "    geometry: margin=0.8in","    fontsize: 10pt","---","",
 "## Run summary","",comparison,"",
 paste0("- Original search: ",m$started_at_utc),paste0("- Rebuilt: ",m$built_at_utc),
 paste0("- Rules: `",m$rule_version,"`"),"",
 "## Updated rules","",
 "1. Match cancer sites from titles and abstracts only. Keep MeSH as reference data, but do not use it for matching.",
 paste0("2. Keep articles with at least ",m$minimum_cancer_occurrences," total cancer-term occurrences across title and abstract. Count repeated words, not distinct terms."),
 "3. Fill missing first-author countries from US abbreviations or state/address clues. Keep existing country values and save the evidence for each fill.",
 "4. Remove articles with missing titles before exporting the final table.","",
 "The counted prefixes are cancer, malignan, neoplas, carcinoma, tumor, tumour, and sarcoma. Only word-start matches count. The API query already uses [tiab]; the frequency filter runs locally after download.","",
 "## Article counts","","| Step | Articles |","|---|---:|",
 sprintf("| %s | %d |",flow$stage,flow$articles),"",
 "## Automated checks","","| Check | Result |","|---|---|",check_lines,"",
 "## Missing values in retained articles","","| Field | Missing | Percent |","|---|---:|---:|",missing_lines,"",
 "## Country updates","",
 paste0("Across all ",nrow(all_articles)," retrieved articles, missing countries fell from ",country_before,
 " to ",country_after,". The fallback filled ",sum(all_articles$country_filled_by_fallback),
 " records; ",sum(articles$country_filled_by_fallback)," of those remain after filtering."),"",
 "State-based fills are inferred and should be checked. Ambiguous state abbreviations require a ZIP code; Georgia requires an extra US address clue.","",
 "## Review files and next steps","",
 "Share articles.csv and cancer_site_evidence.csv. Use filter_audit.csv to check counts and exclusions, and country_improvements.csv to check country fills. Keep the earlier run unchanged.","",
 "The team reviewed the earlier output and requested these changes. The revised labels and country fills still need manual checking. The five-occurrence filter can remove relevant short abstracts. Cancer-site labels remain mentions, not confirmed primary sites.")
path <- "RUN_NOTES_UPDATED.qmd"
if(file.exists(path)) {
  backup <- tempfile("RUN_NOTES_UPDATED-backup-",tmpdir=run,fileext=".qmd")
  if(!file.copy(path,backup)) stop("Could not back up report.")
}
writeLines(report,path)
writeLines(report,file.path(run,"RUN_NOTES_UPDATED.qmd"))
message("Report saved: ",normalizePath(path))
print(checks)
