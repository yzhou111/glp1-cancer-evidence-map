# Offline transformation: builds dashboard tables without calling PubMed.
# Usage: Rscript scripts/build.R data data/runs/RUN_DIRECTORY
source("R/helpers.R")
a <- commandArgs(trailingOnly = TRUE)
stopifnot(length(a) == 2)
out <- a[1]; run <- a[2]
ids <- readLines(file.path(run, "selected_pmids.txt"))
if (!length(ids)) stop("No selected PMIDs.")
articles <- map(ids, function(id) {
  path <- file.path(out, "cache", paste0(id, ".xml"))
  row <- parse_article(xml_root(read_xml(path)))
  if (is.na(row$pmid) || row$pmid != id) stop("Cached PMID does not match filename: ", id)
  row$record_cached_at_utc <- format(file.info(path)$mtime, tz = "UTC", usetz = TRUE)
  row
}) |> list_rbind()
removed <- nrow(articles) - n_distinct(articles$pmid)
articles <- distinct(articles, pmid, .keep_all = TRUE) # Second, defensive deduplication.
stopifnot(setequal(articles$pmid, ids))
write_csv(articles, file.path(run, "articles.csv"), na = "")
saveRDS(articles, file.path(run, "articles.rds"))

# Only actual organ/site labels enter the site filter table; unknown is not a site.
cancer_long <- map(seq_len(nrow(articles)), function(i) {
  sites <- if (is.na(articles$cancer_site[i])) character() else str_split(articles$cancer_site[i], fixed(" | "))[[1]]
  tibble(pmid=rep(articles$pmid[i],length(sites)), cancer_site=sites)
}) |> list_rbind() |> distinct()
write_csv(cancer_long, file.path(run, "article_cancer_sites.csv"))
# Keep a backwards-compatible long table, using the updated organ/site labels.
write_csv(rename(cancer_long,cancer_type_mention=cancer_site), file.path(run,"article_cancer_mentions.csv"))
evidence <- map(seq_len(nrow(articles)), function(i) {
  mesh <- if(is.na(articles$mesh_terms[i])) character() else str_split(articles$mesh_terms[i],fixed(" | "))[[1]]
  ev <- classify_cancer_sites(articles$title[i],articles$abstract[i],mesh)$evidence
  mutate(ev,pmid=rep(articles$pmid[i],nrow(ev)),.before=1)
}) |> list_rbind()
write_csv(evidence,file.path(run,"cancer_site_evidence.csv"))
write_csv(count(articles,site_classification_status,name="articles"),file.path(run,"site_classification_summary.csv"))
write_csv(filter(articles,is.na(cancer_site)) |> select(pmid,title,link,site_classification_status,histology_mentions,abstract,mesh_terms),
          file.path(run,"unclassified_sites.csv"),na="")

# Never overwrite human screening decisions. New rows go to a separate file.
review_path <- file.path(out, "review.csv")
empty_review <- tibble(pmid = character(), decision = character(), reason = character())
if (!file.exists(review_path)) write_csv(empty_review, review_path)
review <- read_csv(review_path, col_types = cols(.default = col_character()), show_col_types = FALSE)
if (!all(c("pmid", "decision", "reason") %in% names(review))) stop("review.csv needs pmid, decision, reason columns.")
if (anyNA(review$pmid) || anyDuplicated(review$pmid)) stop("Missing or duplicate PMIDs in review.csv.")
if (any(!is.na(review$decision) & !review$decision %in% c("include", "exclude", "pending"))) stop("Decisions must be include, exclude, pending, or blank.")
new_rows <- articles |> select(pmid, title, link) |> anti_join(review, by = "pmid") |>
  mutate(decision = "pending", reason = NA_character_)
write_csv(new_rows, file.path(run, "screening_new.csv"), na = "")
candidates <- articles |> left_join(select(review, pmid, decision, reason), by = "pmid") |>
  mutate(decision = coalesce(decision, "pending"))
write_csv(candidates, file.path(run, "dashboard_candidates.csv"), na = "")
write_csv(filter(candidates, decision == "include"), file.path(run, "dashboard_reviewed.csv"), na = "")
qa <- tibble(metric = c("articles", "duplicates_removed_after_parse", "missing_abstract", "missing_year", "missing_journal",
 "missing_first_author_affiliation", "unmatched_first_author_country", "unclassified_cancer_mentions", "included", "pending"),
 value = c(nrow(articles), removed, sum(is.na(articles$abstract)), sum(is.na(articles$publication_year)), sum(is.na(articles$journal)),
 sum(is.na(articles$first_author_affiliation)), sum(is.na(articles$first_author_country)), sum(articles$cancer_type_mentions == "Unclassified"),
 sum(candidates$decision == "include"), sum(candidates$decision == "pending")))
write_csv(qa, file.path(run, "quality_summary.csv"))
manifest <- read_json(file.path(run, "manifest.json"), simplifyVector = TRUE)
manifest$status <- "complete"
manifest$cancer_site_rule_version <- "organ-site-v2"
manifest$built_at_utc <- format(Sys.time(), tz = "UTC", usetz = TRUE)
manifest$duplicates_removed_after_parse <- removed
write_json(manifest, file.path(run, "manifest.json"), auto_unbox = TRUE, pretty = TRUE)
print(qa)
