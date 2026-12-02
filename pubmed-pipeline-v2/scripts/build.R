# Build filtered dashboard tables from cached XML; no API calls.
# Usage: Rscript scripts/build.R OUTPUT_DIRECTORY RUN_DIRECTORY
source("R/helpers.R")
a <- commandArgs(trailingOnly=TRUE)
stopifnot(length(a)==2)
out <- a[1]; run <- a[2]
manifest_path <- file.path(run,"manifest.json")
manifest <- read_json(manifest_path,simplifyVector=TRUE)
manifest$status <- "building"
write_json(manifest,manifest_path,auto_unbox=TRUE,pretty=TRUE)
ids <- unique(readLines(file.path(run,"selected_pmids.txt")))
if(!length(ids)) stop("No selected PMIDs.")
message("Parsing ",length(ids)," cached records with ",RULE_VERSION)
parsed <- map(ids,function(id) {
  path <- file.path(out,"cache",paste0(id,".xml"))
  row <- parse_article(xml_root(read_xml(path)))
  if(is.na(row$pmid) || row$pmid!=id) stop("Cache PMID mismatch: ",id)
  row$record_cached_at_utc <- format(file.info(path)$mtime,tz="UTC",usetz=TRUE)
  row
}) |> list_rbind()
duplicates <- nrow(parsed)-n_distinct(parsed$pmid)
parsed <- distinct(parsed,pmid,.keep_all=TRUE)
stopifnot(setequal(parsed$pmid,ids), nrow(parsed)==as.integer(manifest$selected_count))
parsed <- apply_article_rules(parsed)
# Save the audit BEFORE filtering, so no discarded record disappears silently.
write_csv(parsed,file.path(run,"articles_before_filters.csv"),na="")
saveRDS(parsed,file.path(run,"articles_before_filters.rds"))
write_csv(select(parsed,pmid,title,cancer_mentions_title,cancer_mentions_abstract,
 cancer_mentions_total,cancer_term_counts,passes_title_rule,passes_frequency_rule,
 retained_by_rules,exclusion_reason),file.path(run,"filter_audit.csv"),na="")
write_csv(filter(parsed,!retained_by_rules),file.path(run,"excluded_articles.csv"),na="")
# Apply the team's explicit title rule and frequency rule to the final table.
articles <- parsed |> filter(!is.na(title),cancer_mentions_total >= MIN_CANCER_MENTIONS)
write_csv(articles,file.path(run,"articles.csv"),na="")
saveRDS(articles,file.path(run,"articles.rds"))

empty_sites <- tibble(pmid=character(),cancer_site=character())
cancer_long <- bind_rows(empty_sites,map(seq_len(nrow(articles)),function(i) {
  sites <- if(is.na(articles$cancer_site[i])) character() else str_split(articles$cancer_site[i],fixed(" | "))[[1]]
  tibble(pmid=rep(articles$pmid[i],length(sites)),cancer_site=sites)
}) |> list_rbind()) |> distinct()
write_csv(cancer_long,file.path(run,"article_cancer_sites.csv"))
write_csv(rename(cancer_long,cancer_type_mention=cancer_site),file.path(run,"article_cancer_mentions.csv"))
empty_evidence <- tibble(pmid=character(),cancer_site=character(),source=character(),matched_text=character())
evidence <- bind_rows(empty_evidence,map(seq_len(nrow(articles)),function(i) {
  ev <- classify_cancer_sites(articles$title[i],articles$abstract[i])$evidence
  mutate(ev,pmid=rep(articles$pmid[i],nrow(ev)),.before=1)
}) |> list_rbind())
stopifnot(all(evidence$source %in% c("title","abstract")))
write_csv(evidence,file.path(run,"cancer_site_evidence.csv"))
write_csv(count(articles,site_classification_status,name="articles"),file.path(run,"site_classification_summary.csv"))
write_csv(filter(articles,is.na(cancer_site)) |> select(pmid,title,link,site_classification_status,
 cancer_mentions_total,histology_mentions,abstract,mesh_terms),file.path(run,"unclassified_sites.csv"),na="")
write_csv(filter(parsed,country_filled_by_fallback) |> select(pmid,title,first_author_affiliation,
 country_before_fallback,first_author_country,country_method,country_evidence,retained_by_rules),
 file.path(run,"country_improvements.csv"),na="")

review_path <- file.path(out,"review.csv")
if(!file.exists(review_path)) write_csv(tibble(pmid=character(),decision=character(),reason=character()),review_path)
review <- read_csv(review_path,col_types=cols(.default=col_character()),show_col_types=FALSE)
if(!all(c("pmid","decision","reason") %in% names(review))) stop("review.csv needs pmid, decision, reason.")
if(anyNA(review$pmid) || anyDuplicated(review$pmid)) stop("Missing or duplicate review PMIDs.")
if(any(!is.na(review$decision) & !review$decision %in% c("include","exclude","pending"))) stop("Invalid review decision.")
write_csv(articles |> select(pmid,title,link) |> anti_join(review,by="pmid") |>
 mutate(decision="pending",reason=NA_character_),file.path(run,"screening_new.csv"),na="")
candidates <- articles |> left_join(select(review,pmid,decision,reason),by="pmid") |>
 mutate(decision=coalesce(decision,"pending"))
write_csv(candidates,file.path(run,"dashboard_candidates.csv"),na="")
write_csv(filter(candidates,decision=="include"),file.path(run,"dashboard_reviewed.csv"),na="")
# Existing include decisions do not override new automated eligibility rules.
write_csv(review |> filter(decision=="include") |> inner_join(
 select(filter(parsed,!retained_by_rules),pmid,exclusion_reason),by="pmid"),
 file.path(run,"previously_included_now_filtered.csv"),na="")

n_title <- sum(!parsed$passes_title_rule)
n_low <- sum(parsed$passes_title_rule & !parsed$passes_frequency_rule)
flow <- tibble(stage=c("Retrieved unique articles","Removed: missing title",
 "Removed: fewer than five occurrences (after title filter)","Retained articles"),
 articles=c(nrow(parsed),n_title,n_low,nrow(articles)))
stopifnot(nrow(parsed)==n_title+n_low+nrow(articles))
write_csv(flow,file.path(run,"filter_flow.csv"))
qa <- tibble(metric=c("retrieved_articles","retained_articles","duplicates_removed_after_parse",
 "missing_abstract","missing_year","missing_journal","missing_first_author_affiliation",
 "unmatched_first_author_country","unclassified_cancer_mentions","included","pending"),
 value=c(nrow(parsed),nrow(articles),duplicates,sum(is.na(articles$abstract)),sum(is.na(articles$publication_year)),
 sum(is.na(articles$journal)),sum(is.na(articles$first_author_affiliation)),sum(is.na(articles$first_author_country)),
 sum(is.na(articles$cancer_site)),sum(candidates$decision=="include"),sum(candidates$decision=="pending")))
write_csv(qa,file.path(run,"quality_summary.csv"))
manifest$status <- "complete"
manifest$rule_version <- RULE_VERSION
manifest$cancer_site_rule_version <- "organ-site-v3-text-only"
manifest$minimum_cancer_occurrences <- MIN_CANCER_MENTIONS
manifest$count_scope <- "Title plus abstract, total occurrences; no MeSH or keywords"
manifest$retrieved_count <- nrow(parsed)
manifest$retained_count <- nrow(articles)
manifest$excluded_missing_title <- n_title
manifest$excluded_low_frequency_after_title <- n_low
manifest$country_fills_all_retrieved <- sum(parsed$country_filled_by_fallback)
manifest$country_fills_retained <- sum(articles$country_filled_by_fallback)
manifest$duplicates_removed_after_parse <- duplicates
manifest$built_at_utc <- format(Sys.time(),tz="UTC",usetz=TRUE)
write_json(manifest,manifest_path,auto_unbox=TRUE,pretty=TRUE)
writeLines(capture.output(sessionInfo()),file.path(run,"build-session-info.txt"))
print(flow)
print(qa)
