# Search once per run; deduplicate before EFetch; cache each PMID separately.
source("R/helpers.R")
a <- commandArgs(trailingOnly = TRUE)
stopifnot(length(a) == 4)
query_file <- a[1]; out <- a[2]; run <- a[3]; limit <- as.integer(a[4])
stopifnot(!is.na(limit), limit >= 0)
if (!nzchar(Sys.getenv("NCBI_EMAIL"))) message("NCBI_EMAIL is unset; set a contact email for regular use.")
cache <- file.path(out, "cache")
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
query <- paste(readLines(query_file, warn = FALSE), collapse = " ")
writeLines(query, file.path(run, "query.txt"))
response <- api_get("esearch", list(db = "pubmed", term = query, retmode = "json", retmax = 9999, sort = "pub_date"))
writeLines(resp_body_string(response), file.path(run, "esearch.json"))
s <- resp_body_json(response, simplifyVector = TRUE)
if (!is.null(s$error)) stop(s$error)
s <- s$esearchresult
if (!is.null(s$errorlist)) stop("ESearch reported errors. Inspect esearch.json.")
if (!is.null(s$warninglist)) warning("ESearch returned warnings; review esearch.json and query translation.")
count <- as.integer(s$count)
if (is.na(count)) stop("Missing search count.")
if (count > 9999) stop("10,000 or more matches. Split the query by publication date or use EDirect; do not silently truncate.")
raw_ids <- as.character(unlist(s$idlist, use.names = FALSE))
ids <- unique(raw_ids) # First PMID deduplication, before downloading.
if (length(ids) != count) stop("Returned unique PMID count differs from search count. Inspect esearch.json.")
all_ids <- ids
if (limit > 0) ids <- head(ids, limit)
writeLines(all_ids, file.path(run, "all_search_pmids.txt"))
writeLines(ids, file.path(run, "selected_pmids.txt"))
manifest <- list(started_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
 query = query, query_translation = s$querytranslation, search_count = count,
 selected_count = length(ids), pilot_mode = limit > 0,
 duplicate_search_pmids_removed = length(raw_ids) - length(all_ids),
 status = "fetching", cache_policy = "Reuse PMID XML indefinitely; see cache mtime for original fetch time.")
write_json(manifest, file.path(run, "manifest.json"), auto_unbox = TRUE, pretty = TRUE)
if (!length(ids)) stop("Zero matches. Search files saved; no article table generated.")
missing <- ids[!file.exists(file.path(cache, paste0(ids, ".xml")))]
message("Search matches: ", count, "; selected: ", length(ids), "; to download: ", length(missing))
batches <- split(missing, ceiling(seq_along(missing) / 100))
walk(batches, function(batch) {
  response <- api_get("efetch", list(db = "pubmed", id = paste(batch, collapse = ","), retmode = "xml"))
  xml <- read_xml(resp_body_string(response))
  errors <- xml_find_all(xml, ".//ERROR")
  if (length(errors)) stop(paste(xml_text(errors), collapse = " "))
  records <- xml_find_all(xml, "./PubmedArticle | ./PubmedBookArticle")
  got <- map_chr(records, ~ node_text(.x, "./MedlineCitation/PMID | ./BookDocument/PMID"))
  if (anyNA(got) || anyDuplicated(got) || !setequal(got, batch)) stop("EFetch returned an unexpected PMID set; stopping.")
  walk2(records, got, function(record, id) {
    dest <- file.path(cache, paste0(id, ".xml"))
    tmp <- tempfile(tmpdir = cache, fileext = ".xml")
    write_xml(record, tmp)
    if (!file.rename(tmp, dest)) stop("Could not write cache: ", dest)
  })
  message("Downloaded batch of ", length(batch), " articles.")
})
manifest$status <- "fetched"
manifest$newly_downloaded <- length(missing)
manifest$reused_from_cache <- length(ids) - length(missing)
write_json(manifest, file.path(run, "manifest.json"), auto_unbox = TRUE, pretty = TRUE)
writeLines(capture.output(sessionInfo()), file.path(run, "session-info.txt"))
