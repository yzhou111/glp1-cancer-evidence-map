# Shared functions. No API calls occur when this file is sourced.
suppressPackageStartupMessages({
  library(httr2); library(xml2); library(purrr); library(dplyr)
  library(readr); library(stringr); library(jsonlite)
})

# Each request is sequential and conservatively limited to <= 2 requests/second.
# Do not run several copies concurrently behind the same IP address.
api_get <- function(endpoint, params) {
  Sys.sleep(0.55)
  params <- c(params, list(tool = "glp1_cancer_course_project"))
  if (nzchar(Sys.getenv("NCBI_EMAIL"))) params$email <- Sys.getenv("NCBI_EMAIL")
  if (nzchar(Sys.getenv("NCBI_API_KEY"))) params$api_key <- Sys.getenv("NCBI_API_KEY")
  req <- request(paste0("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/", endpoint, ".fcgi"))
  req <- do.call(req_url_query, c(list(req), params))
  req |> req_timeout(90) |> req_retry(max_tries = 5) |> req_perform()
}

# Return NA for an absent/empty XML element; preserve inline title text.
node_text <- function(node, path) {
  value <- xml_text(xml_find_first(node, path), trim = TRUE)
  if (is.na(value) || !nzchar(value)) NA_character_ else str_squish(value)
}
texts <- function(node, path) {
  unique(str_squish(xml_text(xml_find_all(node, path))))
}
join_values <- function(x) {
  x <- unique(x[!is.na(x) & nzchar(x)])
  if (length(x)) paste(x, collapse = " | ") else NA_character_
}

# A deliberately conservative country dictionary, not a geocoder.
# Match explicit country names only; never infer from cities, email domains,
# hospital names, or journal publication country. Unknown countries remain NA.
country_rules <- c(
  "United States" = "\\b(united states(?: of america)?|u\\.s\\.a\\.?|usa)\\b",
  "United Kingdom" = "\\b(united kingdom|uk|england|scotland|wales|northern ireland)\\b",
  "China" = "\\b(china|people'?s republic of china)\\b",
  "Taiwan" = "\\btaiwan\\b", "Hong Kong" = "\\bhong kong\\b",
  "South Korea" = "\\b(south korea|republic of korea)\\b",
  "Canada" = "\\bcanada\\b", "Australia" = "\\baustralia\\b",
  "New Zealand" = "\\bnew zealand\\b", "Japan" = "\\bjapan\\b",
  "India" = "\\bindia\\b", "Germany" = "\\bgermany\\b",
  "France" = "\\bfrance\\b", "Italy" = "\\bitaly\\b",
  "Spain" = "\\bspain\\b", "Portugal" = "\\bportugal\\b",
  "Netherlands" = "\\bnetherlands\\b", "Belgium" = "\\bbelgium\\b",
  "Switzerland" = "\\bswitzerland\\b", "Austria" = "\\baustria\\b",
  "Sweden" = "\\bsweden\\b", "Denmark" = "\\bdenmark\\b",
  "Norway" = "\\bnorway\\b", "Finland" = "\\bfinland\\b",
  "Poland" = "\\bpoland\\b", "Greece" = "\\bgreece\\b",
  "Ireland" = "\\brepublic of ireland\\b",
  "Turkey" = "\\b(turkey|türkiye)\\b", "Israel" = "\\bisrael\\b",
  "Iran" = "\\biran\\b", "Saudi Arabia" = "\\bsaudi arabia\\b",
  "Brazil" = "\\bbrazil\\b", "Mexico" = "\\bmexico\\b",
  "Argentina" = "\\bargentina\\b", "South Africa" = "\\bsouth africa\\b",
  "Egypt" = "\\begypt\\b", "Singapore" = "\\bsingapore\\b"
)
match_country <- function(affiliation) {
  if (is.na(affiliation)) return(NA_character_)
  # Remove emails to avoid matching country strings in email addresses.
  clean <- str_remove_all(affiliation, "\\S+@\\S+")
  join_values(names(country_rules)[map_lgl(country_rules, ~ str_detect(clean, regex(.x, ignore_case = TRUE)))])
}

source("R/cancer_sites.R")
source("R/revised_rules.R")

# Use only assigned Publication Types, not abstract-based design inference.
design_label <- function(pt) {
  keep <- c("Randomized Controlled Trial", "Controlled Clinical Trial", "Clinical Trial",
    "Clinical Trial, Phase I", "Clinical Trial, Phase II", "Clinical Trial, Phase III",
    "Clinical Trial, Phase IV", "Observational Study", "Comparative Study",
    "Case Reports", "Meta-Analysis", "Systematic Review", "Review")
  value <- join_values(intersect(pt, keep))
  if (is.na(value)) "Not specified in PubMed publication types" else value
}

# Parse a single PubmedArticle or PubmedBookArticle into one row.
parse_article <- function(record) {
  book <- xml_name(record) == "PubmedBookArticle"
  base <- if (book) "./BookDocument" else "./MedlineCitation"
  article <- if (book) base else paste0(base, "/Article")
  pmid <- node_text(record, paste0(base, "/PMID"))
  title <- node_text(record, paste0(article, "/ArticleTitle"))
  # Preserve repeated words/sections when counting occurrences; omit XML labels.
  sections <- xml_text(xml_find_all(record,paste0(article,"/Abstract/AbstractText")),trim=TRUE)
  abstract <- if(length(sections) && any(nzchar(str_trim(sections)))) paste(sections,collapse="\n") else NA_character_
  mesh <- texts(record, "./MedlineCitation/MeshHeadingList/MeshHeading/DescriptorName")
  pt <- texts(record, paste0(article, "/PublicationTypeList/PublicationType"))
  first <- xml_find_first(record, paste0(article, "/AuthorList/Author[1]"))
  author <- node_text(first, "./CollectiveName")
  if (is.na(author)) author <- join_values(c(node_text(first, "./ForeName"), node_text(first, "./LastName")))
  affiliation <- join_values(texts(first, "./AffiliationInfo/Affiliation"))
  pubdate <- if (book) paste0(base, "/Book/PubDate") else paste0(article, "/Journal/JournalIssue/PubDate")
  year_raw <- node_text(record, paste0(pubdate, "/Year"))
  year_source <- "Journal/Book PubDate Year"
  if (is.na(year_raw)) {
    year_raw <- node_text(record, paste0(pubdate, "/MedlineDate")); year_source <- "MedlineDate (first year)"
  }
  if (is.na(year_raw)) {
    year_raw <- node_text(record, paste0(article, "/ArticleDate/Year")); year_source <- "ArticleDate fallback"
  }
  year <- suppressWarnings(as.integer(str_extract(year_raw, "\\b[12][0-9]{3}\\b")))
  if (is.na(year)) year_source <- NA_character_
  journal <- node_text(record, paste0(article, "/Journal/Title"))
  original_country <- match_country(affiliation)
  country <- resolve_country(affiliation, original_country)
  classification <- classify_cancer_sites(title, abstract)
  types <- classification$sites
  ev <- classification$evidence
  evidence <- if (nrow(ev)) paste0(ev$cancer_site, " [", ev$source, "]: ", ev$matched_text) else character()
  tibble(pmid = pmid, title = title, link = paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid, "/"),
    publication_year = year, year_source = year_source, journal = journal,
    record_type = xml_name(record), first_author = author, first_author_affiliation = affiliation,
    first_author_country = country$country,
    country_before_fallback = original_country, country_method = country$method,
    country_evidence = country$evidence,
    country_filled_by_fallback = is.na(original_country) && !is.na(country$country),
    cancer_type_mentions = if (length(types)) join_values(types) else "Unclassified",
    cancer_site = join_values(types), site_classification_status = classification$status,
    cancer_site_rule_version = "organ-site-v3-text-only", overall_cancer_wording = classification$overall,
    histology_mentions = join_values(classification$histology),
    cancer_type_evidence = join_values(evidence), study_design_indexed = design_label(pt),
    publication_types = join_values(pt), mesh_terms = join_values(mesh), abstract = abstract)
}
