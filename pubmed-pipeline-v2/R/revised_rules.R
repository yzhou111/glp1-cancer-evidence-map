# Team rule update, 2026-12-01. Functions have no file or network side effects.
RULE_VERSION <- "text-only-min5-us-states-v3"
MIN_CANCER_MENTIONS <- 5L
# Total occurrences across title + abstract, not distinct words or unique types.
# Whole word prefixes mirror the cancer query; adenocarcinoma does not start
# with carcinoma and is not added to the frequency rule without a protocol change.
CANCER_TERM_PATTERN <- "\\b(?:cancer|malignan|neoplas|carcinoma|tumor|tumour|sarcoma)[[:alpha:]]*\\b"

count_cancer_terms <- function(text) {
  if (is.na(text) || !nzchar(text)) return(0L)
  as.integer(str_count(text, regex(CANCER_TERM_PATTERN, ignore_case = TRUE)))
}
term_count_evidence <- function(title, abstract) {
  text <- paste(na.omit(c(title, abstract)), collapse = "\n")
  hits <- str_extract_all(tolower(text), CANCER_TERM_PATTERN)[[1]]
  if (!length(hits)) return(NA_character_)
  counts <- table(hits)
  paste0(names(counts), "=", as.integer(counts), collapse = " | ")
}

# Keep an existing country unchanged. Fall back only for missing countries.
resolve_country <- function(affiliation, existing_country) {
  if (!is.na(existing_country) && nzchar(existing_country)) {
    return(list(country = existing_country, method = "Explicit country/region name", evidence = existing_country))
  }
  unknown <- list(country = NA_character_, method = "Unresolved", evidence = NA_character_)
  if (is.na(affiliation) || !nzchar(affiliation)) return(unknown)
  clean <- str_remove_all(affiliation, "\\S+@\\S+|https?://\\S+")
  explicit <- str_extract(clean, "\\bUSA\\b|\\bUS\\b|(?<![A-Za-z])U\\.S\\.(?:A\\.)?(?![A-Za-z])")
  if (!is.na(explicit)) return(list(country="United States",method="Explicit US abbreviation",evidence=explicit))

  # R provides all 50 state names and postal abbreviations. Add DC separately.
  # Georgia also names a country; require additional US address evidence.
  full_names <- c(setdiff(state.name,"Georgia"),"District of Columbia")
  hits <- full_names[map_lgl(full_names, ~ str_detect(clean,regex(paste0("\\b",.x,"\\b"),ignore_case=TRUE)))]
  if (str_detect(clean,regex("\\bGeorgia\\b",ignore_case=TRUE)) &&
      str_detect(clean,regex("\\bAtlanta\\b|\\bstate of Georgia\\b|\\bGeorgia[ ,]+[0-9]{5}(?:-[0-9]{4})?\\b",ignore_case=TRUE))) {
    hits <- c(hits,"Georgia")
  }
  if (length(hits)) return(list(country="United States",method="US state name inference",evidence=paste(hits,collapse=" | ")))

  # Postal abbreviations are case-sensitive and must look like an address.
  # Ambiguous English abbreviations require a ZIP code (e.g., IN, OR, ME).
  ambiguous <- c("IN","OR","ME","HI","OK","ID")
  codes <- c(state.abb,"DC")
  evidence <- map_chr(codes,function(code) {
    start <- paste0("(?:,\\s*|\\b[A-Z][A-Za-z.'-]+\\s+)",code,"\\b")
    ending <- if(code %in% ambiguous) "\\s+[0-9]{5}(?:-[0-9]{4})?\\b" else
      "(?:\\s+[0-9]{5}(?:-[0-9]{4})?\\b|\\s*[.;]?\\s*(?:$|[;|]))"
    hit <- str_extract(clean,paste0(start,ending))
    if(is.na(hit)) NA_character_ else str_trim(hit)
  })
  evidence <- unique(na.omit(evidence))
  if(length(evidence)) return(list(country="United States",method="US postal abbreviation inference",evidence=paste(evidence,collapse=" | ")))
  unknown
}

# A mutually exclusive exclusion reason makes the flow counts add up.
apply_article_rules <- function(articles) {
  articles |>
    mutate(
      title = if_else(is.na(title) | !nzchar(str_trim(title)),NA_character_,title),
      cancer_mentions_title = map_int(title,count_cancer_terms),
      cancer_mentions_abstract = map_int(abstract,count_cancer_terms),
      cancer_mentions_total = cancer_mentions_title + cancer_mentions_abstract,
      cancer_term_counts = map2_chr(title,abstract,term_count_evidence),
      passes_title_rule = !is.na(title),
      passes_frequency_rule = cancer_mentions_total >= MIN_CANCER_MENTIONS,
      exclusion_reason = case_when(
        !passes_title_rule ~ "Missing title",
        !passes_frequency_rule ~ "Fewer than 5 cancer-term occurrences",
        TRUE ~ NA_character_
      ),
      retained_by_rules = passes_title_rule & passes_frequency_rule,
      rule_version = RULE_VERSION
    )
}
