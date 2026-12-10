# Public-domain IANA tzdata ISO 3166 country list, with ISO-3 identifiers from
# ICU and familiar English display names. Keep the lookup with the deployed app.
affiliation_country_codes <- utils::read.delim(
  "country-codes.tsv", colClasses = "character", na.strings = character(),
  fileEncoding = "UTF-8"
)

affiliation_country_name <- function(iso3) {
  affiliation_country_codes$country[match(iso3, affiliation_country_codes$iso3)]
}

# Use the same canonical codes for the map, the publication counts, and clicks.
affiliation_countries <- local({
  normalize <- function(x) {
    x <- stringi::stri_trans_general(x, "Latin-ASCII")
    x <- gsub("[.'’]", "", tolower(x))
    trimws(gsub("[^a-z0-9]+", " ", x))
  }

  aliases <- c(
    "USA" = "USA", "US" = "USA", "United States of America" = "USA",
    "UK" = "GBR", "England" = "GBR", "Scotland" = "GBR", "Wales" = "GBR",
    "Northern Ireland" = "GBR", "Great Britain" = "GBR",
    "PR China" = "CHN", "PRChina" = "CHN", "PRC" = "CHN",
    "People's Republic of China" = "CHN", "Republic of China" = "TWN",
    "Republic of Korea" = "KOR", "Democratic People's Republic of Korea" = "PRK",
    "Hong Kong SAR" = "HKG", "Macau" = "MAC", "The Netherlands" = "NLD",
    "Republic of Ireland" = "IRL", "Deutschland" = "DEU",
    "Czech Republic" = "CZE", "Türkiye" = "TUR", "Russian Federation" = "RUS",
    "Viet Nam" = "VNM", "UAE" = "ARE", "Kingdom of Saudi Arabia" = "SAU",
    "Islamic Republic of Iran" = "IRN"
  )
  name_to_code <- c(
    stats::setNames(affiliation_country_codes$iso3, normalize(affiliation_country_codes$country)),
    stats::setNames(unname(aliases), normalize(names(aliases)))
  )

  split_fields <- function(x, rows) {
    parts <- strsplit(as.character(x), "[|;]")
    data.frame(row_id = rep(rows, lengths(parts)), value = as.character(unlist(parts)),
               stringsAsFactors = FALSE)
  }

  function(df) {
    rows <- seq_len(nrow(df))
    empty <- data.frame(row_id = integer(), iso3 = character(), country = character())
    if (!length(rows)) return(empty)

    # Prefer the pipeline's country assignments, including reviewed postal
    # inferences. Codes are unambiguous in this structured field.
    known <- empty[, c("row_id", "iso3")]
    if ("first_author_country" %in% names(df)) {
      fields <- split_fields(df$first_author_country, rows)
      token <- trimws(fields$value)
      lookup <- c(name_to_code,
                  stats::setNames(affiliation_country_codes$iso3, tolower(affiliation_country_codes$iso2)),
                  stats::setNames(affiliation_country_codes$iso3, tolower(affiliation_country_codes$iso3)))
      fields$iso3 <- unname(lookup[normalize(token)])
      known <- fields[!is.na(fields$iso3), c("row_id", "iso3"), drop = FALSE]
    }

    # For uploads lacking an assignment, examine each affiliation separately.
    # Only use an explicit final country; university names, cities, and email
    # addresses can otherwise attribute a paper to the wrong country.
    missing_rows <- setdiff(rows, known$row_id)
    if (length(missing_rows) && "first_author_affiliation" %in% names(df)) {
      fields <- split_fields(df$first_author_affiliation[missing_rows], missing_rows)
      text <- sub("\\b(electronic address|e-?mail( address)?)\\s*:.*$", "", fields$value,
                  ignore.case = TRUE, perl = TRUE)
      text <- gsub("[^[:space:],;<>]+@[^[:space:],;<>]+", "", text)
      text <- sub("[[:punct:][:space:]]+$", "", text)
      token <- trimws(sub("^.*,", "", text))
      key <- normalize(token)
      codes <- unname(name_to_code[key])
      # The standalone map treats bare Georgia as ambiguous (country or US state).
      codes[key %in% "georgia"] <- NA_character_
      # Accept uppercase ISO-3, e.g. GBR, but never mistake trailing prose
      # like "and." for AND (Andorra), or US state abbreviations for countries.
      is_iso3 <- token %in% affiliation_country_codes$iso3
      codes[is_iso3] <- token[is_iso3]
      fields$iso3 <- codes
      inferred <- fields[!is.na(fields$iso3), c("row_id", "iso3"), drop = FALSE]
      known <- rbind(known, inferred)
    }

    known <- unique(known[order(known$row_id), , drop = FALSE])
    known$country <- affiliation_country_name(known$iso3)
    rownames(known) <- NULL
    known
  }
})
