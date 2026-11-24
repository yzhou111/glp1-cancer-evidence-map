# Read saved PubMed EFetch XML files and write the five columns used by app.R.
save_first_author_affiliations <- function(xml_files, output_file = "affiliations.csv") {
  if (!length(xml_files) || any(!file.exists(xml_files))) {
    stop("Choose at least one existing PubMed XML file.")
  }
  output_file <- path.expand(output_file)
  if (!dir.exists(dirname(output_file))) stop("The output folder does not exist.")

  read_text <- function(node, path) {
    xml2::xml_text(xml2::xml_find_first(node, path), trim = TRUE)
  }

  read_record <- function(record) {
    if (xml2::xml_name(record) == "PubmedArticle") {
      citation <- xml2::xml_find_first(record, "./MedlineCitation")
      author <- xml2::xml_find_first(citation, "./Article/AuthorList/Author[1]")
    } else {
      citation <- xml2::xml_find_first(record, "./BookDocument")
      path <- "./AuthorList[not(@Type='editors')]/Author[1]"
      if (!length(xml2::xml_find_all(citation, "./ArticleTitle | ./AuthorList"))) {
        path <- "./Book/AuthorList[not(@Type='editors')]/Author[1]"
      }
      author <- xml2::xml_find_first(citation, path)
    }
    pmid <- read_text(citation, "./PMID")
    if (is.na(pmid) || !nzchar(pmid)) stop("A PubMed record is missing its PMID.")

    name <- read_text(author, "./CollectiveName")
    if (is.na(name)) {
      given <- read_text(author, "./ForeName")
      if (is.na(given)) given <- read_text(author, "./Initials")
      parts <- c(given, read_text(author, "./LastName"), read_text(author, "./Suffix"))
      name <- paste(parts[!is.na(parts) & nzchar(parts)], collapse = " ")
    }
    affiliations <- xml2::xml_text(xml2::xml_find_all(author, "./AffiliationInfo/Affiliation"),
                                   trim = TRUE)
    if (!length(affiliations)) affiliations <- NA_character_
    data.frame(pmid = pmid, first_author = name, affiliation = affiliations)
  }

  batches <- lapply(xml_files, function(file) {
    doc <- xml2::read_xml(file)
    records <- xml2::xml_find_all(doc, paste(
      "/PubmedArticleSet/PubmedArticle | /PubmedArticleSet/PubmedBookArticle",
      "| /PubmedArticle | /PubmedBookArticle"
    ))
    if (!length(records)) stop("No full PubMed records in ", file, ". Use EFetch XML.")
    do.call(rbind, lapply(records, read_record))
  })
  rows <- unique(do.call(rbind, batches))

  # Match an explicit country at the end of an affiliation. Keep the original text.
  clean_name <- function(x) tolower(trimws(gsub("[.]", "", x)))
  countries <- countrycode::codelist[, c("iso3c", "country.name.en")]
  countries <- countries[!is.na(countries$iso3c), ]
  lookup <- setNames(countries$iso3c, clean_name(countries$country.name.en))
  lookup <- c(lookup, usa = "USA", us = "USA", "united states of america" = "USA",
              uk = "GBR", england = "GBR", scotland = "GBR", wales = "GBR",
              "northern ireland" = "GBR", "republic of korea" = "KOR",
              "people's republic of china" = "CHN")
  text <- sub("\\b(electronic address|e-?mail( address)?)\\s*:.*$", "",
              rows$affiliation, ignore.case = TRUE, perl = TRUE)
  text <- sub("[^[:space:],;<>]+@[^[:space:],;<>]+[.>[:space:]]*$", "", text)
  text <- sub("[[:space:][:punct:]]+$", "", text)
  last_part <- clean_name(sub("^.*[,;]", "", text, perl = TRUE))
  # Georgia without further context can also be a US state.
  last_part[last_part %in% "georgia"] <- NA_character_
  rows$iso3 <- unname(lookup[last_part])
  rows$country <- countries$country.name.en[match(rows$iso3, countries$iso3c)]
  rows <- rows[, c("pmid", "iso3", "country", "first_author", "affiliation")]
  rownames(rows) <- NULL

  tmp <- tempfile(tmpdir = dirname(output_file))
  on.exit(unlink(tmp), add = TRUE)
  utils::write.csv(rows, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  if (!file.rename(tmp, output_file)) stop("Could not save ", output_file)
  invisible(rows)
}
