# Small offline tests for extraction edge cases; no network requests.
source("R/helpers.R")
x <- read_xml('<PubmedArticle><MedlineCitation><PMID>123</PMID><Article><Journal><JournalIssue><PubDate><MedlineDate>2020 Dec-2021 Jan</MedlineDate></PubDate></JournalIssue><Title>Example Journal</Title></Journal><ArticleTitle>GLP-1 and <i>breast cancer</i></ArticleTitle><Abstract><AbstractText>Thyroid carcinoma was mentioned. No kidney outcomes.</AbstractText></Abstract><AuthorList><Author><ForeName>A</ForeName><LastName>First</LastName><AffiliationInfo><Affiliation>Example University, Boston, USA.</Affiliation></AffiliationInfo></Author><Author><LastName>Second</LastName><AffiliationInfo><Affiliation>France</Affiliation></AffiliationInfo></Author></AuthorList><PublicationTypeList><PublicationType>Randomized Controlled Trial</PublicationType></PublicationTypeList></Article></MedlineCitation></PubmedArticle>')
a <- parse_article(xml_root(x))
stopifnot(a$pmid == "123", a$publication_year == 2020, a$title == "GLP-1 and breast cancer",
 a$first_author_country == "United States", a$study_design_indexed == "Randomized Controlled Trial",
 str_detect(a$cancer_type_mentions, "Breast cancer"), str_detect(a$cancer_type_mentions, "Thyroid cancer"),
 !str_detect(a$cancer_type_mentions, "Kidney cancer"))
# A later author's affiliation must not fill the first author's missing value.
xml_remove(xml_find_all(x, "./MedlineCitation/Article/AuthorList/Author[1]/AffiliationInfo"))
b <- parse_article(xml_root(x))
stopifnot(is.na(b$first_author_affiliation), is.na(b$first_author_country))
y <- read_xml('<PubmedArticle><MedlineCitation><PMID>456</PMID><Article><ArticleTitle>Other topic</ArticleTitle></Article></MedlineCitation></PubmedArticle>')
c <- parse_article(xml_root(y))
stopifnot(is.na(c$publication_year), is.na(c$abstract), c$cancer_type_mentions == "Unclassified", is.na(c$cancer_type_evidence))
stopifnot(is.na(match_country("Example Institute, Boston, MA")))
message("All offline parser tests passed.")
