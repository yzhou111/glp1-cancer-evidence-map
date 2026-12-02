# End-to-end filtering, including a zero-retained result and preserved reviews.
source("R/helpers.R")
out <- tempfile("rules-v3-workflow-")
run <- file.path(out,"runs","mixed")
dir.create(file.path(out,"cache"),recursive=TRUE)
dir.create(run,recursive=TRUE)
fixtures <- c(
 '<ArticleTitle>GLP-1 cancer</ArticleTitle><Abstract><AbstractText>cancer tumor neoplasm malignancy</AbstractText></Abstract>',
 '<ArticleTitle>GLP-1 cancer</ArticleTitle><Abstract><AbstractText>cancer tumor neoplasm</AbstractText></Abstract>',
 '<Abstract><AbstractText>cancer cancer cancer cancer cancer</AbstractText></Abstract>')
for(i in seq_along(fixtures)) {
 writeLines(paste0('<PubmedArticle><MedlineCitation><PMID>',i,'</PMID><Article>',fixtures[i],
 '</Article><MeshHeadingList><MeshHeading><DescriptorName>Breast Neoplasms</DescriptorName></MeshHeading></MeshHeadingList></MedlineCitation></PubmedArticle>'),
 file.path(out,"cache",paste0(i,".xml")))
}
writeLines(as.character(1:3),file.path(run,"selected_pmids.txt"))
write_json(list(status="fetched",pilot_mode=FALSE,selected_count=3,search_count=3),file.path(run,"manifest.json"),auto_unbox=TRUE)
review <- file.path(out,"review.csv")
write_csv(tibble(pmid="2",decision="include",reason="Earlier screening"),review)
before <- tools::md5sum(review)
run_build <- function(run) {
 result <- system2(file.path(R.home("bin"),"Rscript"),c("scripts/build.R",shQuote(out),shQuote(run)),stdout=TRUE,stderr=TRUE)
 if(!is.null(attr(result,"status"))) stop(paste(result,collapse="\n"))
}
run_build(run)
a <- readRDS(file.path(run,"articles.rds"))
stopifnot(nrow(a)==1,a$pmid=="1",is.na(a$cancer_site),a$cancer_mentions_total==5)
m <- read_json(file.path(run,"manifest.json"),simplifyVector=TRUE)
stopifnot(m$retrieved_count==3,m$retained_count==1,m$excluded_missing_title==1,m$excluded_low_frequency_after_title==1)
changed <- read_csv(file.path(run,"previously_included_now_filtered.csv"),col_types=cols(.default=col_character()))
stopifnot(changed$pmid=="2",identical(before,tools::md5sum(review)))
zero <- file.path(out,"runs","zero")
dir.create(zero)
writeLines(as.character(2:3),file.path(zero,"selected_pmids.txt"))
write_json(list(status="fetched",pilot_mode=FALSE,selected_count=2,search_count=2),file.path(zero,"manifest.json"),auto_unbox=TRUE)
run_build(zero)
stopifnot(nrow(readRDS(file.path(zero,"articles.rds")))==0)
stopifnot(all(c("pmid","cancer_site") %in% names(read_csv(file.path(zero,"article_cancer_sites.csv"),show_col_types=FALSE))))
message("Filtering workflow passed, including zero retained articles and preserved review decisions.")
