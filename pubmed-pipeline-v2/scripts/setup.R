# Run once from the pipeline directory. Packages are isolated with renv.
if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv", repos = "https://cloud.r-project.org")
if (file.exists("renv.lock")) {
  renv::restore(prompt = FALSE)
} else {
  renv::init(bare = TRUE, restart = FALSE)
  renv::install(c("httr2", "xml2", "purrr", "dplyr", "readr", "stringr", "jsonlite"))
  renv::snapshot(type = "all", prompt = FALSE)
}
