# GLP-1 Receptor Agonists and Cancer: A PubMed Evidence Map

## Team name

Old BAAAY

## Team members

- Alex Lee
- Yiyi Zhou
- Allison Peng
- Beatrice Okrah
- Ruhe (Arnold) Li

## Purpose

We are building a Shiny dashboard to help researchers explore the published literature on GLP-1 receptor agonists and cancer. Users will be able to filter PubMed articles by cancer type, publication year, and journal, then open the papers behind each count. The map will show which cancer types have received the most research attention; it will not assess whether these medications increase or decrease cancer risk.

## Product link

https://alex-lee.shinyapps.io/shiny-app/

Publications can be filtered to the user's preferences based on publication year, cancer type, journal name, and publication type using the sidebar on the left-hand side of the screen. 
All data on publications can be downloaded as a .tsv file, either before or after filtering. 
Data points on all plots are also interactive to display all publications in a table relevant to that data point.


## How to reproduce the work

Clone this repository and install the required R packages listed in `shiny-app/app.R`. From the repository root, run `shiny::runApp("shiny-app")` in R to launch the dashboard using the included dataset of 530 publications. To reproduce the data collection and processing workflow from PubMed, follow the instructions in the [data pipeline README](pubmed-pipeline-v2/README.md). A new search may return different results as PubMed is updated.