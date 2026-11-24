library(shiny)
library(plotly)
library(dplyr)

# Replace the demo by putting affiliations.csv beside app.R, with these columns.
# Each row describes one first-author affiliation for one article.
demo <- !file.exists("affiliations.csv")
articles <- if (demo) {
  tibble::tribble(
    ~pmid,    ~iso3, ~country,         ~first_author, ~affiliation,
    "Demo-1", "USA", "United States",  "Alex Morgan", "Harbor Research Institute",
    "Demo-2", "USA", "United States",  "Sam Rivera",  "Lakeside University",
    "Demo-3", "GBR", "United Kingdom", "Jo Ellis",    "Northgate Medical School",
    "Demo-4", "JPN", "Japan",          "Yuki Mori",   "East Bay Research Center"
  )
} else {
  read.csv("affiliations.csv", colClasses = "character", na.strings = "",
           strip.white = TRUE)
}

required <- c("pmid", "iso3", "country", "first_author", "affiliation")
missing_columns <- setdiff(required, names(articles))
if (length(missing_columns) > 0) {
  stop("Missing CSV columns: ", paste(missing_columns, collapse = ", "))
}

# One map region per country. Count each PMID once within that country.
countries <- articles |>
  mutate(
    iso3 = toupper(trimws(iso3)),
    pmid = trimws(pmid),
    first_author = coalesce(na_if(trimws(first_author), ""), "Author unavailable"),
    affiliation = coalesce(na_if(trimws(affiliation), ""), "Affiliation unavailable")
  ) |>
  filter(!is.na(pmid), pmid != "", grepl("^[A-Z]{3}$", iso3)) |>
  mutate(detail = paste(htmltools::htmlEscape(first_author),
                        htmltools::htmlEscape(affiliation), sep = " — ")) |>
  group_by(iso3) |>
  summarise(
    country = first(na.omit(country), default = first(iso3)),
    papers = n_distinct(pmid),
    details = paste(sort(unique(detail)), collapse = "<br>"),
    .groups = "drop"
  ) |>
  mutate(tooltip = paste0(
    "<b>", htmltools::htmlEscape(country), "</b><br>",
    papers, if_else(papers == 1L, " paper", " papers"), "<br>", details
  ))

# Use the same boundaries for hover and display, including countries with no papers.
# Map source: https://cdn.plot.ly/world_110m.json
world <- jsonlite::read_json("www/world_110m.json", simplifyVector = TRUE)
map_ids <- world$objects$countries$geometries$id
unshaded <- data.frame(iso3 = setdiff(stats::na.omit(map_ids), countries$iso3))
hover_js <- paste(readLines("country-hover.js", warn = FALSE), collapse = "\n")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    #world_map .country-hover-source {
      fill: var(--geo-background) !important;
      stroke: var(--geo-background) !important;
    }
  "))),
  titlePanel("First-author affiliations"),
  p("Hover over a country to enlarge it. Shaded countries also show their papers and first-author affiliations."),
  if (demo) p(em("Demo data: the authors and institutions below are fictional.")),
  if (!nrow(countries)) p("No records with a PMID and country code to map."),
  plotlyOutput("world_map", height = "65vh")
)

server <- function(input, output, session) {
  output$world_map <- renderPlotly({
    map <- plot_ly()
    if (nrow(unshaded)) {
      map <- add_trace(
        map, data = unshaded, type = "choropleth", locationmode = "ISO-3",
        locations = ~iso3, z = rep(0, nrow(unshaded)), zmin = 0, zmax = 1,
        colorscale = list(list(0, "#e7ebec"), list(1, "#e7ebec")), showscale = FALSE,
        marker = list(line = list(color = "white", width = 0.7)),
        hovertemplate = "%{location}<br>0 mapped papers<extra></extra>"
      )
    }
    if (nrow(countries)) {
      map <- add_trace(
        map, data = countries, type = "choropleth", locationmode = "ISO-3",
        locations = ~iso3, z = ~papers, text = ~tooltip,
        hovertemplate = "%{text}<extra></extra>",
        hoverlabel = list(align = "left"),
        colorscale = list(list(0, "#c9e8df"), list(1, "#056458")),
        zmin = 0, zmax = max(countries$papers),
        colorbar = list(title = "Papers", tickformat = "d"),
        marker = list(line = list(color = "white", width = 0.7))
      )
    }
    map |>
      layout(
        geo = list(scope = "world", projection = list(type = "natural earth"),
                   showframe = FALSE, showcoastlines = FALSE, showland = TRUE,
                   landcolor = "#e7ebec", showcountries = TRUE, countrycolor = "white"),
        margin = list(l = 0, r = 0, t = 0, b = 0)
      ) |>
      config(displaylogo = FALSE, responsive = TRUE, topojsonURL = "./") |>
      htmlwidgets::onRender(hover_js)
  })
}

shinyApp(ui, server)
