# app.R -----------------------------------------------------------------
# Publications Dashboard – tailored for PubMed/cancer-type TSV data
# Expects tab-separated file with columns:
#   title, pmid, publication_year, journal, first_author,
#   first_author_affiliation, cancer_type_mentions, publication_types

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(plotly)
library(DT)
library(forcats)

# ---- Configuration ---------------------------------------------------------

CANCER_SEP <- "\\|"
PUBTYPE_SEP <- "\\|"
AFFIL_SEP <- "\\|"
PRIMARY_COLOR <- "#2C7BB6"
SECONDARY_COLOR <- "#D7191C"

# ---- Helpers ---------------------------------------------------------------

# Clean up column names coming from TSV
clean_colnames <- function(x) {
  
  x <- tolower(trimws(x))
  gsub("[^a-z0-9]+", "_", x)
}

# Split a pipe-delimited column into long form
explode_pipe <- function(df, col, sep = "\\|") {
  df |>
    filter(!is.na(.data[[col]]), trimws(.data[[col]]) != "") |>
    mutate(.value = str_split(.data[[col]], sep)) |>
    unnest(.value) |>
    mutate(.value = str_trim(.value)) |>
    filter(.value != "")
}

# Extract country from affiliation (heuristic: last segment after last comma)
extract_country <- function(affil) {
  # Remove email addresses first
  affil <- str_remove_all(affil, "\\S+@\\S+")
  # Remove "Electronic address:..." tail
  
  affil <- str_remove(affil, "Electronic address:.*$")
  # Take the first affiliation if pipe-delimited
  affil <- str_split_i(affil, "\\|", 1)
  # Grab text after the last comma
  country <- str_trim(str_extract(affil, "[^,]+$"))
  # Remove trailing periods, zip codes, etc.
  country <- str_remove_all(country, "\\.$")
  country <- str_trim(country)
  # If it looks like a zip code or state abbreviation, return NA
  ifelse(str_detect(country, "^[0-9]+$") | nchar(country) <= 2, NA_character_, country)
}

# ---- Prepare data ----------------------------------------------------------

prepare_data <- function(df) {
  names(df) <- clean_colnames(names(df))
  
  # Map to expected names (handle minor variants)
  if ("publication_year" %in% names(df) && !"year" %in% names(df))
    df <- rename(df, year = publication_year)
  
  df |>
    mutate(
      year      = suppressWarnings(as.integer(year)),
      pmid      = as.character(pmid),
      journal   = ifelse(is.na(journal) | trimws(journal) == "",
                         "Unspecified", trimws(journal)),
      cancer_type_mentions = ifelse(
        is.na(cancer_type_mentions) | trimws(cancer_type_mentions) == "",
        "Unspecified", trimws(cancer_type_mentions)),
      publication_types = ifelse(
        is.na(publication_types) | trimws(publication_types) == "",
        "Unspecified", trimws(publication_types)),
      first_author = trimws(first_author),
      # Normalise "Last | First" to "First Last"
      first_author_clean = sapply(
        str_split(first_author, "\\|"),
        function(parts) {
          parts <- str_trim(parts)
          if (length(parts) == 2) paste(parts[2], parts[1]) else paste(parts, collapse = " ")
        }),
      country = extract_country(first_author_affiliation),
      n_cancer_types = str_count(cancer_type_mentions, "\\|") + 1L
    ) |>
    filter(!is.na(year))
}

# ---- Built-in sample (first rows from the user's data) ---------------------

make_sample_data <- function() {
  tribble(
    ~title, ~pmid, ~publication_year, ~journal, ~first_author, ~first_author_affiliation, ~cancer_type_mentions, ~publication_types,
    "Suitability of the ICH S1B(R1) weight-of-evidence framework to evaluate glucagon-like protein-1 receptor agonist (GLP-1RA) carcinogenicity risk.", "42800499", 2027L, "Regulatory toxicology and pharmacology : RTP", "Katherine A | Roach", "Gradient, 103 East Water Street, Charlottesville, VA, 22902, USA.", "Thyroid cancer", "Journal Article",
    "Sodium-Glucose Cotransporter 2 Inhibitors and Cancer Risk in Patients With Type 2 Diabetes Mellitus.", "42538609", 2026L, "International journal of cancer", "Yuhao | Li", "Department of Epidemiology and Biostatistics, Peking University, Beijing, China.", "Thyroid cancer | Lung cancer", "Journal Article",
    "Cancer risk with glucagon-like peptide-1 receptor agonists: An umbrella review of meta-analyses.", "43063527", 2026L, "Cancer epidemiology", "Fausto | Petrelli", "Oncology Unit, ASST Bergamo Ovest, Treviglio, Italy.", "Breast cancer | Pancreatic cancer | Colorectal cancer | Thyroid cancer | Liver cancer", "Journal Article | Systematic Review | Meta-Analysis | Review",
    "Triaptosis-based biomimetic nanoparticle for oral squamous cell carcinoma lymph node metastasis.", "42985244", 2026L, "Materials today. Bio", "Zi-Zhan | Li", "School & Hospital of Stomatology, Wuhan University, Wuhan, 430079, China.", "Oral cavity cancer", "Journal Article",
    "Role of glucagon-like peptide-1 receptor in cancer: Mechanisms and pharmacologic intervention (Review).", "42960434", 2026L, "Molecular medicine reports", "Feng | Jing", "Department of Pathology, Chongqing Geriatrics Hospital, Chongqing 400053, P.R. China.", "Unclassified", "Journal Article | Review",
    "Comparison of lifestyle, surgery, and semaglutide for weight management in endometrial cancer.", "42495930", 2026L, "Journal of obstetrics and gynaecology", "Yuxuan | Wei", "Department of Obstetrics and Gynecology, Peking University People's Hospital, Beijing, China.", "Endometrial/uterine cancer", "Journal Article | Observational Study | Comparative Study",
    "Context-dependent effects of GLP-1 receptor agonists in cancer.", "43108294", 2026L, "Molecular biomedicine", "Asif | Shahzad", "Department of Biochemistry, Kunming Medical University, Kunming, Yunnan, 650500, P.R. China.", "Lung cancer | Prostate cancer", "Journal Article | Review",
    "Impact of GLP-1 Receptor Agonists on Head and Neck Cancer.", "43079591", 2026L, "International journal of cancer", "Thomas Yen-Ting | Chen", "Department of Otolaryngology, Kaohsiung Medical University, Kaohsiung, Taiwan.", "Head and neck cancer", "Journal Article",
    "Diet and Endocrine Mechanisms Linking Obesity to Cancer.", "43092021", 2026L, "International journal of molecular sciences", "Patrizia | Maiorano", "Department of Medical Biotechnology, University of Siena, 53100 Siena, Italy.", "Colorectal cancer", "Journal Article | Review",
    "Cardiovascular outcomes and mortality risk associated with GLP-1 RAs vs. SGLT-2 inhibitors in lung cancer.", "43068621", 2026L, "Lung cancer (Amsterdam, Netherlands)", "Hung-Wen | Cheng", "Institute of Medicine, Chung Shan Medical University, Taichung, Taiwan.", "Lung cancer", "Journal Article"
  )
}

# ---- UI --------------------------------------------------------------------

# Helper: a card with a title and a plot of fixed height.
# full_screen = TRUE adds an expand button so users can inspect a plot closely.
plot_card <- function(title, id, height = "250px") {
  card(
    full_screen = TRUE,
    card_header(title),
    plotlyOutput(id, height = height)
  )
}

ui <- page_sidebar(
  title = "Publications Dashboard",
  theme = bs_theme(version = 5, bootswatch = "flatly",
                   primary = PRIMARY_COLOR),
  fillable = FALSE,   # <- lets the whole page scroll instead of squeezing cards
  
  sidebar = sidebar(
    width = 320,
    fileInput("file", "Upload publications TSV / CSV",
              accept = c(".tsv", ".csv", ".txt")),
    checkboxInput("use_sample", "Use built-in sample data", value = TRUE),
    helpText("Expects columns: title, pmid, publication_year, journal, ",
             "first_author, first_author_affiliation, cancer_type_mentions, ",
             "publication_types. Pipe-delimited multi-values supported."),
    hr(),
    uiOutput("filters"),
    sliderInput("top_n", "Top N in ranking charts",
                min = 5, max = 50, value = 15, step = 5),
    hr(),
    downloadButton("download", "Download filtered data")
  ),
  
  # KPI row (fill = FALSE keeps value boxes at their natural height)
  layout_column_wrap(
    width = 1 / 5, fill = FALSE,
    value_box("Publications",   textOutput("kpi_n"),       theme = "primary"),
    value_box("Year span",      textOutput("kpi_years"),   theme = "info"),
    value_box("Unique authors", textOutput("kpi_auth"),    theme = "success"),
    value_box("Journals",       textOutput("kpi_journals"), theme = "warning"),
    value_box("Cancer types",   textOutput("kpi_cancers"), theme = "danger")
  ),
  
  navset_card_tab(
    # -- Trends ---------------------------------------------------------------
    nav_panel(
      "Trends",
      layout_column_wrap(
        width = 1 / 2, fill = FALSE, heights_equal = "row",
        plot_card("Publications per year", "pubs_year"),
        plot_card("Cumulative publications", "pubs_cumul")
      ),
      plot_card("Publications per year by cancer type (top types)",
                "cancer_year_heatmap", height = "600px")
    ),
    
    # -- Cancer types ---------------------------------------------------------
    nav_panel(
      "Cancer Types",
      layout_column_wrap(
        width = 1 / 2, fill = FALSE, heights_equal = "row",
        plot_card("Most studied cancer types", "top_cancers", height = "300px"),
        plot_card("Cancer types per publication", "cancers_per_pub", height = "300px")
      ),
      plot_card("Cancer type co-occurrence matrix (top types)",
                "cancer_cooccurrence", height = "400px")
    ),
    
    # -- Journals -------------------------------------------------------------
    nav_panel(
      "Journals",
      layout_column_wrap(
        width = 1 / 2, fill = FALSE, heights_equal = "row",
        plot_card("Top journals", "top_journals", height = "650px"),
        plot_card("Publication types", "pub_types", height = "650px")
      )
    ),
    
    # -- Authors --------------------------------------------------------------
    nav_panel(
      "Authors",
      layout_column_wrap(
        width = 1 / 2, fill = FALSE, heights_equal = "row",
        plot_card("Most prolific first authors", "top_authors", height = "650px"),
        plot_card("Top countries / regions (from affiliation)", "top_countries",
                  height = "650px")
      )
    ),
    
    # -- Data -----------------------------------------------------------------
    nav_panel(
      "Data",
      card(
        full_screen = TRUE,
        card_header("Filtered publications"),
        DTOutput("table")
      )
    )
  )
)

# ---- Server ----------------------------------------------------------------

server <- function(input, output, session) {
  
  # ---- Data loading --------------------------------------------------------
  raw_data <- reactive({
    if (isTRUE(input$use_sample)) {
      return(prepare_data(make_sample_data()))
    }
    req(input$file)
    
    ext <- tools::file_ext(input$file$name)
    sep <- if (ext == "csv") "," else "\t"
    df <- read.delim(input$file$datapath, sep = sep,
                     stringsAsFactors = FALSE, quote = "\"",
                     check.names = FALSE, strip.white = TRUE)
    prepare_data(df)
  })
  
  # ---- Dynamic filters -----------------------------------------------------
  output$filters <- renderUI({
    df <- raw_data()
    req(nrow(df) > 0)
    yrs <- range(df$year, na.rm = TRUE)
    
    # Unique cancer types (exploded)
    all_cancers <- explode_pipe(df, "cancer_type_mentions", CANCER_SEP) |>
      distinct(.value) |> pull(.value) |> sort()
    
    # Unique pub types (exploded)
    all_pubtypes <- explode_pipe(df, "publication_types", PUBTYPE_SEP) |>
      distinct(.value) |> pull(.value) |> sort()
    
    tagList(
      sliderInput("year_range", "Year range",
                  min = yrs[1], max = yrs[2], value = yrs, sep = ""),
      selectizeInput("sel_cancers", "Cancer type",
                     choices = all_cancers, multiple = TRUE,
                     options = list(placeholder = "All")),
      selectizeInput("sel_journals", "Journal",
                     choices = sort(unique(df$journal)), multiple = TRUE,
                     options = list(placeholder = "All")),
      selectizeInput("sel_pubtypes", "Publication type",
                     choices = all_pubtypes, multiple = TRUE,
                     options = list(placeholder = "All"))
    )
  })
  
  # ---- Filtered data -------------------------------------------------------
  filtered <- reactive({
    df <- raw_data()
    req(input$year_range)
    
    df <- df |> filter(year >= input$year_range[1], year <= input$year_range[2])
    
    if (length(input$sel_journals))
      df <- df |> filter(journal %in% input$sel_journals)
    
    # Cancer-type filter: keep rows whose cancer_type_mentions contain
    # at least one of the selected types
    if (length(input$sel_cancers)) {
      pattern <- paste0("(?i)", paste(input$sel_cancers, collapse = "|"))
      df <- df |> filter(str_detect(cancer_type_mentions, pattern))
    }
    
    if (length(input$sel_pubtypes)) {
      pattern <- paste0("(?i)", paste(input$sel_pubtypes, collapse = "|"))
      df <- df |> filter(str_detect(publication_types, pattern))
    }
    
    df
  })
  
  # ---- KPIs ----------------------------------------------------------------
  output$kpi_n <- renderText({
    format(nrow(filtered()), big.mark = ",")
  })
  output$kpi_years <- renderText({
    yrs <- range(filtered()$year, na.rm = TRUE)
    paste(yrs[1], "–", yrs[2])
  })
  output$kpi_auth <- renderText({
    format(n_distinct(filtered()$first_author_clean, na.rm = TRUE), big.mark = ",")
  })
  output$kpi_journals <- renderText({
    format(n_distinct(filtered()$journal), big.mark = ",")
  })
  output$kpi_cancers <- renderText({
    n <- explode_pipe(filtered(), "cancer_type_mentions", CANCER_SEP) |>
      filter(.value != "Unclassified") |>
      n_distinct()
    format(n, big.mark = ",")
  })
  
  # ---- Trends tab ----------------------------------------------------------
  output$pubs_year <- renderPlotly({
    df <- filtered() |> count(year, name = "n")
    p <- ggplot(df, aes(year, n,
                        text = paste0(year, ": ", n, " pubs"))) +
      geom_col(fill = PRIMARY_COLOR) +
      labs(x = "Year", y = "Publications") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$pubs_cumul <- renderPlotly({
    df <- filtered() |> count(year, name = "n") |>
      arrange(year) |> mutate(cumul = cumsum(n))
    p <- ggplot(df, aes(year, cumul, group = 1,
                        text = paste0(year, ": ", cumul, " cumulative"))) +
      geom_line(color = PRIMARY_COLOR, linewidth = 1) +
      geom_point(color = PRIMARY_COLOR) +
      labs(x = "Year", y = "Cumulative publications") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$cancer_year_heatmap <- renderPlotly({
    # Explode cancer types, keep top N
    long <- explode_pipe(filtered(), "cancer_type_mentions", CANCER_SEP) |>
      filter(.value != "Unclassified")
    top_types <- long |> count(.value, sort = TRUE) |>
      head(input$top_n) |> pull(.value)
    mat <- long |>
      filter(.value %in% top_types) |>
      count(year, .value, name = "n") |>
      complete(year, .value, fill = list(n = 0))
    p <- ggplot(mat, aes(x = year, y = fct_reorder(.value, n, .fun = sum),
                         fill = n,
                         text = paste0(.value, " (", year, "): ", n))) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "white", high = PRIMARY_COLOR) +
      labs(x = "Year", y = NULL, fill = "Pubs") +
      theme_minimal() +
      theme(axis.text.y = element_text(size = 9))
    ggplotly(p, tooltip = "text")
  })
  
  # ---- Cancer Types tab ----------------------------------------------------
  output$top_cancers <- renderPlotly({
    df <- explode_pipe(filtered(), "cancer_type_mentions", CANCER_SEP) |>
      count(.value, name = "n", sort = TRUE) |>
      head(input$top_n)
    p <- ggplot(df, aes(n, fct_reorder(.value, n),
                        text = paste0(.value, ": ", n))) +
      geom_col(fill = PRIMARY_COLOR) +
      labs(x = "Mentions", y = NULL) +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$cancers_per_pub <- renderPlotly({
    df <- filtered() |>
      count(n_cancer_types, name = "n")
    p <- ggplot(df, aes(factor(n_cancer_types), n,
                        text = paste0(n_cancer_types, " types: ", n, " pubs"))) +
      geom_col(fill = PRIMARY_COLOR) +
      labs(x = "Cancer types mentioned per publication", y = "Publications") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$cancer_cooccurrence <- renderPlotly({
    long <- explode_pipe(filtered(), "cancer_type_mentions", CANCER_SEP) |>
      filter(.value != "Unclassified") |>
      select(pmid, .value)
    top_types <- long |> count(.value, sort = TRUE) |>
      head(min(input$top_n, 20)) |> pull(.value)
    long <- long |> filter(.value %in% top_types)
    
    # Self-join to get co-occurrence pairs
    pairs <- inner_join(long, long, by = "pmid", relationship = "many-to-many") |>
      filter(.value.x <= .value.y) |>
      count(.value.x, .value.y, name = "n")
    
    p <- ggplot(pairs, aes(.value.x, .value.y, fill = n,
                           text = paste0(.value.x, " & ", .value.y, ": ", n))) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "#f7f7f7", high = SECONDARY_COLOR) +
      labs(x = NULL, y = NULL, fill = "Co-occur") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
            axis.text.y = element_text(size = 8))
    ggplotly(p, tooltip = "text")
  })
  
  # ---- Journals tab --------------------------------------------------------
  output$top_journals <- renderPlotly({
    df <- filtered() |> count(journal, name = "n", sort = TRUE) |>
      head(input$top_n)
    p <- ggplot(df, aes(n, fct_reorder(journal, n),
                        text = paste0(journal, ": ", n))) +
      geom_col(fill = PRIMARY_COLOR) +
      labs(x = "Publications", y = NULL) +
      theme_minimal() +
      theme(axis.text.y = element_text(size = 8))
    ggplotly(p, tooltip = "text")
  })
  
  output$pub_types <- renderPlotly({
    df <- explode_pipe(filtered(), "publication_types", PUBTYPE_SEP) |>
      count(.value, name = "n", sort = TRUE)
    p <- ggplot(df, aes(n, fct_reorder(.value, n),
                        text = paste0(.value, ": ", n))) +
      geom_col(fill = PRIMARY_COLOR) +
      labs(x = "Count", y = NULL) +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  # ---- Authors tab ---------------------------------------------------------
  output$top_authors <- renderPlotly({
    df <- filtered() |>
      filter(!is.na(first_author_clean), first_author_clean != "") |>
      count(first_author_clean, name = "n", sort = TRUE) |>
      head(input$top_n)
    p <- ggplot(df, aes(n, fct_reorder(first_author_clean, n),
                        text = paste0(first_author_clean, ": ", n))) +
      geom_col(fill = PRIMARY_COLOR) +
      labs(x = "First-author publications", y = NULL) +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$top_countries <- renderPlotly({
    df <- filtered() |>
      filter(!is.na(country), country != "") |>
      count(country, name = "n", sort = TRUE) |>
      head(input$top_n)
    p <- ggplot(df, aes(n, fct_reorder(country, n),
                        text = paste0(country, ": ", n))) +
      geom_col(fill = PRIMARY_COLOR) +
      labs(x = "Publications", y = NULL) +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  # ---- Data table ----------------------------------------------------------
  output$table <- renderDT({
    filtered() |>
      select(title, pmid, year, journal, first_author_clean,
             cancer_type_mentions, publication_types) |>
      rename(Author = first_author_clean,
             Year   = year,
             Journal = journal,
             `Cancer Types` = cancer_type_mentions,
             `Pub Types` = publication_types,
             PMID = pmid,
             Title = title) |>
      datatable(
        filter   = "top",
        rownames = FALSE,
        options  = list(scrollX = TRUE, pageLength = 15),
        escape   = FALSE
      )
  })
  
  # ---- Download ------------------------------------------------------------
  output$download <- downloadHandler(
    filename = function() paste0("filtered_publications_",
                                 Sys.Date(), ".tsv"),
    content  = function(file) {
      write.table(filtered(), file, sep = "\t",
                  row.names = FALSE, quote = TRUE)
    }
  )
}

shinyApp(ui, server)