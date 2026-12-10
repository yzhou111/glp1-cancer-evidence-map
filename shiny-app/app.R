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
library(plotly)
library(DT)

source("affiliation-countries.R", local = TRUE)
source("affiliation-map.R", local = TRUE)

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

# ---- Drill-down helpers ----------------------------------------------------

# TRUE for each row whose pipe-delimited column contains `value` exactly
has_value <- function(df, col, value) {
  vapply(str_split(df[[col]], "\\|"),
         function(v) value %in% str_trim(v),
         logical(1))
}

# Shared table layout used by the Data tab and the drill-down modal
records_table <- function(df, show_affiliations = FALSE) {
  records <- df |>
    select(title, pmid, year, journal, first_author_clean,
           cancer_type_mentions, publication_types) |>
    rename(Title = title, PMID = pmid, Year = year, Journal = journal,
           Author = first_author_clean,
           `Cancer Types` = cancer_type_mentions,
           `Pub Types` = publication_types)
  if (show_affiliations) {
    records <- tibble::add_column(records, `First-author affiliation` = df$first_author_affiliation,
                          .after = "Author")
  }
  datatable(records, filter = "top", rownames = FALSE,
            options = list(scrollX = TRUE, pageLength = 15))
}

# Horizontal ranking bar chart. df must have columns `key` and `n`.
bar_h <- function(df, source, xlab) {
  df <- arrange(df, n)   # ascending so the largest bar is at the top
  plot_ly(df, x = ~n, y = ~key, type = "bar", orientation = "h",
          key = ~key, source = source,
          marker = list(color = PRIMARY_COLOR)) |>
    layout(xaxis = list(title = xlab),
           yaxis = list(title = "", automargin = TRUE,
                        categoryorder = "array", categoryarray = df$key)) |>
    config(displaylogo = FALSE)
}

# Vertical bar chart. df must have columns `key` and `n`.
bar_v <- function(df, source, xlab, ylab) {
  plot_ly(df, x = ~key, y = ~n, type = "bar",
          key = ~key, source = source,
          marker = list(color = PRIMARY_COLOR)) |>
    layout(xaxis = list(title = xlab, type = "category"),
           yaxis = list(title = ylab)) |>
    config(displaylogo = FALSE)
}


# ---- Prepare data ----------------------------------------------------------

prepare_data <- function(df) {
  names(df) <- clean_colnames(names(df))
  
  # Map to expected names (handle minor variants)
  if ("publication_year" %in% names(df) && !"year" %in% names(df))
    df <- rename(df, year = publication_year)
  
  df <- df |>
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
      # Preserve the dashboard's family-name-first display convention.
      first_author_clean = vapply(
        str_split(first_author, "\\|"),
        function(parts) {
          parts <- str_trim(parts)
          parts <- parts[!is.na(parts) & nzchar(parts)]
          if (!length(parts)) return(NA_character_)
          if (length(parts) == 2) paste(rev(parts), collapse = " ") else paste(parts, collapse = " ")
        }, character(1), USE.NAMES = FALSE),
      n_cancer_types = str_count(cancer_type_mentions, "\\|") + 1L
    ) |>
    filter(!is.na(year))

  # Resolve once per upload. One paper can belong to several affiliation countries.
  locations <- affiliation_countries(df)
  by_record <- factor(locations$row_id, levels = seq_len(nrow(df)))
  df$.country_codes <- unname(split(locations$iso3, by_record))
  df$country <- vapply(split(locations$country, by_record), function(names) {
    if (length(names)) paste(names, collapse = " | ") else NA_character_
  }, character(1), USE.NAMES = FALSE)
  df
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
    sliderInput("top_n", "Top N in rankings",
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
                "cancer_cooccurrence", height = "500px")
    ),
    
    # -- Journals -------------------------------------------------------------
    nav_panel(
      "Journals",
      plot_card("Top journals", "top_journals", height = "400px"),
      plot_card("Publication types", "pub_types", height = "400px")
    ),
    
    # -- Authors --------------------------------------------------------------
    nav_panel(
      "Authors",
      div(class = "d-flex flex-column gap-3",
        card(full_screen = TRUE,
          card_header("First-author affiliations by country or region"),
          card_body(
            p(class = "small text-muted mb-1",
              "Hover over a country to enlarge it. Click to see its first authors and publications."),
            div(style = "height: clamp(280px, 52vh, 560px);",
                plotlyOutput("world_map", height = "100%")),
            textOutput("map_coverage", container = function(...) tags$small(class = "text-muted", ...))
          )
        ),
        card(full_screen = TRUE, fill = FALSE,
          card_header("Most prolific first authors"),
          card_body(fillable = FALSE, DTOutput("top_authors", width = "100%", fill = FALSE))
        )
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
    
    all_cancers <- explode_pipe(df, "cancer_type_mentions", CANCER_SEP) |>
      distinct(.value) |> pull(.value) |> sort()
    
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
  
  # ---- Drill-down infrastructure -------------------------------------------
  drill_data <- reactiveVal(NULL)
  
  output$drill_table <- renderDT({
    drill <- req(drill_data())
    records_table(drill$rows, show_affiliations = drill$show_affiliations)
  })
  
  # Show a modal with the records behind a clicked data point
  show_records <- function(title, df, show_affiliations = FALSE) {
    drill_data(list(rows = df, show_affiliations = show_affiliations))
    showModal(modalDialog(
      title = sprintf("%s (%d %s)", title, nrow(df),
                      if (nrow(df) == 1L) "record" else "records"),
      DTOutput("drill_table"),
      size = "xl", easyClose = TRUE,
      footer = modalButton("Close")
    ))
  }
  
  # Attach a click handler to a plot.
  # `matcher(ed, df)` receives the click event and the filtered data and
  # returns list(title = ..., data = <matching rows>).
  on_click_drill <- function(source, matcher) {
    observeEvent(event_data("plotly_click", source = source), {
      ed  <- event_data("plotly_click", source = source)
      res <- matcher(ed, filtered())
      show_records(res$title, res$data)
    })
  }
  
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
    df <- filtered() |> count(year, name = "n") |> rename(key = year)
    bar_v(df, source = "pubs_year", xlab = "Year", ylab = "Publications")
  })
  on_click_drill("pubs_year", function(ed, df) {
    yr <- ed$key
    list(title = paste("Publications in", yr),
         data  = df[which(df$year == yr), ])
  })
  
  output$pubs_cumul <- renderPlotly({
    df <- filtered() |> count(year, name = "n") |>
      arrange(year) |> mutate(cumul = cumsum(n))
    plot_ly(df, x = ~year, y = ~cumul, type = "scatter",
            mode = "lines+markers", key = ~year, source = "pubs_cumul",
            line = list(color = PRIMARY_COLOR),
            marker = list(color = PRIMARY_COLOR)) |>
      layout(xaxis = list(title = "Year"),
             yaxis = list(title = "Cumulative publications")) |>
      config(displaylogo = FALSE)
  })
  on_click_drill("pubs_cumul", function(ed, df) {
    yr <- ed$x
    list(title = paste("Publications up to", yr),
         data  = df[which(df$year <= yr), ])
  })
  
  output$cancer_year_heatmap <- renderPlotly({
    long <- explode_pipe(filtered(), "cancer_type_mentions", CANCER_SEP) |>
      filter(.value != "Unclassified")
    top_types <- long |> count(.value, sort = TRUE) |>
      head(input$top_n) |> pull(.value)
    validate(need(length(top_types) > 0, "No cancer types to display."))
    
    years <- sort(unique(filtered()$year))
    lev   <- rev(top_types)   # most frequent at the top
    cnt   <- long |> filter(.value %in% top_types) |> count(year, .value, name = "n")
    
    m <- matrix(0, nrow = length(lev), ncol = length(years),
                dimnames = list(lev, years))
    m[cbind(match(cnt$.value, lev), match(cnt$year, years))] <- cnt$n
    
    plot_ly(x = years, y = lev, z = m, type = "heatmap",
            # colors = c("#ffffff", PRIMARY_COLOR), #original color scale
            colorscale = 'Blues', reversescale = TRUE, #new color scale
            source = "cancer_year",
            colorbar = list(title = "Pubs")) |>
      layout(xaxis = list(title = "Year"), yaxis = list(title = "")) |>
      config(displaylogo = FALSE)
  })
  on_click_drill("cancer_year", function(ed, df) {
    yr <- ed$x
    ct <- ed$y
    list(title = paste0(ct, " publications in ", yr),
         data  = df[which(df$year == yr &
                            has_value(df, "cancer_type_mentions", ct)), ])
  })
  
  # ---- Cancer Types tab ----------------------------------------------------
  output$top_cancers <- renderPlotly({
    df <- explode_pipe(filtered(), "cancer_type_mentions", CANCER_SEP) |>
      count(.value, name = "n", sort = TRUE) |>
      head(input$top_n) |>
      rename(key = .value)
    bar_h(df, source = "top_cancers", xlab = "Mentions")
  })
  on_click_drill("top_cancers", function(ed, df) {
    ct <- ed$key
    list(title = paste("Publications mentioning", ct),
         data  = df[has_value(df, "cancer_type_mentions", ct), ])
  })
  
  output$cancers_per_pub <- renderPlotly({
    df <- filtered() |> count(n_cancer_types, name = "n") |>
      rename(key = n_cancer_types)
    bar_v(df, source = "cancers_per_pub",
          xlab = "Cancer types mentioned per publication",
          ylab = "Publications")
  })
  on_click_drill("cancers_per_pub", function(ed, df) {
    k <- ed$key
    list(title = paste("Publications with", k, "cancer type(s)"),
         data  = df[which(df$n_cancer_types == k), ])
  })
  
  output$cancer_cooccurrence <- renderPlotly({
    long <- explode_pipe(filtered(), "cancer_type_mentions", CANCER_SEP) |>
      filter(.value != "Unclassified") |>
      select(pmid, .value)
    top_types <- long |> count(.value, sort = TRUE) |>
      head(min(input$top_n, 20)) |> pull(.value)
    validate(need(length(top_types) > 0, "No cancer types to display."))
    
    long  <- filter(long, .value %in% top_types)
    pairs <- inner_join(long, long, by = "pmid",
                        relationship = "many-to-many") |>
      count(a = .value.x, b = .value.y, name = "n")
    
    lev <- rev(top_types)
    m <- matrix(0, nrow = length(lev), ncol = length(lev),
                dimnames = list(lev, lev))
    m[cbind(match(pairs$a, lev), match(pairs$b, lev))] <- pairs$n
    
    plot_ly(x = lev, y = lev, z = m, type = "heatmap",
            # colors = c("#f7f7f7", SECONDARY_COLOR), #original color scale
            colorscale = 'RdBu', #new color scale
            source = "cooccurrence",
            colorbar = list(title = "Number of papers\nwhere cancer types\nco-occur")) |>
      layout(xaxis = list(title = "", tickangle = -45),
             yaxis = list(title = "")) |>
      config(displaylogo = FALSE)
  })
  on_click_drill("cooccurrence", function(ed, df) {
    a <- ed$x
    b <- ed$y
    list(title = paste0("Publications mentioning both ", a, " and ", b),
         data  = df[which(has_value(df, "cancer_type_mentions", a) &
                            has_value(df, "cancer_type_mentions", b)), ])
  })
  
  # ---- Journals tab --------------------------------------------------------
  output$top_journals <- renderPlotly({
    df <- filtered() |> count(journal, name = "n", sort = TRUE) |>
      head(input$top_n) |> rename(key = journal)
    bar_h(df, source = "top_journals", xlab = "Publications")
  })
  on_click_drill("top_journals", function(ed, df) {
    j <- ed$key
    list(title = paste("Publications in", j),
         data  = df[which(df$journal == j), ])
  })
  
  output$pub_types <- renderPlotly({
    df <- explode_pipe(filtered(), "publication_types", PUBTYPE_SEP) |>
      count(.value, name = "n", sort = TRUE) |>
      rename(key = .value)
    bar_h(df, source = "pub_types", xlab = "Count")
  })
  on_click_drill("pub_types", function(ed, df) {
    p <- ed$key
    list(title = paste("Publication type:", p),
         data  = df[has_value(df, "publication_types", p), ])
  })
  
  # ---- Authors tab ---------------------------------------------------------
  # Count an article once per country and once per author, including after filtering.
  author_records <- reactive({
    filtered() |>
      mutate(.paper_id = coalesce(na_if(trimws(pmid), ""), paste0("row:", row_number())))
  })

  mapped_papers <- reactive({
    rows <- author_records()
    tibble(.paper_id = rep(rows$.paper_id, lengths(rows$.country_codes)),
           iso3 = as.character(unlist(rows$.country_codes, use.names = FALSE))) |>
      distinct(.paper_id, iso3)
  })

  output$world_map <- renderPlotly({
    countries <- mapped_papers() |>
      count(iso3, name = "papers") |>
      mutate(country = affiliation_country_name(iso3))
    affiliation_world_map(countries)
  })

  output$map_coverage <- renderText({
    sprintf("%d of %d publications have a mapped first-author affiliation.",
            n_distinct(mapped_papers()$.paper_id), n_distinct(author_records()$.paper_id))
  })

  show_author_records <- function(title, rows) {
    # A repeated PMID can carry more than one affiliation in an uploaded file.
    papers <- rows |>
      group_by(.paper_id) |>
      mutate(first_author_affiliation = paste(unique(na.omit(first_author_affiliation)),
                                              collapse = " | ")) |>
      ungroup() |>
      distinct(.paper_id, .keep_all = TRUE)
    show_records(title, papers, show_affiliations = TRUE)
  }

  observeEvent(input$affiliation_country, {
    code <- input$affiliation_country
    req(is.character(code), length(code) == 1L, grepl("^[A-Z]{3}$", code))
    rows <- author_records()
    affiliated <- vapply(rows$.country_codes, function(codes) code %in% codes, logical(1))
    name <- coalesce(affiliation_country_name(code), code)
    show_author_records(paste("Publications from", name), rows[affiliated, , drop = FALSE])
  })

  output$top_authors <- renderDT({
    ranks <- author_records() |>
      filter(!is.na(first_author_clean), nzchar(first_author_clean)) |>
      group_by(first_author_clean) |>
      summarise(
        Publications = n_distinct(.paper_id),
        `Countries / regions` = paste(sort(affiliation_country_name(
          unique(as.character(unlist(.country_codes, use.names = FALSE))))), collapse = ", "),
        `Latest year` = last(year, order_by = year),
        .groups = "drop"
      ) |>
      mutate(Rank = min_rank(desc(Publications)),
             `Countries / regions` = if_else(`Countries / regions` == "", "—", `Countries / regions`)) |>
      arrange(Rank, first_author_clean) |>
      head(req(input$top_n))

    # Send the author's name so sorting or paging never changes the click target.
    ranks <- ranks |>
      mutate(`First author` = vapply(first_author_clean, function(author) {
        as.character(tags$button(type = "button", class = "author-publications btn btn-link p-0 text-start",
                                 author))
      }, character(1))) |>
      select(Rank, `First author`, Publications, `Countries / regions`, `Latest year`)
    datatable(ranks, rownames = FALSE, escape = -2, selection = "none",
      options = list(dom = "tip", pageLength = 10, scrollX = TRUE, order = list(),
                     language = list(emptyTable = "No first authors match these filters.")),
      callback = JS("table.on('click', 'button.author-publications', function () {
        Shiny.setInputValue('affiliation_author', this.textContent, {priority: 'event'});
      });")
    )
  }, server = FALSE)

  observeEvent(input$affiliation_author, {
    rows <- author_records() |> filter(first_author_clean == input$affiliation_author)
    req(nrow(rows) > 0)
    show_author_records(paste("Publications by", input$affiliation_author), rows)
  })

  # ---- Data tab ------------------------------------------------------------
  output$table <- renderDT({
    records_table(filtered())
  })
  
  # ---- Download ------------------------------------------------------------
  output$download <- downloadHandler(
    filename = function() paste0("filtered_publications_", Sys.Date(), ".tsv"),
    content  = function(file) {
      write.table(select(filtered(), -.country_codes), file, sep = "\t",
                  row.names = FALSE, quote = TRUE)
    }
  )
}

shinyApp(ui, server)
