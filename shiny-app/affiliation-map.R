# Country boundaries are served by Shiny from www/ (Plotly's world_50m.json).
map_geometries <- jsonlite::read_json("www/world_50m.json", simplifyVector = TRUE)$objects$countries$geometries
map_iso3 <- unique(stats::na.omit(map_geometries$id))
country_hover_js <- paste(readLines("www/country-hover.js", warn = FALSE), collapse = "\n")

# Plotly combines some territories with their mainland or lacks a polygon.
# Use representative points only when such a region has publications. Locations
# come from the IANA tzdata zone.tab (Svalbard: Longyearbyen; US Outlying
# Islands: Midway), with Bouvet Island at 54°25′S 3°21′E.
small_region_points <- data.frame(
  iso3 = c("BES", "BVT", "CCK", "CXR", "GUF", "GIB", "GLP", "MTQ",
           "REU", "SJM", "TKL", "TUV", "UMI", "MYT"),
  lat = c(12.151, -54.417, -12.167, -10.417, 4.933, 36.133, 16.233, 14.600,
          -20.867, 78.000, -9.367, -8.517, 28.217, -12.783),
  lon = c(-68.277, 3.350, 96.917, 105.717, -52.333, -5.350, -61.533, -61.083,
          55.467, 16.000, -171.233, 179.217, -177.367, 45.233)
)

affiliation_world_map <- function(summary) {
  mapped <- summary[summary$iso3 %in% map_iso3 & summary$papers > 0, , drop = FALSE]
  countries <- data.frame(iso3 = map_iso3, country = affiliation_country_name(map_iso3))
  countries$country[is.na(countries$country)] <- countries$iso3[is.na(countries$country)]
  empty <- countries[!countries$iso3 %in% mapped$iso3, , drop = FALSE]
  border <- list(line = list(color = "white", width = 0.55))
  widget <- plotly::plot_ly(source = "affiliation_map")

  if (nrow(empty)) {
    widget <- plotly::add_trace(
      widget, data = empty, type = "choropleth", locationmode = "ISO-3",
      locations = ~iso3, z = rep(0L, nrow(empty)), zmin = 0, zmax = 1,
      colorscale = list(list(0, "#e5ebef"), list(1, "#e5ebef")),
      showscale = FALSE, marker = border, hoverinfo = "skip"
    )
  }
  points <- merge(summary, small_region_points, by = "iso3")
  if (nrow(mapped) || nrow(points)) {
    maximum <- max(mapped$papers, points$papers)
    ticks <- if (maximum <= 5) seq_len(maximum) else {
      breaks <- pretty(c(1, maximum), n = 5)
      sort(unique(c(1, breaks[breaks >= 1 & breaks <= maximum], maximum)))
    }
    blues <- list(list(0, "#c6e1f4"), list(0.5, "#4494c7"), list(1, "#124b84"))
    colorbar <- list(title = "Publications", orientation = "h", x = 0.5, y = 0,
                     xanchor = "center", yanchor = "top", len = 0.52,
                     thickness = 9, outlinewidth = 0, tickvals = ticks, tickformat = "d")
  }
  if (nrow(mapped)) {
    widget <- plotly::add_trace(
      widget, data = mapped, type = "choropleth", locationmode = "ISO-3",
      locations = ~iso3, z = ~papers, zmin = 0, zmax = maximum,
      colorscale = blues, colorbar = colorbar,
      marker = border, hoverinfo = "skip"
    )
  }

  if (nrow(points)) {
    widget <- plotly::add_trace(
      widget, data = points, type = "scattergeo", mode = "markers", lat = ~lat, lon = ~lon,
      customdata = ~iso3, marker = list(size = 10, line = list(width = 1, color = "white"),
        color = I(points$papers), colorscale = blues, cmin = 0, cmax = maximum,
        showscale = !nrow(mapped), colorbar = colorbar), hoverinfo = "skip", showlegend = FALSE
    )
  }
  labels <- c(stats::setNames(countries$country, countries$iso3),
              stats::setNames(points$country, points$iso3))
  counts <- stats::setNames(summary$papers, summary$iso3)
  widget |>
    plotly::layout(
      geo = list(scope = "world", resolution = 50, projection = list(type = "natural earth"),
                 showframe = FALSE, showcoastlines = FALSE, showland = TRUE,
                 landcolor = "#e5ebef", bgcolor = "white", showcountries = FALSE),
      margin = list(l = 8, r = 8, t = 4, b = 50), hovermode = FALSE
    ) |>
    plotly::config(displaylogo = FALSE, responsive = TRUE, topojsonURL = "./") |>
    htmlwidgets::onRender(country_hover_js,
      data = list(labels = as.list(labels), counts = as.list(counts)))
}
