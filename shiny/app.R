# Load the same snapshot that is stored in the private data repository.
data_ref <- "d0d544e762bf13b96c5edc76c4b015e1315d3127"

read_snapshot <- function() {
  token <- Sys.getenv("DATA_REPO_TOKEN")
  if (!nzchar(token)) {
    path <- file.path("..", "02_data_private", "app_data.rds")
    if (!file.exists(path)) stop("Set DATA_REPO_TOKEN or supply the local app_data.rds.")
    return(readRDS(path))
  }
  url <- "https://api.github.com/repos/kupotti-coder/indonesia-provincial-data/contents/app_data.rds"
  request <- httr2::request(url) |>
    httr2::req_url_query(ref = data_ref) |>
    httr2::req_headers(Accept = "application/vnd.github.raw+json") |>
    httr2::req_auth_bearer_token(token)
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  httr2::req_perform(request, path = path)
  readRDS(path)
}

display_years <- 2012:2024

indicator_labels <- c(
  grdp_pc = "GRDP per capita", hdi = "HDI", poverty_rate_P0 = "Poverty rate (P0)",
  improved_sanitation = "Improved sanitation", poor_people = "Poor population",
  food_share = "Food expenditure share", gini = "Gini ratio", poverty_gap_P1 = "Poverty gap (P1)"
)
indicator_units <- c(grdp_pc = "million Rp per person, 2010 prices", hdi = "index",
                     poverty_rate_P0 = "%", improved_sanitation = "%", poor_people = "people",
                     food_share = "%", gini = "ratio", poverty_gap_P1 = "%")
indicator_choices <- setNames(names(indicator_labels), indicator_labels)
palette_choices <- c("Teal × magenta (original)" = "DkBlue2",
                     "Purple × orange" = "PurpleOr", "Blue × gold" = "BlueGold")

figure_data <- tryCatch({
  snapshot <- read_snapshot()
  if (!inherits(snapshot$geo, "sf") || nrow(snapshot$geo) != 33 ||
      !all(names(indicator_labels) %in% names(snapshot$panels))) {
    stop("Expected 33 province boundaries and all eight indicator panels in app_data.rds.")
  }
  snapshot
}, error = identity)

axis_data <- function(key, year, data, allow_missing = FALSE) {
  panel <- data$panels[[key]]
  provinces <- data$geo$prov_name
  annual <- function(y) {
    p <- panel[panel$year == y, ]
    ok <- length(provinces) == 33 && !anyDuplicated(provinces) &&
      nrow(p) == 33 && setequal(p$prov_name, provinces) && all(is.finite(p$value))
    if (key == "grdp_pc") ok <- ok && all(p$value > 0)
    if (!ok && allow_missing) return(NULL)
    shiny::validate(shiny::need(ok, sprintf("%s: incomplete data for %d.", indicator_labels[[key]], y)))
    p$value[match(provinces, p$prov_name)]
  }
  values <- annual(year)
  reference <- annual(2024)
  if (is.null(values) || is.null(reference)) return(NULL)
  transform_values <- if (key == "grdp_pc") log10 else identity
  breaks <- quantile(transform_values(reference), c(1/3, 2/3), names = FALSE)
  score <- transform_values(values)
  digits <- switch(key, poor_people = 0L, gini = 3L, poverty_gap_P1 = 2L, 1L)
  label <- indicator_labels[[key]]
  list(value = values, score = score, class = 1L + (score > breaks[1]) + (score > breaks[2]),
       limits = range(panel$value[is.finite(panel$value)]), log = key == "grdp_pc",
       text = formatC(values, format = "f", digits = digits, big.mark = ","),
       label = label, unit = indicator_units[[key]])
}

ui <- shiny::fluidPage(
  shiny::tags$head(shiny::includeScript("www/province-arrow.js")),
  shiny::titlePanel("Indonesia’s provincial economy and human development"),
  shiny::fluidRow(
    shiny::column(6, shiny::selectInput("x", "X axis", indicator_choices, selected = "grdp_pc")),
    shiny::column(6, shiny::selectInput("y", "Y axis", indicator_choices, selected = "hdi"))
  ),
  shiny::fluidRow(
    shiny::column(6, shiny::sliderInput("year", "Year", min = min(display_years),
                                        max = max(display_years), value = 2024, step = 1, sep = "")),
    shiny::column(6, shiny::selectInput("palette", "Colour set", palette_choices, selected = "DkBlue2"))
  ),
  shiny::p("Hover over a province or a point to highlight it in both views."),
  ggiraph::girafeOutput("province_map", width = "100%", height = "auto"),
  shiny::h3("Province indicator matrix"),
  shiny::p("Columns are X and rows are Y. Red outlines mark the selected indicator pair. Lower cells show Pearson correlation (blue: negative, white: zero, orange: positive). GRDP uses a log scale."),
  shiny::div(style = "overflow-x:auto;",
    shiny::div(style = "min-width:760px;", shiny::plotOutput("matrix_plot", height = "740px"))),
  shiny::tags$footer("Data: BPS (Statistics Indonesia). Boundaries: GADM.",
                     shiny::tags$br(), "Layanan ini menggunakan API Badan Pusat Statistik (BPS).")
)

server <- function(input, output, session) {
  matrix_axes <- shiny::reactive({
    if (inherits(figure_data, "error")) {
      shiny::validate(shiny::need(FALSE, conditionMessage(figure_data)))
    }
    keys <- names(indicator_labels)
    setNames(lapply(keys, axis_data, year = shiny::req(input$year), data = figure_data,
                    allow_missing = TRUE), keys)
  })
  output$matrix_plot <- shiny::renderPlot({
    palette <- shiny::req(input$palette)
    plot_indicator_matrix(matrix_axes(), palette, shiny::req(input$x), shiny::req(input$y))
  })
  output$province_map <- ggiraph::renderGirafe({
    if (inherits(figure_data, "error")) {
      shiny::validate(shiny::need(FALSE, conditionMessage(figure_data)))
    }
    year <- shiny::req(input$year)
    x <- axis_data(shiny::req(input$x), year, figure_data)
    y <- axis_data(shiny::req(input$y), year, figure_data)
    palette <- shiny::req(input$palette)
    ggiraph::girafe(
      ggobj = plot_cross(figure_data$geo, x, y, year, palette),
      width_svg = 13, height_svg = 4.8,
      options = list(ggiraph::opts_hover(css = "stroke:#202020;stroke-width:1.5px;"))
    )
  })
}

shiny::shinyApp(ui, server)
