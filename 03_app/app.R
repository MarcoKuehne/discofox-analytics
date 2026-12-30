# =============================================================================
# Discofox Analytics – Shiny-App
# Start: app.R im Hauptordner → "Run App"   oder   shiny::runApp("03_app")
# Daten: ../02_datenbank/discofox_db.rds (lokal, voll) bzw. data/discofox_db.rds (Website, öffentlicher Auszug)
# =============================================================================

required <- c("shiny", "bslib", "dplyr", "tidyr", "plotly", "DT", "jsonlite")
missing <- required[!vapply(required, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing)) stop("Fehlende R-Pakete: ", paste(missing, collapse = ", "), "\nBitte zuerst install_packages.R ausführen.")

library(shiny)

# Shiny lädt alle Dateien in R/ automatisch (Shiny >= 1.5); nur falls das nicht passiert ist, selbst laden
if (!exists("load_db", mode = "function"))
  for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

DB <- load_db()
YEARS <- range(DB$starts$year, na.rm = TRUE)
DB$person_choices <- local({ p <- DB$persons[DB$persons$n_starts > 0, ]; p <- p[order(-p$n_starts), ]
  stats::setNames(p$person_id, paste0(p$name, " (", p$first_year, "–", p$last_year, ")")) })
DEFAULT_PAIR <- if ("PAIR_kuehne_lisa__kuehne_marco" %in% DB$pairs$pair_id) "PAIR_kuehne_lisa__kuehne_marco" else DB$pair_choices[[1]]

theme <- bslib::bs_theme(
  version = 5, bg = "#f9f9f7", fg = "#0b0b0b", primary = "#2a78d6", secondary = "#52514e",
  base_font = bslib::font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"),
  "navbar-bg" = "#16212e", "border-radius" = "0.6rem", "card-border-color" = "rgba(11,11,11,0.10)")

# bslib >= 0.9 erwartet navbar_options(); ältere Versionen bg/inverse (vermeidet Deprecation-Warnung)
navbar_args <- if (utils::packageVersion("bslib") >= "0.9.0") {
  list(navbar_options = bslib::navbar_options(bg = "#16212e", theme = "dark"))
} else list(bg = "#16212e", inverse = TRUE)

main_ui <- do.call(bslib::page_navbar, c(navbar_args, list(
  title = shiny::span(shiny::icon("compact-disc"), " Discofox Analytics"),
  id = "nav", theme = theme, fillable = FALSE,
  window_title = "Discofox Analytics",
  header = shiny::tags$head(NOINDEX, shiny::includeCSS("www/styles.css")),
  bslib::nav_panel("Übersicht", icon = shiny::icon("house"), mod_overview_ui("ov")),
  bslib::nav_panel("Paare", icon = shiny::icon("user-group"), mod_pair_ui("pair", YEARS)),
  bslib::nav_panel("Personen", icon = shiny::icon("user"), mod_person_ui("person", YEARS)),
  bslib::nav_panel("Paar vs. Paar", icon = shiny::icon("scale-balanced"), mod_h2h_ui("h2h")),
  bslib::nav_panel("Karte", icon = shiny::icon("map-location-dot"), mod_map_ui("map", YEARS)),
  bslib::nav_panel("Hall of Fame", icon = shiny::icon("trophy"), mod_hof_ui("hof", YEARS)),
  # Website: Wertungsrichter nur mit den TAF-Bezeichnungen (Kürzel), ohne interne Namenszuordnung
  if (!is.null(DB$judges)) bslib::nav_panel("TAF-Wertungsrichter", icon = shiny::icon("gavel"), mod_judges_ui("judges", judges_public(DB$judges))),
  bslib::nav_panel("Geschichte", icon = shiny::icon("landmark"), mod_history_ui("hist")),
  bslib::nav_panel("DAT", icon = shiny::icon("circle-nodes"), mod_dat_ui("dat")),
  bslib::nav_panel("Methodik", icon = shiny::icon("database"), mod_data_ui("data")),
  bslib::nav_spacer()
)))

ui <- main_ui

server <- function(input, output, session) {
  mod_overview_server("ov", DB, session)
  mod_pair_server("pair", DB, DEFAULT_PAIR)
  mod_person_server("person", DB, session)
  if (!is.null(DB$judges)) mod_judges_server("judges", DB, session)
  mod_h2h_server("h2h", DB, DEFAULT_PAIR)
  mod_map_server("map", DB)
  mod_hof_server("hof", DB)
  mod_history_server("hist", DB)
  mod_dat_server("dat", DB)
  mod_data_server("data", DB)
}

shinyApp(ui, server)
