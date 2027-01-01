# =============================================================================
# Discofox Analytics – Shiny-App
# Start: app.R im Hauptordner → "Run App"   oder   shiny::runApp("03_app")
# Daten: ../02_datenbank/discofox_db.rds (lokal, voll) bzw. data/discofox_db.rds (Website, öffentlicher Auszug)
# =============================================================================

required <- c("shiny", "bslib", "dplyr", "jsonlite")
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

theme <- app_theme()
# Reiter-Titel und Symbole aus APP_TABS (00_setup.R) – dieselben nutzt die statische Startseite
tab <- function(t, ui) bslib::nav_panel(t, icon = shiny::icon(APP_TABS[[t]]), ui)
main_ui <- do.call(bslib::page_navbar, c(app_navbar_args(), list(
  title = app_title(),
  id = "nav", theme = theme, fillable = FALSE,
  window_title = "Discofox Analytics",
  header = shiny::tags$head(NOINDEX, shiny::tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
                            shiny::includeCSS("www/styles.css"), plotly_head(), tabellen_head(),
                            if ("useBusyIndicators" %in% getNamespaceExports("shiny")) shiny::useBusyIndicators()),   # zeigt, dass gerechnet wird
  tab("Übersicht", mod_overview_ui("ov")),
  tab("Paare", mod_pair_ui("pair", YEARS)),
  tab("Personen", mod_person_ui("person", YEARS)),
  tab("Paar vs. Paar", mod_h2h_ui("h2h")),
  tab("Karte", mod_map_ui("map", YEARS)),
  tab("Hall of Fame", mod_hof_ui("hof", YEARS)),
  # Website: Wertungsrichter nur mit den TAF-Bezeichnungen (Kürzel), ohne interne Namenszuordnung
  if (!is.null(DB$judges)) tab("Wertungsrichter", mod_judges_ui("judges", judges_public(DB$judges))),
  tab("TAF", mod_taf_ui("taf")),
  tab("Geschichte", mod_history_ui("hist")),
  tab("DAT", mod_dat_ui("dat")),
  tab("Methodik", mod_data_ui("data")),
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
  mod_taf_server("taf", DB, session)
  mod_history_server("hist", DB)
  mod_dat_server("dat", DB)
  mod_data_server("data", DB)
}

shinyApp(ui, server)
