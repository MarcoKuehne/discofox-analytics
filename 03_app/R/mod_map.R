# =============================================================================
# mod_map.R – Turnierkarte: Turnierorte · TAF-Gebiete & Bundesländer · Nationen (IDO)
# OpenStreetMap über plotly (kein API-Key nötig)
# =============================================================================

# Neuere plotly-Versionen (plotly.js >= 2.35) kennen "scattermap"/"densitymap" (MapLibre) und markieren
# die *mapbox-Varianten als veraltet -> automatisch die passende Variante wählen.
MAP_TRACE <- tryCatch(if ("scattermap" %in% names(plotly::schema(FALSE)$traces)) "scattermap" else "scattermapbox",
                      error = function(e) "scattermapbox")
DENS_TRACE <- tryCatch(if ("densitymap" %in% names(plotly::schema(FALSE)$traces)) "densitymap" else "densitymapbox",
                       error = function(e) "densitymapbox")

# TAF-Gebiete (Reglement B.9.1) und ungefähre Landesmittelpunkte
BL_INFO <- tibble::tribble(
  ~bundesland, ~kurz, ~region, ~lat, ~lon,
  "Schleswig-Holstein", "SH", "Nord", 54.20, 9.80, "Hamburg", "HH", "Nord", 53.55, 10.00, "Bremen", "HB", "Nord", 53.08, 8.80,
  "Niedersachsen", "NI", "Nord", 52.75, 9.40, "Mecklenburg-Vorpommern", "MV", "Ost", 53.75, 12.55, "Berlin", "BE", "Ost", 52.52, 13.40,
  "Brandenburg", "BB", "Ost", 52.25, 13.65, "Sachsen-Anhalt", "ST", "Ost", 51.95, 11.70, "Sachsen", "SN", "Ost", 51.05, 13.35,
  "Thüringen", "TH", "Ost", 50.90, 11.03, "Nordrhein-Westfalen", "NW", "West", 51.47, 7.55, "Hessen", "HE", "West", 50.60, 9.03,
  "Rheinland-Pfalz", "RP", "Süd", 49.95, 7.30, "Saarland", "SL", "Süd", 49.38, 6.95, "Baden-Württemberg", "BW", "Süd", 48.55, 9.05,
  "Bayern", "BY", "Süd", 48.95, 11.40)
REGION_INFO <- tibble::tribble(
  ~region, ~lat, ~lon, ~laender,
  "Nord", 53.30, 9.40, "HB · HH · NI · SH",
  "Ost", 52.10, 12.70, "BE · BB · MV · SN · ST · TH",
  "West", 51.00, 7.90, "HE · NW",
  "Süd", 48.90, 9.90, "BW · BY · RP · SL")
REGION_COL <- c(Nord = "#2a78d6", Ost = "#eb6834", West = "#1baf7a", "Süd" = "#4a3aa7")

# Länder der IDO-Starts (Hauptstadt-nahe Mittelpunkte) + deutsche Namen
NATION_INFO <- tibble::tribble(
  ~nation, ~land, ~lat, ~lon,
  "Germany", "Deutschland", 51.0, 10.3, "Switzerland", "Schweiz", 46.8, 8.2, "Austria", "Österreich", 47.6, 14.1,
  "Italy", "Italien", 42.8, 12.5, "Russia", "Russland", 55.75, 37.6, "Poland", "Polen", 52.1, 19.4,
  "Czechia", "Tschechien", 49.8, 15.5, "Sweden", "Schweden", 59.3, 16.0, "Romania", "Rumänien", 45.9, 24.9,
  "Croatia", "Kroatien", 45.3, 16.0, "Serbia", "Serbien", 44.2, 20.8, "Belarus", "Belarus", 53.7, 27.9,
  "France", "Frankreich", 46.6, 2.4, "Hungary", "Ungarn", 47.2, 19.4, "Türkiye", "Türkei", 39.0, 32.8,
  "Slovakia", "Slowakei", 48.7, 19.7, "Netherlands", "Niederlande", 52.2, 5.5, "Belgium", "Belgien", 50.6, 4.6,
  "Ukraine", "Ukraine", 49.0, 31.4, "Slovenia", "Slowenien", 46.1, 14.8, "Denmark", "Dänemark", 56.0, 9.5)

# Politische Grenzen (Natural Earth, gemeinfrei; vereinfacht) – liegen der App bei, keine Internetverbindung nötig
geo_file <- function(f) { for (d in c("geo", file.path("03_app", "geo"))) if (file.exists(file.path(d, f))) return(file.path(d, f)); NULL }
read_geo <- function(f) { p <- geo_file(f); if (is.null(p)) NULL else jsonlite::read_json(p, simplifyVector = FALSE) }
GEO_BL <- read_geo("bundeslaender.geojson")
GEO_REG <- read_geo("taf_gebiete.geojson")
GEO_EU <- read_geo("europa_laender.geojson")
SEQ_BLUE <- c("#e8f1fc", "#9fc4f0", "#3a86dd", "#0d3d7a")

# GeoJSON -> Liste je Fläche mit Koordinaten (Ringe durch NA getrennt) für eigene Flächenkarten ohne Kartenkacheln
geo_polys <- function(g) {
  if (is.null(g)) return(list())
  out <- lapply(g$features, function(f) {
    cs <- f$geometry$coordinates
    rings <- if (f$geometry$type == "Polygon") cs else unlist(cs, recursive = FALSE)
    xs <- unlist(lapply(rings, function(r) c(vapply(r, function(p) as.numeric(p[[1]]), 0), NA)))
    ys <- unlist(lapply(rings, function(r) c(vapply(r, function(p) as.numeric(p[[2]]), 0), NA)))
    list(x = xs, y = ys)
  })
  stats::setNames(out, vapply(g$features, function(f) f$properties$name, ""))
}
POLY_BL <- geo_polys(GEO_BL); POLY_REG <- geo_polys(GEO_REG); POLY_EU <- geo_polys(GEO_EU)
# Europa: Russland auf den europäischen Teil beschneiden (sonst riesige Karte)
POLY_EU <- lapply(POLY_EU, function(p) { keep <- is.na(p$x) | (p$x > -25 & p$x < 60); list(x = ifelse(keep, p$x, NA), y = ifelse(keep, p$y, NA)) })

# Flächenkarte (Choropleth) als einfache Vektorgrafik: läuft offline, keine Kartenkacheln, echte Landes-/Gebietsgrenzen
choro_map <- function(polys, ids, values, hover, labels = NULL, lab_lat = NULL, lab_lon = NULL, outline = NULL,
                      base = NULL, xlim = NULL, ylim = NULL, unit_label = "") {
  rng <- range(values, na.rm = TRUE); if (diff(rng) == 0) rng <- rng + c(-1, 1)
  ramp <- grDevices::colorRamp(SEQ_BLUE)
  colfun <- function(v) { m <- ramp((v - rng[1]) / diff(rng)); grDevices::rgb(m[, 1], m[, 2], m[, 3], maxColorValue = 255) }
  p <- plotly::plot_ly()
  for (nm in setdiff(names(base %||% list()), ids)) {
    pp <- base[[nm]]
    p <- p |> plotly::add_polygons(x = pp$x, y = pp$y, fillcolor = "#efeeea", line = list(color = "white", width = 0.7),
                                    hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  }
  for (i in seq_along(ids)) {
    pp <- polys[[ids[i]]]; if (is.null(pp)) next
    p <- p |> plotly::add_polygons(x = pp$x, y = pp$y, fillcolor = colfun(values[i]), line = list(color = "white", width = 1),
                                    text = hover[i], hoverinfo = "text", hoveron = "fills", showlegend = FALSE, inherit = FALSE)
  }
  for (nm in names(outline %||% list())) {
    pp <- outline[[nm]]
    p <- p |> plotly::add_paths(x = pp$x, y = pp$y, line = list(color = "#16212e", width = 2.2), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  }
  if (!is.null(labels)) p <- p |> plotly::add_text(x = lab_lon, y = lab_lat, text = labels, textfont = list(size = 12, color = ifelse((values - rng[1]) / diff(rng) > 0.55, "white", "#0b0b0b")),
                                                    hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  # Farbskala (unsichtbarer Hilfspunkt)
  p <- p |> plotly::add_markers(x = mean(xlim %||% range(unlist(lapply(polys, `[[`, "x")), na.rm = TRUE)), y = mean(ylim %||% range(unlist(lapply(polys, `[[`, "y")), na.rm = TRUE)),
                                marker = list(size = 0.1, opacity = 0, color = rng, cmin = rng[1], cmax = rng[2],
                                              colorscale = list(c(0, SEQ_BLUE[1]), c(0.35, SEQ_BLUE[2]), c(0.7, SEQ_BLUE[3]), c(1, SEQ_BLUE[4])),
                                              showscale = TRUE, colorbar = list(title = unit_label, thickness = 12, len = 0.55, x = 1.0)),
                                hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  lat0 <- mean(ylim %||% c(47, 55))
  plotly::layout(p, xaxis = list(visible = FALSE, range = xlim, fixedrange = FALSE),
                 yaxis = list(visible = FALSE, range = ylim, scaleanchor = "x", scaleratio = 1 / cos(lat0 * pi / 180)),
                 margin = list(l = 0, r = 0, t = 0, b = 0), showlegend = FALSE, hovermode = "closest",
                 plot_bgcolor = "rgba(0,0,0,0)", paper_bgcolor = "rgba(0,0,0,0)") |>
    plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
}

REGION_METRICS <- c(
  "Turniere (Austragungsort)" = "venue_events", "Paarstarts (Austragungsort)" = "venue_starts",
  "Aktive Paare (Heimat, letzte 2 Jahre)" = "home_pairs", "Paare insgesamt (Heimat)" = "home_pairs_all", "Starts (Heimat)" = "home_starts",
  "DM-Medaillen (Heimat)" = "dm_medals", "DM-Titel (Heimat)" = "dm_titles",
  "Gebietsmeister-Titel (Heimat)" = "gm_titles", "Ø Elo der Top 10 (Heimat)" = "elo_top10")
NATION_METRICS <- c(
  "Starts" = "starts", "Paare" = "pairs", "Medaillen (Platz 1–3)" = "medals", "Titel (Platz 1)" = "titles",
  "Finalteilnahmen" = "finals", "Ø Leistungsindex" = "rel", "Ausgerichtete Turniere" = "hosted")

map_layout <- function(p, lat, lon, zoom, legend = TRUE) {
  geo <- list(style = "open-street-map", zoom = zoom, center = list(lat = lat, lon = lon))
  lay <- if (MAP_TRACE == "scattermap") list(map = geo) else list(mapbox = geo)
  do.call(plotly::layout, c(list(p), lay, list(
    margin = list(l = 0, r = 0, t = 0, b = 0), showlegend = legend,
    legend = list(orientation = "h", x = 0.01, y = 0.01, bgcolor = "rgba(255,255,255,0.9)", bordercolor = INK$axis, borderwidth = 1)))) |>
    plotly::config(displaylogo = FALSE, scrollZoom = TRUE)
}
fmt_val <- function(x, metric) {
  if (identical(metric, "rel")) return(sprintf("%.0f %%", 100 * x))
  formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")
}

TAF_EVENT_CHOICES <- c("Deutsche Meisterschaft" = "DM", "Deutschland Cup" = "DC", "German Masters" = "GM",
                       "Norddeutsche M." = "NDM", "Ostdeutsche M." = "ODM", "Westdeutsche M." = "WDM", "Süddeutsche M." = "SDM",
                       "Regional-/Pokalturniere" = "REG")
TYPE_PRESETS <- c("alle Turnierarten" = "all", "nur Meisterschaften (DM, Gebiete)" = "major", "nur Deutsche Meisterschaft" = "dm",
                  "nur Gebietsmeisterschaften" = "geb", "nur Regional-/Pokalturniere" = "reg")

mod_map_ui <- function(id, years) {
  ns <- shiny::NS(id)
  lvl <- c("nur Leistungsklassen" = "perf", "inkl. Hobby-/Breitensport" = "all")
  bslib::layout_sidebar(fillable = FALSE,
    sidebar = bslib::sidebar(width = 320, title = "Filter",
      shiny::sliderInput(ns("years"), "Jahre", min = years[1], max = years[2], value = years, sep = "", step = 1),
      shiny::selectizeInput(ns("age"), "Altersgruppen", choices = c("Kinder","Junioren","Adult 1","Adult 2","Adult 3","Senioren"),
                            multiple = TRUE, options = list(placeholder = "alle Altersgruppen")),
      shiny::conditionalPanel("input.view != 'nationen'", ns = ns,
        shiny::selectInput(ns("hobby"), "Wettbewerbe", lvl, selected = "perf")),
      shiny::conditionalPanel("input.view == 'orte'", ns = ns,
        shiny::selectInput(ns("preset"), "Turnierarten", TYPE_PRESETS, selected = "all"),
        shiny::selectizeInput(ns("types"), NULL, choices = TAF_EVENT_CHOICES, selected = unname(TAF_EVENT_CHOICES),
                              multiple = TRUE, options = list(plugins = list("remove_button"))),
        shiny::selectInput(ns("mode"), "Darstellung", c("Orte (zusammengefasst)" = "places", "Einzelne Turniere" = "events",
                                                         "Heatmap (Turnierdichte)" = "heat"), selected = "places"),
        shiny::selectInput(ns("size_by"), "Kreisgröße / Gewicht", c("Anzahl Turniere" = "n", "Anzahl Paarstarts" = "pairs"), selected = "n")),
      shiny::conditionalPanel("input.view == 'gebiete'", ns = ns,
        shiny::selectInput(ns("g_level"), "Kartenebene", c("4 TAF-Gebiete (N/O/W/S)" = "region", "16 Bundesländer" = "bl"), selected = "region"),
        shiny::selectInput(ns("g_metric"), "Kennzahl", REGION_METRICS, selected = "home_pairs"),
        note("Austragungsort = wo das Turnier stattfand. Heimat = Bundesland des Vereins der Paare (bzw. Gebiet der meistbesuchten Gebietsmeisterschaft). ",
             "Aktive Paare = mindestens ein Start in den letzten zwei Jahren des gewählten Zeitraums (in der Zeitreihe: im Jahr oder Vorjahr).")),
      shiny::conditionalPanel("input.view == 'reisen'", ns = ns,
        shiny::selectizeInput(ns("r_pair"), "Paar", choices = NULL,
                              options = list(placeholder = "leer = alle Paare (Hauptstrecken)", maxOptions = 50)),
        shiny::checkboxInput(ns("r_abroad"), "Auslandsturniere (meist Flug) einbeziehen", FALSE),
        note("Strecke = Vereinsort (Verein beim jeweiligen Turnier) → Turnierort. Eine Fahrt je Turnierwochenende, ",
             "Doppelstarts zählen einmal. km ≈ hin + zurück, Luftlinie × 1,3.")),
      shiny::conditionalPanel("input.view == 'nationen'", ns = ns,
        shiny::selectizeInput(ns("n_event"), "Turnierarten", c("Weltmeisterschaft" = "WM", "Europameisterschaft" = "EM", "World Cup" = "WC"),
                              selected = c("WM", "EM", "WC"), multiple = TRUE, options = list(plugins = list("remove_button"))),
        shiny::selectInput(ns("n_metric"), "Kennzahl", NATION_METRICS, selected = "medals"),
        shiny::selectInput(ns("n_mode"), "Darstellung", c("Länderflächen" = "choro", "Kreise auf Karte" = "circles"), selected = "choro"))
    ),
    bslib::navset_card_underline(id = ns("view"),
      bslib::nav_panel("TAF-Turnierorte", value = "orte",
        note(shiny::tags$b("TAF-Turnierorte:"), " alle nationalen TAF-Turniere (Ergebnisdatenbank ab 2008, davor aus Archiven 2000–2008) auf der Deutschlandkarte mit Bundesländern und TAF-Gebietsgrenzen."),
        plotly::plotlyOutput(ns("map"), height = "640px"),
        bslib::layout_columns(col_widths = c(6, 6),
          bslib::card(full_screen = TRUE, bslib::card_header("TAF-Paarstarts pro Saison nach Turnierart"), plotly::plotlyOutput(ns("trend"), height = "320px")),
          bslib::card(full_screen = TRUE, bslib::card_header("Häufigste TAF-Austragungsorte"), plotly::plotlyOutput(ns("venues"), height = "320px"))),
        bslib::card(bslib::card_header("TAF-Turniere"), DT::DTOutput(ns("table")))),
      bslib::nav_panel("TAF-Gebiete (N/O/W/S)", value = "gebiete",
        note(shiny::tags$b("TAF-Gebiete:"), " Kennzahlen je Gebiet (Reglement B.9.1) oder je Bundesland – Kartenebene und Kennzahl links wählen."),
        bslib::layout_columns(col_widths = c(7, 5),
          plotly::plotlyOutput(ns("g_map"), height = "600px"),
          shiny::div(
            shiny::h6(shiny::textOutput(ns("g_title"))),
            plotly::plotlyOutput(ns("g_bar"), height = "300px"),
            DT::DTOutput(ns("g_table")))),
        bslib::card(full_screen = TRUE, bslib::card_header(shiny::textOutput(ns("g_trend_title"), inline = TRUE)),
                    plotly::plotlyOutput(ns("g_trend"), height = "320px")),
        bslib::layout_columns(col_widths = c(5, 7),
          bslib::card(bslib::card_header("Gebietsaufteilung (Reglement 2026, B.9.1)"), DT::DTOutput(ns("g_def")),
            note("Neben der Vierteilung kennt das Reglement eine Drei- (NNO/W/SSO) und Zweiteilung (NNO/SSO) bei Bedarf. ",
                 "Ältere Zuordnungen sind online nicht belegt; beobachtet: kombinierte NDM/ODM 2024 und 2026, ODM erst ab 2011.")),
          bslib::card(bslib::card_header("Gebietsmeisterschaften: Paarstarts je Jahr"), plotly::plotlyOutput(ns("gm_size"), height = "320px")))),
      bslib::nav_panel("Reisewege", value = "reisen",
        note(shiny::tags$b("Reisewege:"), " wie weit Paare zu ihren Turnieren fahren – vom Ort ihres Vereins zum Turnierort. ",
             "Ohne Paar-Auswahl: die meistgefahrenen Strecken aller Paare. Auslandsturniere (Flug) nur mit Schalter."),
        bslib::layout_columns(col_widths = c(7, 5),
          plotly::plotlyOutput(ns("r_map"), height = "620px"),
          shiny::div(shiny::uiOutput(ns("r_kpis")),
                     shiny::h6(class = "mt-3", shiny::textOutput(ns("r_top_title"))),
                     plotly::plotlyOutput(ns("r_top"), height = "420px"))),
        bslib::layout_columns(col_widths = c(6, 6),
          bslib::card(full_screen = TRUE, bslib::card_header("Wie weit fahren die Paare? Ø einfache Anreise je Saison (Inland)"),
                      plotly::plotlyOutput(ns("r_trend"), height = "320px"),
                      note("Mittelwert und Median der einfachen Luftlinie Vereinsort → Turnierort über alle Fahrten der Saison (nur TAF-Turniere in Deutschland).")),
          bslib::card(full_screen = TRUE, bslib::card_header("Kilometer je Saison (Summe aller Paare, Inland)"),
                      plotly::plotlyOutput(ns("r_total"), height = "320px"),
                      note("Geschätzte Fahrstrecke hin und zurück. Weniger Turniere und Paare → weniger Kilometer insgesamt."))),
        bslib::card(bslib::card_header("Fahrten im Detail (ohne Paar-Auswahl: die 500 weitesten)"), DT::DTOutput(ns("r_table")))),
      bslib::nav_panel("IDO-Nationen (international)", value = "nationen",
        note(shiny::tags$b("IDO international:"), " Weltmeisterschaften, Europameisterschaften und World Cups Discofox nach Nation – getrennt von den nationalen TAF-Auswertungen."),
        bslib::layout_columns(col_widths = c(7, 5),
          plotly::plotlyOutput(ns("n_map"), height = "600px"),
          shiny::div(shiny::h6(shiny::textOutput(ns("n_title"))), plotly::plotlyOutput(ns("n_bar"), height = "560px"))),
        bslib::layout_columns(col_widths = c(6, 6),
          bslib::card(full_screen = TRUE, bslib::card_header("IDO-Medaillenspiegel Discofox"), DT::DTOutput(ns("n_medals"))),
          bslib::card(full_screen = TRUE, bslib::card_header("IDO-Medaillen je Jahr – Top-Nationen"), plotly::plotlyOutput(ns("n_trend"), height = "360px"))),
        note("Medaillen = Paarwettbewerbe; Jack & Jill zählt bei Starts mit. Nation = vom Paar gemeldete Nation; Schreibweisen vereinheitlicht."))
    )
  )
}

mod_map_server <- function(id, db) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$preset, {
      v <- switch(input$preset, all = unname(TAF_EVENT_CHOICES), major = c("DM", "NDM", "ODM", "WDM", "SDM"), dm = "DM",
                  geb = c("NDM", "ODM", "WDM", "SDM"), reg = "REG", unname(TAF_EVENT_CHOICES))
      shiny::updateSelectizeInput(session, "types", selected = v)
    }, ignoreInit = TRUE)

    # ---------- gemeinsame Startbasis ----------
    st <- shiny::reactive({
      s <- db$starts |> dplyr::filter(year >= input$years[1], year <= input$years[2])
      if (!identical(input$hobby, "all")) s <- s |> dplyr::filter(!level %in% c("Hobby/Breitensport", "Spaßturnier"))
      if (length(input$age)) s <- s |> dplyr::filter(age_group %in% input$age)
      s
    })

    # ================= 1) Turnierorte =================
    ev <- shiny::reactive({
      e <- db$events |> dplyr::filter(federation == "TAF", year >= input$years[1], year <= input$years[2])
      codes <- input$types; if (!length(codes)) codes <- unname(TAF_EVENT_CHOICES)
      if ("NDM" %in% codes || "ODM" %in% codes) codes <- c(codes, "NDM/ODM")
      if ("REG" %in% codes) codes <- c(codes, "OPEN")
      rc <- c(Nord = "NDM", Ost = "ODM", West = "WDM", "Süd" = "SDM")
      all_codes <- paste(e$event_codes, ifelse(is.na(e$title_regions), "", vapply(strsplit(e$title_regions, "|", fixed = TRUE), function(z) paste(rc[z], collapse = "|"), "")), sep = "|")
      e <- e[vapply(strsplit(all_codes, "[|/]"), function(z) any(z %in% codes), logical(1)), , drop = FALSE]
      if (length(input$age)) e <- e |> dplyr::filter(vapply(strsplit(age_groups, "|", fixed = TRUE), function(z) any(z %in% input$age), logical(1)))
      e
    })

    # Deutschlandkarte als Vektorgrafik: Bundesländer (dünn) + TAF-Gebiete (kräftig), darauf Turnierorte bzw. Dichte
    germany_base <- function() {
      p <- plotly::plot_ly()
      for (nm in names(POLY_BL)) {
        pp <- POLY_BL[[nm]]; reg <- BL_INFO$region[match(nm, BL_INFO$bundesland)]
        p <- p |> plotly::add_polygons(x = pp$x, y = pp$y, fillcolor = grDevices::adjustcolor(REGION_COL[[reg]], alpha.f = 0.07),
                                       line = list(color = "#c9c7c1", width = 0.8), text = paste0(nm, " · Gebiet ", reg),
                                       hoverinfo = "text", hoveron = "fills", showlegend = FALSE, inherit = FALSE)
      }
      for (nm in names(POLY_REG)) {
        pp <- POLY_REG[[nm]]
        p <- p |> plotly::add_paths(x = pp$x, y = pp$y, line = list(color = "#52514e", width = 1.6), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
      }
      p
    }
    # ===================== Reisewege =====================
    shiny::updateSelectizeInput(session, "r_pair", server = TRUE, selected = "",
      choices = if (!is.null(db$reisen_paare)) c("alle Paare" = "", stats::setNames(db$reisen_paare$pair_id,
        paste0(db$reisen_paare$pair_label, "  (", db$reisen_paare$heimat, ")"))) else character())
    fkm <- function(x) formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")
    fkm_kurz <- function(x) if (x >= 1e6) paste(formatC(x / 1e6, format = "f", digits = 2, decimal.mark = ","), "Mio.") else fkm(x)
    rr <- shiny::reactive({
      shiny::req(!is.null(db$reisen))
      x <- db$reisen |> dplyr::filter(!is.na(km_luftlinie), year >= input$years[1], year <= input$years[2])
      if (!isTRUE(input$r_abroad)) x <- x |> dplyr::filter(!ausland)
      x
    })
    rp <- shiny::reactive({ x <- rr(); if (nzchar(input$r_pair %||% "")) x |> dplyr::filter(pair_id == input$r_pair) else x })
    output$r_map <- plotly::renderPlotly({
      x <- rp(); shiny::validate(shiny::need(nrow(x) > 0, "Keine Fahrten für diese Auswahl."))
      einzel <- nzchar(input$r_pair %||% "")
      inl <- x |> dplyr::filter(!ausland)
      f <- inl |> dplyr::group_by(heimat, h_lat, h_lon, city, e_lat, e_lon) |>
        dplyr::summarise(n = dplyr::n(), km = round(mean(km_luftlinie)), paare = dplyr::n_distinct(pair_id), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(n))
      if (!einzel) f <- utils::head(f |> dplyr::filter(km > 20), 250)
      p <- germany_base()
      if (nrow(f)) {
        f$stufe <- if (einzel) "Fahrt" else cut(f$n, c(0, 4, 12, Inf), labels = c("bis 4 Fahrten", "5–12 Fahrten", "mehr als 12 Fahrten"))
        breite <- c("Fahrt" = 1.6, "bis 4 Fahrten" = 0.8, "5–12 Fahrten" = 1.8, "mehr als 12 Fahrten" = 3.4)
        for (st in unique(as.character(f$stufe))) {
          d <- f[f$stufe == st, ]
          xs <- as.vector(rbind(d$h_lon, d$e_lon, NA)); ys <- as.vector(rbind(d$h_lat, d$e_lat, NA))
          p <- p |> plotly::add_paths(x = xs, y = ys, line = list(color = grDevices::adjustcolor(PAL[["blue"]], alpha.f = if (einzel) 0.55 else 0.45), width = breite[[st]]),
                                      hoverinfo = "skip", name = st, showlegend = !einzel, inherit = FALSE)
        }
        ziele <- f |> dplyr::group_by(city, e_lat, e_lon) |> dplyr::summarise(n = sum(n), .groups = "drop")
        ziele$sz <- 6 + 22 * sqrt(ziele$n / max(ziele$n))
        p <- p |> plotly::add_markers(data = ziele, x = ~e_lon, y = ~e_lat, name = "Turnierort",
                                      marker = list(color = PAL[["orange"]], size = ziele$sz, line = list(color = "#fff", width = 1)),
                                      text = ~paste0("<b>", city, "</b><br>", n, " Fahrten"), hoverinfo = "text", inherit = FALSE)
        heim <- f |> dplyr::group_by(heimat, h_lat, h_lon) |> dplyr::summarise(n = sum(n), .groups = "drop")
        p <- p |> plotly::add_markers(data = heim, x = ~h_lon, y = ~h_lat, name = "Vereinsort", symbol = I("diamond"),
                                      marker = list(color = INK$primary %||% "#0b0b0b", size = if (einzel) 13 else 7, line = list(color = "#fff", width = 1)),
                                      text = ~paste0("<b>", heimat, "</b> (Vereinsort)<br>", n, " Fahrten"), hoverinfo = "text", inherit = FALSE)
        if (einzel) p <- p |> plotly::add_text(data = ziele, x = ~e_lon, y = ~e_lat, text = ~city, textposition = "top center",
                                               textfont = list(size = 10, color = INK$secondary %||% "#52514e"), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
      }
      germany_layout(p)
    })
    output$r_kpis <- shiny::renderUI({
      x <- rp(); shiny::req(nrow(x) > 0)
      inl <- x[!x$ausland, ]; aus <- x[x$ausland, ]; nj <- dplyr::n_distinct(x$year)
      bslib::layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
        kpi("Fahrten Inland", fkm(nrow(inl)), if (nzchar(input$r_pair %||% "")) paste(unique(inl$heimat[order(inl$event_date)]), collapse = " → ") else paste0(fkm(dplyr::n_distinct(inl$pair_id)), " Paare")),
        kpi("km Inland ≈", fkm_kurz(sum(inl$km_fahrt)), if (nzchar(input$r_pair %||% "")) paste0("≈ ", fkm(sum(inl$km_fahrt) / max(1, dplyr::n_distinct(inl$year))), " km je Saison") else "hin + zurück, alle Paare"),
        kpi("Ø Anreise km", fkm(mean(inl$km_luftlinie)), paste0("einfach · Median ", fkm(stats::median(inl$km_luftlinie)))),
        if (isTRUE(input$r_abroad)) kpi("Ausland (Flug)", fkm(nrow(aus)), paste0("≈ ", fkm(sum(aus$km_fahrt)), " km")) else NULL)
    })
    output$r_top_title <- shiny::renderText(if (nzchar(input$r_pair %||% "")) "Weiteste Fahrten" else "Vielfahrer im Zeitraum (km, hin + zurück)")
    output$r_top <- plotly::renderPlotly({
      x <- rp(); shiny::req(nrow(x) > 0)
      if (nzchar(input$r_pair %||% "")) {
        d <- x |> dplyr::arrange(dplyr::desc(km_luftlinie)) |> utils::head(15) |>
          dplyr::mutate(lab = paste0(city, " ", format(event_date, "%d.%m.%Y")), lab = factor(lab, rev(unique(lab))))
        p <- plotly::plot_ly(d, y = ~lab, x = ~km_luftlinie, type = "bar", orientation = "h",
                             marker = list(color = ifelse(d$ausland, "#a6c9f1", PAL[["blue"]])),
                             text = ~paste0(event_title, "<br>ab ", heimat, ": ", km_luftlinie, " km"), hoverinfo = "text", textposition = "none")
        plotly_base(p, xaxis = list(title = "km einfach (Luftlinie)"), yaxis = list(title = ""), margin = list(l = 150))
      } else {
        d <- x |> dplyr::group_by(pair_label) |> dplyr::summarise(km = sum(km_fahrt), n = dplyr::n(), .groups = "drop") |>
          dplyr::arrange(dplyr::desc(km)) |> utils::head(15) |> dplyr::mutate(pair_label = factor(pair_label, rev(pair_label)))
        p <- plotly::plot_ly(d, y = ~pair_label, x = ~km, type = "bar", orientation = "h", marker = list(color = PAL[["blue"]]),
                             text = ~paste0(pair_label, "<br>", fkm(km), " km in ", n, " Fahrten"), hoverinfo = "text", textposition = "none")
        plotly_base(p, xaxis = list(title = "km (hin + zurück, geschätzt)"), yaxis = list(title = ""), margin = list(l = 220))
      }
    })
    trend_data <- shiny::reactive({
      shiny::req(!is.null(db$reisen))
      db$reisen |> dplyr::filter(!is.na(km_luftlinie), !ausland, grepl("TAF|offen", federation)) |>
        dplyr::group_by(year) |> dplyr::summarise(mittel = mean(km_luftlinie), median = stats::median(km_luftlinie),
                                                  km = sum(km_fahrt), fahrten = dplyr::n(), paare = dplyr::n_distinct(pair_id), .groups = "drop") |>
        dplyr::filter(fahrten >= 30)
    })
    output$r_trend <- plotly::renderPlotly({
      d <- trend_data()
      p <- plotly::plot_ly(d, x = ~year) |>
        plotly::add_lines(y = ~mittel, name = "Mittelwert", line = list(color = PAL[["blue"]], width = 2.5),
                          hovertemplate = "%{x}: Ø %{y:.0f} km<extra></extra>") |>
        plotly::add_lines(y = ~median, name = "Median", line = list(color = PAL[["orange"]], width = 2, dash = "dot"),
                          hovertemplate = "%{x}: Median %{y:.0f} km<extra></extra>")
      plotly_base(p, xaxis = list(title = "", dtick = 2), yaxis = list(title = "km einfach (Luftlinie)", rangemode = "tozero"),
                  legend = list(orientation = "h", y = -0.15))
    })
    output$r_total <- plotly::renderPlotly({
      d <- trend_data()
      p <- plotly::plot_ly(d, x = ~year, y = ~km, type = "bar", marker = list(color = PAL[["blue"]]),
                           text = ~paste0(year, ": ", fkm(km), " km · ", fahrten, " Fahrten · ", paare, " Paare"), hoverinfo = "text", textposition = "none")
      plotly_base(p, xaxis = list(title = "", dtick = 2), yaxis = list(title = "km (hin + zurück)"))
    })
    output$r_table <- DT::renderDT({
      x <- rp(); shiny::req(nrow(x) > 0)
      einzel <- nzchar(input$r_pair %||% "")
      x <- x |> dplyr::arrange(dplyr::desc(event_date))
      if (!einzel) x <- utils::head(x |> dplyr::arrange(dplyr::desc(km_luftlinie)), 500)   # alle Paare: die 500 weitesten Fahrten
      x |> dplyr::transmute(Datum = as.Date(event_date), Paar = pair_label, Turnier = event_title, Ort = city, ab = heimat,
                            `km einfach` = km_luftlinie, `km hin+zurück ≈` = km_fahrt, Ausland = ifelse(ausland, "ja", "")) |>
        DT::datatable(rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE,
                      language = list(search = "Suche:", info = "_START_–_END_ von _TOTAL_", paginate = list(previous = "‹", `next` = "›")))) |>
        dt_datum()
    })

    germany_layout <- function(p) {
      plotly::layout(p, xaxis = list(visible = FALSE, range = c(5.6, 15.3)),
                     yaxis = list(visible = FALSE, range = c(47.2, 55.1), scaleanchor = "x", scaleratio = 1 / cos(51 * pi / 180)),
                     margin = list(l = 0, r = 0, t = 0, b = 0), hovermode = "closest", plot_bgcolor = "rgba(0,0,0,0)", paper_bgcolor = "rgba(0,0,0,0)",
                     legend = list(orientation = "h", x = 0.01, y = 0.01, bgcolor = "rgba(255,255,255,0.9)", bordercolor = INK$axis, borderwidth = 1)) |>
        plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
    }
    output$map <- plotly::renderPlotly({
      e <- ev() |> dplyr::filter(!is.na(lat), lon > 5, lon < 16, lat > 47, lat < 55.5)
      shiny::validate(shiny::need(nrow(e) > 0, "Keine TAF-Turniere mit Koordinaten für diese Auswahl."))
      p <- germany_base()
      w_pairs <- identical(input$size_by, "pairs")
      if (input$mode == "heat") {
        # eigene Dichtekarte: Kernel-Dichte auf einem Gitter, gewichtet nach Turnieren bzw. Paarstarts
        w <- if (w_pairs) pmax(e$n_pairs, 1) else rep(1, nrow(e))
        gx <- seq(5.6, 15.3, length.out = 120); gy <- seq(47.2, 55.1, length.out = 110); bw <- 0.45
        z <- matrix(0, length(gy), length(gx))
        for (i in seq_len(nrow(e))) z <- z + w[i] * outer(gy, gx, function(yy, xx) exp(-(((xx - e$lon[i]) * cos(51 * pi / 180))^2 + (yy - e$lat[i])^2) / (2 * bw^2)))
        z[z < max(z) * 0.03] <- NA
        p <- p |> plotly::add_trace(type = "contour", x = gx, y = gy, z = z, inherit = FALSE, showscale = TRUE, opacity = 0.75,
                                    contours = list(coloring = "fill", showlines = FALSE), line = list(width = 0), ncontours = 14,
                                    colorscale = list(c(0, "#fff3b0"), c(0.35, "#fdb84f"), c(0.7, "#ea5f2b"), c(1, "#9c1d1d")),
                                    colorbar = list(title = if (w_pairs) "Paarstarts" else "Turniere", thickness = 12, len = 0.5, tickvals = NULL, showticklabels = FALSE),
                                    hoverinfo = "skip", name = "Dichte")
        top <- e |> dplyr::count(city, lat, lon, sort = TRUE) |> utils::head(8)
        p <- p |> plotly::add_text(data = top, x = ~lon, y = ~lat, text = ~city, textfont = list(size = 11, color = "#0b0b0b"),
                                   hovertext = ~paste0(city, ": ", n, " Turniere"), hoverinfo = "text", showlegend = FALSE, inherit = FALSE)
      } else {
        if (input$mode == "places") {
          d <- e |> dplyr::group_by(city, lat, lon) |>
            dplyr::summarise(n = dplyr::n(), years = paste0(min(year), "–", max(year)),
                             grp = names(sort(table(map_group), decreasing = TRUE))[1],
                             types = paste(sort(unique(main_code)), collapse = ", "), pairs = sum(n_pairs), .groups = "drop") |>
            dplyr::mutate(size = if (w_pairs) 7 + 32 * sqrt(pairs / max(pairs)) else 7 + 32 * sqrt(n / max(n)),
                          txt = paste0("<b>", city, "</b><br>", n, " Turniere (", years, ")<br>", types, "<br>", pairs, " Paarstarts gesamt"))
        } else {
          d <- e |> dplyr::group_by(city) |>
            dplyr::mutate(k = dplyr::row_number(), lat = lat + ifelse(dplyr::n() > 1, 0.04 * sin(k), 0),
                          lon = lon + ifelse(dplyr::n() > 1, 0.06 * cos(k), 0)) |> dplyr::ungroup() |>
            dplyr::mutate(grp = map_group, size = 6 + 2 * sqrt(pmax(n_pairs, 1)),
                          txt = paste0("<b>", event_title, "</b><br>", fmt_date(date_from), " · ", city,
                                       ifelse(is.na(venue), "", paste0("<br>", venue)), "<br>", n_pairs, " Paare · ", n_competitions, " Wettbewerbe"))
        }
        for (g in intersect(names(MAP_COL), unique(d$grp))) {
          dg <- d |> dplyr::filter(grp == g)
          p <- p |> plotly::add_markers(data = dg, x = ~lon, y = ~lat, name = g, text = ~txt, hoverinfo = "text", inherit = FALSE,
                                        marker = list(size = ~size, color = MAP_COL[[g]], opacity = 0.8, sizemode = "diameter",
                                                      line = list(color = "white", width = 1)))
        }
      }
      germany_layout(p)
    })

    output$trend <- plotly::renderPlotly({
      e <- ev() |> dplyr::group_by(year, map_group) |> dplyr::summarise(pairs = sum(n_pairs), .groups = "drop")
      shiny::validate(shiny::need(nrow(e) > 0, "Keine Daten."))
      p <- plotly::plot_ly()
      for (g in intersect(names(MAP_COL), unique(e$map_group))) {
        eg <- e |> dplyr::filter(map_group == g)
        p <- p |> plotly::add_bars(data = eg, x = ~year, y = ~pairs, name = g, marker = list(color = MAP_COL[[g]]),
                                   text = ~paste0(year, " · ", g, ": ", pairs, " Paarstarts"), hoverinfo = "text", textposition = "none")
      }
      plotly_base(p, barmode = "stack", bargap = 0.15, xaxis = list(title = "", dtick = 2),
                  yaxis = list(title = "Paarstarts", gridcolor = INK$grid), legend = list(orientation = "h", y = -0.2))
    })
    output$venues <- plotly::renderPlotly({
      v <- ev() |> dplyr::count(city, sort = TRUE) |> dplyr::filter(!is.na(city)) |> utils::head(15)
      shiny::validate(shiny::need(nrow(v) > 0, "Keine Daten."))
      p <- plotly::plot_ly(v, y = ~stats::reorder(city, n), x = ~n, type = "bar", orientation = "h",
                           marker = list(color = PAL[["blue"]]), text = ~n, textposition = "outside",
                           hovertemplate = "%{y}: %{x} Turniere<extra></extra>")
      plotly_base(p, xaxis = list(title = "Turniere", gridcolor = INK$grid), yaxis = list(title = ""), margin = list(l = 140))
    })
    output$table <- DT::renderDT({
      ev() |> dplyr::arrange(dplyr::desc(date_from)) |>
        dplyr::transmute(Datum = date_from, Verband = federation, Art = main_code, Turnier = event_title, Ort = city,
                         Halle = venue, Ausrichter = organizer, Paare = n_pairs, Wettbewerbe = n_competitions,
                         Altersgruppen = age_groups, Quelle = sprintf('<a href="%s" target="_blank">Link</a>', source_url)) |>
        dt_de(escape = FALSE)
    })

    # ================= 2) TAF-Gebiete & Bundesländer =================
    # Kennzahl je Einheit (Gebiet oder Bundesland) und optional je Jahr
    region_metric <- function(s, unit, metric, by_year = FALSE) {
      venue_col <- if (unit == "region") "venue_region" else "bundesland"
      home_col <- if (unit == "region") "home_region" else "home_bundesland"
      grp <- function(d, col) { d$unit <- d[[col]]; d <- d[!is.na(d$unit), ]; if (by_year) dplyr::group_by(d, unit, year) else dplyr::group_by(d, unit) }
      taf <- s |> dplyr::filter(federation != "IDO", start_type == "Paar")
      out <- switch(metric,
        venue_events = grp(taf, venue_col) |> dplyr::summarise(value = dplyr::n_distinct(event_id), .groups = "drop"),
        venue_starts = grp(taf, venue_col) |> dplyr::summarise(value = dplyr::n(), .groups = "drop"),
        home_pairs_all = grp(taf, home_col) |> dplyr::summarise(value = dplyr::n_distinct(pair_id), .groups = "drop"),
        # aktiv = Start im Jahr oder im Vorjahr (wie Ranglisten); ohne Jahresaufteilung: die letzten 2 Jahre des Zeitraums
        home_pairs = if (by_year) {
          d <- taf[!is.na(taf[[home_col]]), ]
          yrs <- sort(unique(d$year))
          dplyr::bind_rows(lapply(yrs, function(y) { dy <- d[d$year %in% c(y - 1, y), ]; dy$unit <- dy[[home_col]]
            dy |> dplyr::group_by(unit) |> dplyr::summarise(value = dplyr::n_distinct(pair_id), .groups = "drop") |> dplyr::mutate(year = y) }))
        } else grp(taf |> dplyr::filter(year >= input$years[2] - 1), home_col) |> dplyr::summarise(value = dplyr::n_distinct(pair_id), .groups = "drop"),
        home_starts = grp(taf, home_col) |> dplyr::summarise(value = dplyr::n(), .groups = "drop"),
        dm_medals = grp(taf |> dplyr::filter(event_code == "DM", podium), home_col) |> dplyr::summarise(value = dplyr::n(), .groups = "drop"),
        dm_titles = grp(taf |> dplyr::filter(event_code == "DM", win, perf_class %in% "S"), home_col) |> dplyr::summarise(value = dplyr::n(), .groups = "drop"),
        gm_titles = grp(taf |> dplyr::filter(region_title), home_col) |> dplyr::summarise(value = dplyr::n(), .groups = "drop"),
        elo_top10 = {
          e <- db$elo |> dplyr::mutate(year = as.integer(format(event_date, "%Y"))) |>
            dplyr::filter(year >= input$years[1], year <= input$years[2])
          e <- if (by_year) dplyr::group_by(e, pair_id, year) else dplyr::group_by(e, pair_id)
          e <- e |> dplyr::summarise(elo = dplyr::last(elo_after), .groups = "drop") |>
            dplyr::left_join(db$pairs |> dplyr::select(pair_id, home_region, home_bundesland), by = "pair_id")
          grp(e, home_col) |> dplyr::summarise(value = mean(utils::head(sort(elo, decreasing = TRUE), 10)), n = dplyr::n(), .groups = "drop") |>
            dplyr::filter(n >= 3) |> dplyr::select(-n)
        })
      out
    }
    g_lab <- shiny::reactive(names(REGION_METRICS)[REGION_METRICS == input$g_metric])
    g_data <- shiny::reactive(region_metric(st(), input$g_level, input$g_metric))
    output$g_title <- shiny::renderText(paste0(g_lab(), " · ", input$years[1], "–", input$years[2]))
    output$g_trend_title <- shiny::renderText(paste0(g_lab(), " je Jahr und TAF-Gebiet"))

    output$g_map <- plotly::renderPlotly({
      d <- g_data()
      shiny::validate(shiny::need(nrow(d) > 0, "Keine Daten für diese Auswahl."))
      if (input$g_level == "region") {
        info <- REGION_INFO |> dplyr::rename(unit = region) |> dplyr::left_join(d, by = "unit") |> dplyr::mutate(value = dplyr::coalesce(value, 0))
        choro_map(POLY_REG, info$unit, info$value, unit_label = "",
                  hover = paste0("<b>Gebiet ", info$unit, "</b><br>", info$laender, "<br>", g_lab(), ": <b>", fmt_val(info$value, input$g_metric), "</b>"),
                  labels = paste0("<b>", info$unit, "</b><br>", fmt_val(info$value, input$g_metric)), lab_lat = info$lat, lab_lon = info$lon,
                  outline = POLY_REG, xlim = c(5.6, 15.3), ylim = c(47.2, 55.1))
      } else {
        info <- BL_INFO |> dplyr::rename(unit = bundesland) |> dplyr::left_join(d, by = "unit") |> dplyr::mutate(value = dplyr::coalesce(value, 0))
        choro_map(POLY_BL, info$unit, info$value,
                  hover = paste0("<b>", info$unit, "</b> · Gebiet ", info$region, "<br>", g_lab(), ": <b>", fmt_val(info$value, input$g_metric), "</b>"),
                  labels = ifelse(info$kurz %in% c("HB", "HH", "BE", "SL"), "", paste0(info$kurz, "<br>", fmt_val(info$value, input$g_metric))),
                  lab_lat = info$lat, lab_lon = info$lon, outline = POLY_REG, xlim = c(5.6, 15.3), ylim = c(47.2, 55.1))
      }
    })
    output$g_bar <- plotly::renderPlotly({
      d <- g_data()
      shiny::validate(shiny::need(nrow(d) > 0, "Keine Daten."))
      reg <- if (input$g_level == "region") d$unit else BL_INFO$region[match(d$unit, BL_INFO$bundesland)]
      d$col <- unname(REGION_COL[reg])
      p <- plotly::plot_ly(d, y = ~stats::reorder(unit, value), x = ~value, type = "bar", orientation = "h",
                           marker = list(color = ~col), text = ~fmt_val(value, input$g_metric), textposition = "outside", cliponaxis = FALSE,
                           hovertemplate = "%{y}: %{text}<extra></extra>")
      xr <- if (input$g_metric == "elo_top10") list(title = "", range = c(1400, max(d$value) + 40), gridcolor = INK$grid) else list(title = "", range = c(0, max(d$value) * 1.15), gridcolor = INK$grid)
      plotly_base(p, xaxis = xr, yaxis = list(title = ""), margin = list(l = 150, r = 30), showlegend = FALSE)
    })
    output$g_table <- DT::renderDT({
      s <- st() |> dplyr::filter(federation != "IDO", start_type == "Paar", !is.na(home_region))
      s |> dplyr::group_by(Gebiet = home_region) |>
        dplyr::summarise(`Paare gesamt` = dplyr::n_distinct(pair_id), `davon aktiv` = dplyr::n_distinct(pair_id[year >= input$years[2] - 1]), Starts = dplyr::n(),
                         `DM-Medaillen` = sum(event_code == "DM" & podium, na.rm = TRUE),
                         `Gebietstitel` = sum(region_title, na.rm = TRUE),
                         `Ø Leistungsindex` = sprintf("%.0f %%", 100 * mean(rel_place, na.rm = TRUE)), .groups = "drop") |>
        DT::datatable(rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
    })
    output$g_trend <- plotly::renderPlotly({
      d <- region_metric(st(), "region", input$g_metric, by_year = TRUE)
      shiny::validate(shiny::need(nrow(d) > 0, "Keine Daten."))
      p <- plotly::plot_ly()
      line <- input$g_metric == "elo_top10"
      for (g in names(REGION_COL)) {
        dg <- d |> dplyr::filter(unit == g) |> dplyr::arrange(year)
        if (!nrow(dg)) next
        p <- if (line) p |> plotly::add_trace(data = dg, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", name = g,
                                              line = list(color = REGION_COL[[g]], width = 2), marker = list(color = REGION_COL[[g]], size = 7),
                                              hovertemplate = paste0("%{x} · ", g, ": %{y:.0f}<extra></extra>"))
             else p |> plotly::add_bars(data = dg, x = ~year, y = ~value, name = g, marker = list(color = REGION_COL[[g]]),
                                        hovertemplate = paste0("%{x} · ", g, ": %{y}<extra></extra>"))
      }
      plotly_base(p, barmode = "stack", bargap = 0.15, xaxis = list(title = "", dtick = 2),
                  yaxis = list(title = g_lab(), gridcolor = INK$grid), legend = list(orientation = "h", y = -0.2))
    })
    output$g_def <- DT::renderDT(DT::datatable(GEBIETE, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)))
    output$gm_size <- plotly::renderPlotly({
      x <- st() |> dplyr::filter(!is.na(title_region), start_type == "Paar") |> dplyr::count(year, title_region)
      shiny::validate(shiny::need(nrow(x) > 0, "Keine Gebietsmeisterschaften in der Auswahl."))
      p <- plotly::plot_ly()
      for (g in names(REGION_COL)) {
        dg <- x |> dplyr::filter(title_region == g)
        if (nrow(dg)) p <- p |> plotly::add_bars(data = dg, x = ~year, y = ~n, name = paste0(substr(g, 1, 1), "DM"), marker = list(color = REGION_COL[[g]]),
                                                 hovertemplate = paste0("%{x} · ", g, ": %{y} Paarstarts<extra></extra>"))
      }
      plotly_base(p, barmode = "stack", bargap = 0.15, xaxis = list(title = "", dtick = 2),
                  yaxis = list(title = "Paarstarts", gridcolor = INK$grid), legend = list(orientation = "h", y = -0.2))
    })

    # ================= 3) Nationen (IDO) =================
    ido <- shiny::reactive({
      st() |> dplyr::filter(federation == "IDO", event_code %in% input$n_event, !is.na(nation))
    })
    n_lab <- shiny::reactive(names(NATION_METRICS)[NATION_METRICS == input$n_metric])
    n_data <- shiny::reactive({
      s <- ido()
      if (input$n_metric == "hosted") {
        e <- db$events |> dplyr::filter(federation == "IDO", year >= input$years[1], year <= input$years[2],
                                       vapply(strsplit(event_codes, "|", fixed = TRUE), function(z) any(z %in% input$n_event), logical(1)))
        return(e |> dplyr::mutate(nation = harmonize_nation_app(country)) |> dplyr::count(nation, name = "value"))
      }
      s |> dplyr::group_by(nation) |>
        dplyr::summarise(value = switch(input$n_metric,
          starts = dplyr::n(), pairs = dplyr::n_distinct(pair_id[start_type == "Paar"]),
          medals = sum(podium & start_type == "Paar", na.rm = TRUE), titles = sum(win & start_type == "Paar", na.rm = TRUE),
          finals = sum(final & start_type == "Paar", na.rm = TRUE), rel = mean(rel_place[start_type == "Paar"], na.rm = TRUE)),
          n = dplyr::n(), .groups = "drop") |>
        dplyr::filter(input$n_metric != "rel" | n >= 5) |> dplyr::select(nation, value)
    })
    output$n_title <- shiny::renderText(paste0(n_lab(), " · ", paste(input$n_event, collapse = "/"), " · ", input$years[1], "–", input$years[2]))
    output$n_map <- plotly::renderPlotly({
      d <- n_data() |> dplyr::inner_join(NATION_INFO, by = "nation") |> dplyr::filter(value > 0)
      shiny::validate(shiny::need(nrow(d) > 0, "Keine IDO-Daten für diese Auswahl."))
      if (input$n_mode == "circles") {
        mx <- max(d$value)
        d <- d |> dplyr::mutate(size = 16 + 60 * sqrt(value / mx), de = nation == "Germany")
        p <- plotly::plot_ly()
        for (k in c(FALSE, TRUE)) {
          dk <- d |> dplyr::filter(de == k)
          if (!nrow(dk)) next
          p <- p |> plotly::add_trace(data = dk, type = MAP_TRACE, mode = "markers+text", lat = ~lat, lon = ~lon,
                                      name = if (k) "Deutschland" else "andere Nationen",
                                      text = ~fmt_val(value, input$n_metric), textfont = list(color = "white", size = 12),
                                      hovertext = ~paste0("<b>", land, "</b><br>", n_lab(), ": ", fmt_val(value, input$n_metric)), hoverinfo = "text",
                                      marker = list(size = ~size, color = if (k) PAL[["blue"]] else PAL[["red"]], opacity = 0.82, sizemode = "diameter"))
        }
        return(map_layout(p, 50.5, 16, 3.1))
      }
      choro_map(POLY_EU, d$nation, d$value, base = POLY_EU,
                hover = paste0("<b>", d$land, "</b><br>", n_lab(), ": <b>", fmt_val(d$value, input$n_metric), "</b>"),
                labels = fmt_val(d$value, input$n_metric), lab_lat = d$lat, lab_lon = d$lon,
                xlim = c(-10, 42), ylim = c(36, 64))
    })
    output$n_bar <- plotly::renderPlotly({
      d <- n_data() |> dplyr::left_join(NATION_INFO |> dplyr::select(nation, land), by = "nation") |>
        dplyr::mutate(land = dplyr::coalesce(land, nation), col = ifelse(nation == "Germany", PAL[["blue"]], PAL[["red"]])) |>
        dplyr::arrange(dplyr::desc(value)) |> utils::head(20)
      shiny::validate(shiny::need(nrow(d) > 0, "Keine Daten."))
      p <- plotly::plot_ly(d, y = ~stats::reorder(land, value), x = ~value, type = "bar", orientation = "h", marker = list(color = ~col),
                           text = ~fmt_val(value, input$n_metric), textposition = "outside", cliponaxis = FALSE, hovertemplate = "%{y}: %{text}<extra></extra>")
      plotly_base(p, xaxis = list(title = "", gridcolor = INK$grid), yaxis = list(title = ""), margin = list(l = 110), showlegend = FALSE)
    })
    output$n_medals <- DT::renderDT({
      ido() |> dplyr::filter(start_type == "Paar") |> dplyr::group_by(nation) |>
        dplyr::summarise(Gold = sum(place_num == 1, na.rm = TRUE), Silber = sum(place_num == 2, na.rm = TRUE),
                         Bronze = sum(place_num == 3, na.rm = TRUE), Starts = dplyr::n(), Paare = dplyr::n_distinct(pair_id), .groups = "drop") |>
        dplyr::left_join(NATION_INFO |> dplyr::select(nation, land), by = "nation") |>
        dplyr::mutate(Nation = dplyr::coalesce(land, nation)) |> dplyr::arrange(dplyr::desc(Gold), dplyr::desc(Silber), dplyr::desc(Bronze)) |>
        dplyr::transmute(Nation, Gold, Silber, Bronze, Gesamt = Gold + Silber + Bronze, Starts, Paare) |>
        DT::datatable(rownames = FALSE, options = list(dom = "tp", pageLength = 12, scrollX = TRUE, language = DT_DE))
    })
    output$n_trend <- plotly::renderPlotly({
      d <- ido() |> dplyr::filter(podium, start_type == "Paar") |> dplyr::count(year, nation)
      shiny::validate(shiny::need(nrow(d) > 0, "Keine Medaillen in der Auswahl."))
      top <- d |> dplyr::group_by(nation) |> dplyr::summarise(n = sum(n)) |> dplyr::arrange(dplyr::desc(n)) |> utils::head(5) |> dplyr::pull(nation)
      d <- d |> dplyr::mutate(nation = ifelse(nation %in% top, nation, "Andere")) |> dplyr::count(year, nation, wt = n)
      cols <- c(Germany = PAL[["blue"]], setNames(c(PAL[["red"]], PAL[["aqua"]], PAL[["yellow"]], PAL[["violet"]]), setdiff(top, "Germany")[1:4]), Andere = "#b5b3ad")
      p <- plotly::plot_ly()
      for (g in c(top, "Andere")) {
        dg <- d |> dplyr::filter(nation == g)
        if (!nrow(dg)) next
        lab <- NATION_INFO$land[match(g, NATION_INFO$nation)] %||% g
        if (is.na(lab)) lab <- g
        p <- p |> plotly::add_bars(data = dg, x = ~year, y = ~n, name = lab, marker = list(color = cols[[g]]),
                                   hovertemplate = paste0("%{x} · ", lab, ": %{y} Medaillen<extra></extra>"))
      }
      plotly_base(p, barmode = "stack", bargap = 0.15, xaxis = list(title = "", dtick = 2),
                  yaxis = list(title = "Medaillen", gridcolor = INK$grid), legend = list(orientation = "h", y = -0.2))
    })
  })
}

harmonize_nation_app <- function(x) dplyr::recode(x, "Schweiz" = "Switzerland", "Deutschland" = "Germany", "Italien" = "Italy",
                                                  "Russian Federation" = "Russia", "Turkey" = "Türkiye", .default = x)
