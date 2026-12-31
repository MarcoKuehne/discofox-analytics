# =============================================================================
# mod_pair.R – Paaranalyse: Profil, Verlauf, Elo, Saisons, Rivalen
# =============================================================================

# Suche unabhängig von Umlauten/Akzenten/Groß-Klein: "Kühne" = "kuehne" = "KUHNE"
fold <- function(x) {
  x <- tolower(x)
  x <- gsub("ä", "ae", x); x <- gsub("ö", "oe", x); x <- gsub("ü", "ue", x); x <- gsub("ß", "ss", x)
  x <- iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = "")
  gsub("ue", "u", gsub("oe", "o", gsub("ae", "a", x)))
}

pair_data <- function(starts, ids, years, feds, types) {
  starts |>
    dplyr::filter(pair_id %in% ids, year >= years[1], year <= years[2],
                  federation %in% feds, start_type %in% types) |>
    dplyr::mutate(series = ifelse(federation == "IDO" & start_type == "Paar", "IDO international", series))
}

mod_pair_ui <- function(id, years) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(fillable = FALSE, 
    sidebar = bslib::sidebar(
      width = 320, title = "Auswahl",
      shiny::textInput(ns("q"), "Freitextsuche", placeholder = "Name, Nachname oder Verein …"),
      shiny::uiOutput(ns("hits")),
      shiny::selectizeInput(ns("pair"), "Paar", choices = NULL,
                            options = list(placeholder = "oder hier tippen …", maxOptions = 50)),
      shiny::selectizeInput(ns("compare"), "Vergleichspaare (max. 3)", choices = NULL, multiple = TRUE,
                            options = list(maxItems = 3, placeholder = "optional")),
      shiny::sliderInput(ns("years"), "Zeitraum", min = years[1], max = years[2], value = years, sep = "", step = 1),
      shiny::checkboxGroupInput(ns("feds"), "Verband", c("TAF (national)" = "TAF", "IDO (international)" = "IDO",
                                                         "Archiv vor 2008 (offen/andere)" = "offen/andere"),
                                selected = c("TAF", "IDO", "offen/andere")),
      shiny::checkboxGroupInput(ns("types"), "Wettbewerbe", c("Paar" = "Paar", "Kür" = "Kür", "Formation" = "Formation"),
                                selected = c("Paar", "Kür", "Formation"), inline = TRUE),
      shiny::radioButtons(ns("metric"), "Y-Achse",
                          c("Platzierung" = "place", "Leistungsindex (% geschlagene Paare)" = "rel"),
                          selected = "place"),
      shiny::checkboxInput(ns("labels"), "Turnierkürzel anzeigen", FALSE),
      note("Farbe = Altersgruppe bzw. Sonderwettbewerb, Symbol = Leistungsklasse. ",
           "Linien verbinden nur Starts derselben Altersgruppe. Gestrichelte Senkrechte = mehrere Starts am selben Tag.")
    ),
    shiny::uiOutput(ns("profile")),
    shiny::uiOutput(ns("kpis")),
    bslib::card(full_screen = TRUE,
      bslib::card_header(shiny::textOutput(ns("plot_title"), inline = TRUE)),
      plotlyOutput(ns("timeline"), height = "520px"),
      shiny::uiOutput(ns("legend"))
    ),
    bslib::layout_columns(col_widths = c(7, 5),
      bslib::card(full_screen = TRUE, bslib::card_header("Elo-Rating im Zeitverlauf"),
                  plotlyOutput(ns("elo"), height = "300px"),
                  shiny::uiOutput(ns("elo_info"))),
      bslib::card(bslib::card_header("Häufigste Gegner (gleicher Wettbewerb)"), DTOutput(ns("rivals")))
    ),
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header("Saisonbilanz"), DTOutput(ns("seasons"))),
      bslib::card(bslib::card_header("Laufbahn: Klassen & Vereine"), DTOutput(ns("career")))
    ),
    bslib::card(full_screen = TRUE,
      bslib::card_header(class = "d-flex justify-content-between align-items-center flex-wrap gap-2", "Reisewege: Vereinsort → Turnierort",
        shiny::checkboxInput(ns("travel_abroad"), "Auslandsturniere (Flug) einbeziehen", FALSE)),
      shiny::uiOutput(ns("travel_kpis")),
      bslib::layout_columns(col_widths = c(7, 5),
        plotlyOutput(ns("travel_years"), height = "260px"),
        shiny::div(class = "df-compact", DTOutput(ns("travel_far")))),
      note("Start = Ort des Vereins, für den das Paar beim jeweiligen Turnier gemeldet war (nicht der Wohnort). ",
           "Eine Fahrt je Turnierwochenende und Ort – Doppel- und Dreifachstarts zählen einmal. Fahrstrecke geschätzt: hin und zurück, Luftlinie × 1,3. ",
           "Auslandsturniere (meist Flug) nur mit Schalter, dann hell markiert. Karte aller Strecken: Reiter Karte → Reisewege.")),
    bslib::card(full_screen = TRUE, bslib::card_header("Alle Starts"), DTOutput(ns("table")))
  )
}

mod_pair_server <- function(id, db, default_pair) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::updateSelectizeInput(session, "pair", choices = db$pair_choices, selected = default_pair, server = TRUE)
    shiny::updateSelectizeInput(session, "compare", choices = db$pair_choices, server = TRUE)

    # Freitextsuche über Paarnamen, Personen und Vereine
    search_index <- db$starts |> dplyr::filter(grepl("^PAIR_", pair_id)) |>
      dplyr::group_by(pair_id) |>
      dplyr::summarise(txt = fold(paste(unique(c(pair_label, person_1, person_2, name_raw, club)), collapse = " ")),
                       .groups = "drop") |>
      dplyr::left_join(db$pairs |> dplyr::select(pair_id, pair_label, first_year, last_year, n_starts, active), by = "pair_id")
    output$hits <- shiny::renderUI({
      q <- trimws(fold(input$q %||% ""))
      if (nchar(q) < 2) return(NULL)
      terms <- strsplit(q, "\\s+")[[1]]
      h <- search_index[Reduce(`&`, lapply(terms, function(t) grepl(t, search_index$txt, fixed = TRUE))), ] |>
        dplyr::arrange(dplyr::desc(n_starts)) |> utils::head(12)
      if (!nrow(h)) return(shiny::div(class = "df-kpi-sub", "Keine Treffer."))
      shiny::div(class = "df-hits",
        lapply(seq_len(nrow(h)), function(i) shiny::actionLink(session$ns(paste0("hit_", i)),
          shiny::HTML(paste0("<b>", h$pair_label[i], "</b> <span>", h$first_year[i], "–", h$last_year[i], " · ", h$n_starts[i], " Starts",
                             ifelse(isTRUE(h$active[i]), " · <span class='df-active'>aktiv</span>", ""), "</span>")),
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", session$ns("hit_pick"), h$pair_id[i]))))
    })
    shiny::observeEvent(input$hit_pick, {
      shiny::updateSelectizeInput(session, "pair", choices = db$pair_choices, selected = input$hit_pick, server = TRUE)
    })

    output$elo_info <- shiny::renderUI({
      shiny::req(input$pair)
      p <- db$pairs |> dplyr::filter(grepl("^PAIR_", pair_id), !is.na(elo_peak))
      me <- p |> dplyr::filter(pair_id == input$pair)
      if (!nrow(me)) return(note("Noch kein Elo-Wert."))
      rk_now <- sum(p$elo_current > me$elo_current) + 1
      rk_peak <- sum(p$elo_peak > me$elo_peak) + 1
      win100 <- round(100 / (1 + 10^(-100 / 400)))
      shiny::tagList(
        shiny::div(class = "df-elo-row",
          kpi("Elo aktuell", round(me$elo_current), paste0("Rang ", rk_now, " von ", nrow(p))),
          kpi("Elo-Spitze", round(me$elo_peak), paste0("Rang ", rk_peak, " · Top ", max(1, round(100 * rk_peak / nrow(p))), " %"))),
        elo_explainer())
    })

    ids <- shiny::reactive({ shiny::req(input$pair); unique(c(input$pair, input$compare)) })
    dat <- shiny::reactive({
      pair_data(db$starts, ids(), input$years, input$feds, input$types)
    })
    main <- shiny::reactive(dat() |> dplyr::filter(pair_id == input$pair))

    output$profile <- shiny::renderUI({
      shiny::req(input$pair)
      p <- db$pairs |> dplyr::filter(pair_id == input$pair)
      x <- db$starts |> dplyr::filter(pair_id == input$pair)
      clubs <- club_runs(x)
      shiny::div(class = "df-profile",
        shiny::div(class = "df-profile-name", p$pair_label),
        shiny::div(class = "df-profile-meta",
          status_badge(p$active),
          shiny::span(shiny::icon("calendar"), paste0(" Turniere ", p$first_year, "–", p$last_year)),
          shiny::span(shiny::icon("flag"), paste0(" ", p$nation %||% "–")),
          shiny::span(shiny::icon("ranking-star"), paste0(" höchste Klasse: ", p$best_class %||% "–")),
          shiny::span(shiny::icon("chart-line"), paste0(" Elo aktuell ", round(p$elo_current %||% NA), " · Spitze ", round(p$elo_peak %||% NA)))),
        if (nrow(clubs)) shiny::div(class = "df-profile-clubs", shiny::icon("house"), " ",
          paste0(clubs$club, " (", clubs$von, ifelse(clubs$bis > clubs$von, paste0("–", clubs$bis), ""), ")", collapse = " → ")),
        { tt <- title_text(x, 6); if (!is.na(tt)) shiny::div(class = "df-profile-titles", shiny::icon("trophy"), " ", tt) },
        { rt <- region_text(x, 4); if (!is.na(rt)) shiny::div(class = "df-profile-clubs", shiny::icon("map"), " Gebietsmeister: ", rt) },
        dat_line(db, pair_id = input$pair))
    })

    output$kpis <- shiny::renderUI({
      x <- main()
      xp <- x |> dplyr::filter(start_type == "Paar")
      titles <- x |> dplyr::filter(win, is_title_event)
      team <- x[grepl("team_membership", x$record_origin), ]
      eigen <- x[!grepl("team_membership", x$record_origin), ]
      bslib::layout_columns(fill = FALSE, col_widths = c(2, 2, 2, 2, 2, 2),
        # eigene Starts des Paares; Formationsstarts (Paar tanzt in einer Formation mit) getrennt – wie in der Paar-Auswahl
        kpi("Starts", nrow(eigen), paste0(dplyr::n_distinct(eigen$event_id), " Turniere",
                                          if (nrow(team)) paste0(" · dazu ", nrow(team), "× Formation"))),
        kpi("Siege", sum(eigen$win, na.rm = TRUE), paste0(sum(eigen$podium, na.rm = TRUE), " Podien",
                                                          if (sum(team$win, na.rm = TRUE)) paste0(" · + ", sum(team$win, na.rm = TRUE), " mit Formation"))),
        kpi("Meistertitel", n_titles(x), paste0(n_region_titles(x), " Gebietsmeister · ", class_wins(x), " Klassensiege")),
        kpi("Ø Leistungsindex", ifelse(nrow(xp), paste0(round(100 * mean(xp$rel_place, na.rm = TRUE)), " %"), "–"),
            "geschlagene Paare"),
        kpi("IDO-Starts", sum(x$federation == "IDO"),
            ifelse(any(x$federation == "IDO"), paste0("bestes: ", min(x$place_num[x$federation == "IDO"], na.rm = TRUE), "."), "")),
        kpi("Mehrfachstart-Tage", dplyr::n_distinct(x$event_date[x$same_day_starts > 1]),
            paste0("Doppelstart Altersgruppen: ", dplyr::n_distinct(x$event_date[x$double_start])))
      )
    })

    output$plot_title <- shiny::renderText({
      if (input$metric == "place") "Turnierplatzierungen" else "Leistungsindex: Anteil geschlagener Paare je Start"
    })

    output$timeline <- renderPlotly({
      x <- dat() |> dplyr::filter(!is.na(event_date), !is.na(place_num))
      shiny::validate(shiny::need(nrow(x) > 0, "Keine Platzierungen für diese Auswahl."))
      x <- x |> dplyr::mutate(
        y = if (input$metric == "place") place_num else round(100 * rel_place),
        hover = paste0("<b>", pair_label, "</b><br>", fmt_date(event_date), " · ", event_label,
                       "<br>", event_title, "<br>", dplyr::coalesce(city, ""),
                       "<br>", start_type, " · ", age_group, " · Klasse ", dplyr::coalesce(perf_class, "–"),
                       "<br><b>Platz ", fmt_place(place_num, field_size), "</b>",
                       ifelse(is.na(rel_place), "", paste0(" · ", round(100 * rel_place), " % geschlagen")),
                       ifelse(is.na(round_reached), "", paste0("<br>Runde: ", round_reached)),
                       "<br><span style='color:#898781'>Quelle: ", source_system, "</span>"))
      multi <- length(ids()) > 1
      p <- plot_ly()
      if (!multi) {
        # vertikale Verbindung bei Mehrfachstarts am selben Tag
        md <- x |> dplyr::filter(!is.na(y)) |> dplyr::group_by(event_date) |> dplyr::filter(dplyr::n() > 1) |>
          dplyr::summarise(y0 = min(y), y1 = max(y), n = dplyr::n(), .groups = "drop")
        for (i in seq_len(nrow(md))) {
          p <- p |> add_segments(x = md$event_date[i], xend = md$event_date[i], y = md$y0[i], yend = md$y1[i],
                                         line = list(color = INK$axis, dash = "dot", width = 1.5),
                                         hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
        }
        for (s in series_sorted(unique(x$series))) {
          xs <- x |> dplyr::filter(series == s) |> dplyr::arrange(event_date)
          col <- series_col(s)
          is_line <- !startsWith(s, "Sonder") && s != "IDO international"
          args <- list(p, data = xs, x = ~event_date, y = ~y, type = "scatter",
            mode = if (is_line) "lines+markers" else "markers", name = s,
            marker = list(color = col, size = if (is_line) 10 else 12, symbol = class_symbol(xs$perf_class),
                          line = list(color = "white", width = 1.5)),
            text = ~hover, hoverinfo = "text")
          if (is_line) args$line <- list(color = col, width = 2)
          p <- do.call(add_trace, args)
          if (isTRUE(input$labels)) {
            p <- p |> add_text(data = xs, x = ~event_date, y = ~y, text = ~event_code,
                                       textposition = "top center", textfont = list(size = 10, color = INK$secondary),
                                       hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
          }
        }
        if (nrow(md)) {
          # nahe beieinander liegende Mehrfachstart-Tage abwechselnd höher setzen (keine Überlappung)
          md <- md |> dplyr::arrange(event_date) |>
            dplyr::mutate(gap = c(Inf, diff(as.numeric(event_date))), lvl = cumsum(gap > 45),
                          shift = ifelse(stats::ave(seq_along(lvl), lvl, FUN = seq_along) %% 2 == 0, 26, 13))
          p <- p |> add_annotations(x = md$event_date, y = md$y0, text = paste0(md$n, "×"),
                                            showarrow = FALSE, yshift = md$shift, font = list(size = 10, color = INK$secondary))
        }
      } else {
        lab <- db$pairs$pair_label[match(ids(), db$pairs$pair_id)]
        dashes <- c("Adult 1" = "solid", "Adult 2" = "dash", "Adult 3" = "dot")
        for (k in seq_along(ids())) {
          xk <- x |> dplyr::filter(pair_id == ids()[k])
          for (s in unique(xk$series)) {
            xs <- xk |> dplyr::filter(series == s) |> dplyr::arrange(event_date)
              ln <- !startsWith(s, "Sonder") && s != "IDO international"
            args <- list(p, data = xs, x = ~event_date, y = ~y, type = "scatter",
              mode = if (ln) "lines+markers" else "markers",
              name = paste0(lab[k], " · ", s), legendgroup = lab[k],
              marker = list(color = PAIR_COL[k], size = 9, symbol = class_symbol(xs$perf_class),
                            line = list(color = "white", width = 1.2)),
              text = ~hover, hoverinfo = "text")
            if (ln) args$line <- list(color = PAIR_COL[k], width = 2, dash = unname(dashes[s]) %||% "solid")
            p <- do.call(add_trace, args)
          }
        }
      }
      yax <- if (input$metric == "place") {
        mx <- max(x$y, na.rm = TRUE)
        list(title = "Platz", autorange = "reversed", tickmode = "linear", tick0 = 1,
             dtick = if (mx <= 15) 1 else if (mx <= 40) 2 else 5, rangemode = "tozero",
             gridcolor = INK$grid, zeroline = FALSE)
      } else list(title = "% geschlagene Paare", range = c(-5, 105), ticksuffix = " %", gridcolor = INK$grid, zeroline = FALSE)
      plotly_base(p,
        xaxis = list(title = "", gridcolor = INK$grid, type = "date"),
        yaxis = yax, hovermode = "closest",
        legend = list(orientation = "h", x = 0, y = -0.12, yanchor = "top", font = list(size = 11)),
        margin = list(l = 50, r = 20, t = 10, b = 10))
    })

    output$legend <- shiny::renderUI({
      x <- dat()
      cls <- intersect(names(CLASS_SYMBOL), unique(x$perf_class))
      glyph <- c(D = "▼", C = "◆", B = "▲", A = "■", S = "●", IDO = "★", "Kür" = "✶", Formation = "✕",
                 "Rising Star" = "⬟", "New Star" = "⬟")
      shiny::div(class = "df-legend",
        shiny::span(class = "df-legend-title", "Symbol = Leistungsklasse:"),
        lapply(cls, function(c) shiny::span(class = "df-chip", shiny::span(class = "df-glyph", glyph[[c]]),
                                            if (c %in% c("A","B","C","D","S")) paste0(c, "-Klasse") else c)))
    })

    output$elo <- renderPlotly({
      e <- db$elo |> dplyr::filter(pair_id %in% ids())
      shiny::validate(shiny::need(nrow(e) > 0, "Noch kein Elo-Verlauf (mind. ein Wettbewerb mit ≥ 2 Paaren nötig)."))
      lab <- db$pairs$pair_label[match(ids(), db$pairs$pair_id)]
      p <- plot_ly()
      for (k in seq_along(ids())) {
        ek <- e |> dplyr::filter(pair_id == ids()[k]) |> dplyr::arrange(event_date)
        if (!nrow(ek)) next
        p <- p |> add_trace(data = ek, x = ~event_date, y = ~elo_after, type = "scatter", mode = "lines",
                                    line = list(color = PAIR_COL[k], width = 2, shape = "hv"), name = lab[k],
                                    text = ~paste0(lab[k], "<br>", fmt_date(event_date), "<br>Elo ", round(elo_after)),
                                    hoverinfo = "text")
      }
      plotly_base(p, xaxis = list(title = "", gridcolor = INK$grid), yaxis = list(title = "Elo", gridcolor = INK$grid),
                  showlegend = length(ids()) > 1, legend = list(orientation = "h", y = -0.2),
                  shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 1500, y1 = 1500,
                                     line = list(color = INK$axis, dash = "dot", width = 1))),
                  margin = list(l = 50, r = 10, t = 10, b = 10))
    })

    output$rivals <- renderDT({
      x <- db$starts |> dplyr::filter(pair_id == input$pair, start_type == "Paar", !is.na(place_num))
      o <- db$starts |> dplyr::filter(competition_id %in% x$competition_id, pair_id != input$pair,
                                      start_type == "Paar", !is.na(place_num)) |>
        dplyr::select(competition_id, rival = pair_label, rival_id = pair_id, rival_place = place_num)
      r <- x |> dplyr::select(competition_id, place_num) |> dplyr::inner_join(o, by = "competition_id") |>
        dplyr::group_by(Gegner = rival) |>
        dplyr::summarise(Duelle = dplyr::n(), `vorn` = sum(place_num < rival_place),
                         `hinten` = sum(place_num > rival_place), .groups = "drop") |>
        dplyr::mutate(Bilanz = paste0(round(100 * vorn / Duelle), " %")) |>
        dplyr::arrange(dplyr::desc(Duelle)) |> utils::head(50)
      datatable(r, rownames = FALSE, options = list(pageLength = 8, dom = "tip", scrollX = TRUE))
    })

    output$seasons <- renderDT({
      main() |> dplyr::filter(start_type == "Paar") |>
        dplyr::group_by(Jahr = year, Altersgruppe = age_group) |>
        dplyr::summarise(Klasse = paste(setdiff(unique(stats::na.omit(perf_class)), "IDO"), collapse = "→"),
                         Starts = dplyr::n(), Siege = sum(win, na.rm = TRUE), Podien = sum(podium, na.rm = TRUE),
                         `Bester Platz` = suppressWarnings(min(place_num, na.rm = TRUE)),
                         `Ø Index` = paste0(round(100 * mean(rel_place, na.rm = TRUE)), " %"), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Jahr)) |>
        datatable(rownames = FALSE, options = list(pageLength = 10, dom = "tip", scrollX = TRUE))
    })

    # ---- Reisewege ----
    travel <- shiny::reactive({
      shiny::req(input$pair)
      if (is.null(db$reisen)) return(NULL)
      x <- db$reisen |> dplyr::filter(pair_id == input$pair, year >= input$years[1], year <= input$years[2], !is.na(km_luftlinie))
      if (!isTRUE(input$travel_abroad)) x <- x |> dplyr::filter(!ausland)
      x
    })
    travel_aus <- shiny::reactive({ shiny::req(input$pair); if (is.null(db$reisen)) return(NULL)
      db$reisen |> dplyr::filter(pair_id == input$pair, year >= input$years[1], year <= input$years[2], !is.na(km_luftlinie), ausland) })
    output$travel_kpis <- shiny::renderUI({
      r <- travel()
      if (is.null(r) || !nrow(r)) return(note("Für dieses Paar ist kein Vereinsort bekannt."))
      fmt <- function(x) format(round(x), big.mark = ".", decimal.mark = ",")
      orte <- r |> dplyr::arrange(event_date) |> dplyr::pull(heimat); orte <- orte[c(TRUE, orte[-1] != orte[-length(orte)])]
      bslib::layout_columns(fill = FALSE, col_widths = c(2, 3, 2, 2, 3),
        kpi(if (isTRUE(input$travel_abroad)) "Fahrten" else "Fahrten Inland", nrow(r),
            { a <- travel_aus(); if (!is.null(a) && nrow(a)) paste0(nrow(a), " Auslandsturniere (≈ ", fmt(sum(a$km_fahrt)), " km Flug)", if (!isTRUE(input$travel_abroad)) " – nicht mitgezählt" else "") else "kein Auslandsturnier" }),
        kpi("Fahrstrecke ≈", paste(fmt(sum(r$km_fahrt)), "km"), paste0("≈ ", fmt(sum(r$km_fahrt) / dplyr::n_distinct(r$year)), " km je Saison")),
        kpi("Ø Entfernung", paste(fmt(mean(r$km_luftlinie)), "km"), "Luftlinie, einfach"),
        kpi("Heimturniere", sum(r$km_luftlinie <= 50), "bis 50 km"),
        kpi("Vereinsort", orte[length(orte)], if (length(orte) > 1) paste("vorher", paste(rev(utils::head(orte, -1)), collapse = " · ")) else NULL))
    })
    output$travel_years <- renderPlotly({
      r <- travel(); shiny::req(!is.null(r), nrow(r) > 0)
      y <- r |> dplyr::mutate(art = ifelse(ausland, "Ausland", "Inland")) |> dplyr::count(year, art, wt = km_fahrt, name = "km")
      p <- plot_ly()
      for (a in c("Inland", "Ausland")) { d <- y[y$art == a, ]
        if (nrow(d)) p <- p |> add_bars(data = d, x = ~year, y = ~km, name = a,
          marker = list(color = if (a == "Inland") PAL[["blue"]] else "#a6c9f1"),
          hovertemplate = paste0("%{x}: %{y:,.0f} km (", a, ")<extra></extra>")) }
      plotly_base(p, barmode = "stack", xaxis = list(title = "", dtick = 2), yaxis = list(title = "km (hin + zurück, geschätzt)"),
                  legend = list(orientation = "h", y = -0.2))
    })
    output$travel_far <- renderDT({
      r <- travel(); shiny::req(!is.null(r), nrow(r) > 0)
      r |> dplyr::arrange(dplyr::desc(km_luftlinie)) |> utils::head(10) |>
        dplyr::transmute(Datum = as.Date(event_date), Turnier = event_title, Ort = city, ab = heimat, km = km_luftlinie) |>
        datatable(rownames = FALSE, colnames = c("Datum", "Weiteste Turniere", "Ort", "ab", "km (Luftlinie)"),
                      options = list(pageLength = 10, dom = "t", scrollX = TRUE, order = list(list(4, "desc")))) |>
        dt_datum()
    })

    output$career <- renderDT({
      x <- main() |> dplyr::filter(start_type == "Paar", federation == "TAF", !is.na(perf_class))
      x |> dplyr::group_by(Altersgruppe = age_group, Klasse = perf_class) |>
        dplyr::summarise(d0 = min(event_date), d1 = max(event_date),
                         Starts = dplyr::n(), Verein = names(sort(table(club), decreasing = TRUE))[1] %||% "–",
                         .groups = "drop") |>
        dplyr::arrange(d0) |> dplyr::mutate(`erster Start` = as.Date(d0), `letzter Start` = as.Date(d1)) |>
        dplyr::select(Altersgruppe, Klasse, `erster Start`, `letzter Start`, Starts, Verein) |>
        datatable(rownames = FALSE, options = list(pageLength = 10, dom = "tip", scrollX = TRUE)) |>
        dt_datum()
    })

    output$table <- renderDT({
      dat() |> dplyr::arrange(dplyr::desc(event_date)) |>
        dplyr::transmute(Datum = event_date, Paar = pair_label, Verband = federation, Turnier = event_label,
                         Veranstaltung = event_title, Ort = city, Wettbewerb = start_type, Altersgruppe = age_group,
                         Klasse = perf_class, Platz = place_num, Feld = field_size,
                         `Index %` = round(100 * rel_place), Runde = round_reached, Verein = club,
                         Quelle = sprintf('<a href="%s" target="_blank">%s</a>', source_url, source_system)) |>
        dt_de(escape = FALSE)
    })
  })
}
