# =============================================================================
# mod_person.R – Personenanalyse: eigene Tanzkarriere über alle Partner hinweg
# =============================================================================

PARTNER_COL <- c("#2a78d6", "#eb6834", "#1baf7a", "#4a3aa7", "#e8a317", "#d6336c", "#0f9bb5", "#7a5c3e")

person_starts <- function(starts, pid) {
  starts |>
    dplyr::filter(person_1_id == pid | person_2_id == pid, start_type %in% c("Paar", "Kür", "Jack & Jill")) |>
    dplyr::mutate(partner_id = ifelse(person_1_id == pid, person_2_id, person_1_id),
                  partner = ifelse(person_1_id == pid, person_2, person_1),
                  partner = dplyr::case_when(start_type == "Jack & Jill" ~ "Jack & Jill (zugelost)",
                                             is.na(partner) | partner == "" ~ "(Partner unbekannt)", TRUE ~ partner))
}

mod_person_ui <- function(id, years) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(fillable = FALSE,
    sidebar = bslib::sidebar(width = 320, title = "Person",
      shiny::textInput(ns("q"), "Suche", placeholder = "Vor- oder Nachname, Verein …"),
      shiny::uiOutput(ns("hits")),
      shiny::selectizeInput(ns("person"), "Tänzer/in", choices = NULL, options = list(placeholder = "oder hier tippen …", maxOptions = 50)),
      shiny::sliderInput(ns("years"), "Zeitraum", min = years[1], max = years[2], value = years, sep = "", step = 1),
      shiny::radioButtons(ns("metric"), "Y-Achse", c("Platzierung" = "place", "Leistungsindex (% geschlagene Paare)" = "rel"), selected = "place"),
      shiny::checkboxInput(ns("jj"), "Jack & Jill einbeziehen", TRUE),
      note("Eine Person = alle Starts unter allen Namen (z. B. vor und nach einer Heirat). Farbe = Tanzpartner/in, Symbol = Leistungsklasse.")),
    shiny::uiOutput(ns("profile")),
    shiny::uiOutput(ns("kpis")),
    bslib::card(full_screen = TRUE, bslib::card_header("Tanzkarriere nach Partner/in"),
                plotly::plotlyOutput(ns("timeline"), height = "500px")),
    bslib::layout_columns(col_widths = c(7, 5),
      bslib::card(bslib::card_header("Partnerschaften"), DT::DTOutput(ns("partners")),
                  shiny::uiOutput(ns("open_pair"))),
      bslib::card(bslib::card_header("Starts je Saison und Partner"), plotly::plotlyOutput(ns("seasons"), height = "320px"))),
    bslib::card(full_screen = TRUE, bslib::card_header("Alle Starts"), DT::DTOutput(ns("table")))
  )
}

mod_person_server <- function(id, db, parent_session = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    pers <- db$persons |> dplyr::filter(n_starts > 0) |> dplyr::arrange(dplyr::desc(n_starts))
    choices <- db$person_choices
    default <- pers$person_id[match(person_key_app("Marco Kühne"), person_key_app(pers$name))]
    if (is.na(default)) default <- pers$person_id[1]
    shiny::updateSelectizeInput(session, "person", choices = choices, selected = default, server = TRUE)

    index <- db$persons |> dplyr::mutate(txt = fold(paste(name, clubs)))
    output$hits <- shiny::renderUI({
      q <- trimws(fold(input$q %||% ""))
      if (nchar(q) < 2) return(NULL)
      terms <- strsplit(q, "\\s+")[[1]]
      h <- index[Reduce(`&`, lapply(terms, function(t) grepl(t, index$txt, fixed = TRUE))), ] |>
        dplyr::arrange(dplyr::desc(n_starts)) |> utils::head(12)
      if (!nrow(h)) return(shiny::div(class = "df-kpi-sub", "Keine Treffer."))
      shiny::div(class = "df-hits", lapply(seq_len(nrow(h)), function(i) shiny::actionLink(session$ns(paste0("hit_", i)),
        shiny::HTML(paste0("<b>", h$name[i], "</b> <span>", h$first_year[i], "–", h$last_year[i], " · ", h$n_starts[i], " Starts · ",
                           h$n_partners[i], " Partner", ifelse(isTRUE(h$active[i]), " · <span class='df-active'>aktiv</span>", ""), "</span>")),
        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", session$ns("hit_pick"), h$person_id[i]))))
    })
    shiny::observeEvent(input$hit_pick, shiny::updateSelectizeInput(session, "person", choices = choices, selected = input$hit_pick, server = TRUE))

    allx <- shiny::reactive({ shiny::req(input$person); person_starts(db$starts, input$person) })
    x <- shiny::reactive({
      d <- allx() |> dplyr::filter(year >= input$years[1], year <= input$years[2])
      if (!isTRUE(input$jj)) d <- d |> dplyr::filter(start_type != "Jack & Jill")
      d
    })
    partner_order <- shiny::reactive({
      allx() |> dplyr::group_by(partner) |> dplyr::summarise(d0 = min(event_date, na.rm = TRUE), .groups = "drop") |>
        dplyr::arrange(d0) |> dplyr::pull(partner)
    })
    pcol <- function(p) { o <- partner_order(); stats::setNames(PARTNER_COL[(match(p, o) - 1) %% length(PARTNER_COL) + 1], p) }

    output$profile <- shiny::renderUI({
      p <- db$persons |> dplyr::filter(person_id == input$person)
      shiny::req(nrow(p) == 1)
      d <- allx()
      clubs <- club_runs(d)
      j <- if (is.null(db$judges)) data.frame() else db$judges |> dplyr::filter(person_id == input$person)
      names_used <- unique(c(d$person_1[d$person_1_id == input$person], d$person_2[d$person_2_id == input$person]))
      shiny::div(class = "df-profile",
        shiny::div(class = "df-profile-name", p$name),
        shiny::div(class = "df-profile-meta",
          status_badge(p$active),
          shiny::span(shiny::icon("calendar"), paste0(" Turniere ", p$first_year, "–", p$last_year)),
          shiny::span(shiny::icon("user-group"), paste0(" ", dplyr::n_distinct(d$partner[d$start_type != "Jack & Jill"]), " Tanzpartner/innen")),
          if (nrow(j)) shiny::span(shiny::icon("gavel"), paste0(" TAF-Wertungsrichter/in (", j$kurzname[1], ")"))),
        if (length(names_used) > 1) shiny::div(class = "df-profile-clubs", shiny::icon("signature"), " auch geführt als: ",
                                               paste(setdiff(names_used, p$name), collapse = ", ")),
        if (nrow(clubs)) shiny::div(class = "df-profile-clubs", shiny::icon("house"), " ",
          paste0(clubs$club, " (", clubs$von, ifelse(clubs$bis > clubs$von, paste0("–", clubs$bis), ""), ")", collapse = " → ")),
        { tt <- title_text(d, 6); if (!is.na(tt)) shiny::div(class = "df-profile-titles", shiny::icon("trophy"), " ", tt) },
        { rt <- region_text(d, 4); if (!is.na(rt)) shiny::div(class = "df-profile-clubs", shiny::icon("map"), " Gebietsmeister: ", rt) },
        dat_line(db, person_id = input$person))
    })

    output$kpis <- shiny::renderUI({
      d <- x(); dp <- d |> dplyr::filter(start_type == "Paar")
      titles <- d |> dplyr::filter(win, is_title_event)
      best <- c("D","C","B","A","S")[suppressWarnings(max(dp$class_order, na.rm = TRUE)) + 1]
      bslib::layout_columns(fill = FALSE, col_widths = c(2, 2, 2, 2, 2, 2),
        kpi("Starts", nrow(d), paste0(dplyr::n_distinct(d$event_id), " Turniere")),
        kpi("Partner/innen", dplyr::n_distinct(d$partner[d$start_type != "Jack & Jill"]), ""),
        kpi("Siege", sum(d$win, na.rm = TRUE), paste0(sum(d$podium, na.rm = TRUE), " Podien")),
        kpi("Meistertitel", n_titles(d), paste0(n_region_titles(d), " Gebietsmeister · ", class_wins(d), " Klassensiege")),
        kpi("Höchste Klasse", if (length(best) && !is.na(best)) best else "–", ""),
        kpi("Ø Leistungsindex", if (nrow(dp)) paste0(round(100 * mean(dp$rel_place, na.rm = TRUE)), " %") else "–", "geschlagene Paare"))
    })

    output$timeline <- plotly::renderPlotly({
      d <- x() |> dplyr::filter(!is.na(place_num), !is.na(event_date))
      shiny::validate(shiny::need(nrow(d) > 0, "Keine Platzierungen im gewählten Zeitraum."))
      d <- d |> dplyr::mutate(y = if (input$metric == "place") place_num else round(100 * rel_place),
        hover = paste0("<b>mit ", partner, "</b><br>", fmt_date(event_date), " · ", event_label, "<br>", event_title,
                       "<br>", age_group, " · Klasse ", dplyr::coalesce(perf_class, "–"), "<br><b>Platz ", fmt_place(place_num, field_size), "</b>"))
      cols <- pcol(unique(d$partner))
      p <- plotly::plot_ly()
      # Hintergrundbänder je Partnerschaft
      bands <- d |> dplyr::group_by(partner) |> dplyr::summarise(x0 = min(event_date), x1 = max(event_date), .groups = "drop")
      shapes <- lapply(seq_len(nrow(bands)), function(i) list(type = "rect", xref = "x", yref = "paper", x0 = bands$x0[i], x1 = bands$x1[i],
                                                               y0 = 0, y1 = 1, fillcolor = cols[[bands$partner[i]]], opacity = 0.06, line = list(width = 0), layer = "below"))
      for (pt in intersect(partner_order(), unique(d$partner))) {
        dd <- d |> dplyr::filter(partner == pt) |> dplyr::arrange(event_date)
        p <- p |> plotly::add_trace(data = dd, x = ~event_date, y = ~y, type = "scatter", mode = if (pt == "Jack & Jill (zugelost)") "markers" else "lines+markers",
                                    name = pt, line = list(color = cols[[pt]], width = 1.5),
                                    marker = list(color = cols[[pt]], size = 9, symbol = class_symbol(dd$perf_class), line = list(color = "white", width = 1.2)),
                                    text = ~hover, hoverinfo = "text")
      }
      yax <- if (input$metric == "place") list(title = "Platz", autorange = "reversed", gridcolor = INK$grid, zeroline = FALSE)
             else list(title = "% geschlagene Paare", range = c(-5, 105), ticksuffix = " %", gridcolor = INK$grid, zeroline = FALSE)
      plotly_base(p, xaxis = list(title = "", type = "date", gridcolor = INK$grid), yaxis = yax, shapes = shapes, hovermode = "closest",
                  legend = list(orientation = "h", x = 0, y = -0.12, yanchor = "top"), margin = list(l = 50, r = 20, t = 10, b = 10))
    })

    part <- shiny::reactive({
      d <- x() |> dplyr::filter(start_type != "Jack & Jill")
      d |> dplyr::group_by(partner, pair_id) |>
        dplyr::summarise(von = min(year), bis = max(year), Starts = dplyr::n(), Siege = sum(win, na.rm = TRUE), Podien = sum(podium, na.rm = TRUE),
                         Klasse = c("D","C","B","A","S")[suppressWarnings(max(class_order, na.rm = TRUE)) + 1],
                         Index = round(100 * mean(rel_place, na.rm = TRUE)), d0 = min(event_date), .groups = "drop") |>
        dplyr::left_join(db$pairs |> dplyr::select(pair_id, elo_peak, active), by = "pair_id") |>
        dplyr::arrange(d0)
    })
    output$partners <- DT::renderDT({
      pt <- part()
      tab <- pt |> dplyr::transmute(Partner = partner, Zeitraum = paste0(von, ifelse(bis > von, paste0("–", bis), "")), Starts, Siege, Podien,
                                    `höchste Klasse` = dplyr::coalesce(Klasse, "–"), `Ø Index` = paste0(Index, " %"),
                                    `Elo Spitze` = round(elo_peak), Status = ifelse(dplyr::coalesce(active, FALSE), "aktiv", "beendet"))
      DT::datatable(tab, rownames = FALSE, selection = "single",
                    options = list(dom = "t", pageLength = 50, scrollX = TRUE, language = DT_DE,
                                   rowCallback = DT::JS("function(r,d){ if(d[8]==='aktiv'){ $(r).addClass('df-row-active'); } }")))
    })
    output$open_pair <- shiny::renderUI({
      if (is.null(parent_session)) return(NULL)
      shiny::div(class = "df-kpi-sub mt-2", "Zeile anklicken → Paar im Reiter „Paare“ öffnen.")
    })
    shiny::observeEvent(input$partners_rows_selected, {
      pid <- part()$pair_id[input$partners_rows_selected]
      if (!is.null(parent_session) && length(pid) && !is.na(pid) && grepl("^PAIR_", pid)) {
        shiny::updateSelectizeInput(parent_session, "pair-pair", choices = db$pair_choices, selected = pid, server = TRUE)
        bslib::nav_select("nav", "Paare", session = parent_session)
      }
    })

    output$seasons <- plotly::renderPlotly({
      d <- x() |> dplyr::count(year, partner)
      shiny::validate(shiny::need(nrow(d) > 0, "Keine Starts."))
      cols <- pcol(unique(d$partner))
      p <- plotly::plot_ly()
      for (pt in intersect(partner_order(), unique(d$partner))) {
        dd <- d |> dplyr::filter(partner == pt)
        p <- p |> plotly::add_bars(data = dd, x = ~year, y = ~n, name = pt, marker = list(color = cols[[pt]]),
                                   hovertemplate = paste0("%{x} · mit ", pt, ": %{y} Starts<extra></extra>"))
      }
      plotly_base(p, barmode = "stack", bargap = 0.2, xaxis = list(title = "", dtick = 1), yaxis = list(title = "Starts", gridcolor = INK$grid),
                  legend = list(orientation = "h", y = -0.25))
    })

    output$table <- DT::renderDT({
      x() |> dplyr::arrange(dplyr::desc(event_date)) |>
        dplyr::transmute(Datum = event_date, Partner = partner, Turnier = event_label, Veranstaltung = event_title, Ort = city,
                         Altersgruppe = age_group, Klasse = perf_class, Platz = place_num, Feld = field_size, Verein = club,
                         Quelle = sprintf('<a href="%s" target="_blank">%s</a>', source_url, source_system)) |>
        dt_de(escape = FALSE)
    })
  })
}

person_key_app <- function(x) vapply(strsplit(fold(x), "[^a-z]+"), function(t) paste(sort(t[nchar(t) > 0]), collapse = " "), character(1))
