# =============================================================================
# mod_h2h.R – Paar vs. Paar: direkte Duelle, Tests, Elo-Prognose, Kontexteffekt
# =============================================================================

h2h_duels <- function(starts, a, b) {
  cols <- c("competition_id", "event_date", "event_label", "event_title", "federation", "age_group",
            "perf_class", "place_num", "field_size", "rel_place")
  sa <- starts |> dplyr::filter(pair_id == a, start_type == "Paar", !is.na(place_num)) |> dplyr::select(dplyr::all_of(cols))
  sb <- starts |> dplyr::filter(pair_id == b, start_type == "Paar", !is.na(place_num)) |>
    dplyr::select(competition_id, place_b = place_num, rel_b = rel_place)
  sa |> dplyr::inner_join(sb, by = "competition_id") |>
    dplyr::rename(place_a = place_num, rel_a = rel_place) |>
    dplyr::mutate(result = dplyr::case_when(place_a < place_b ~ "A vorn", place_a > place_b ~ "B vorn", TRUE ~ "gleich")) |>
    dplyr::arrange(event_date)
}

mod_h2h_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(fillable = FALSE, 
    sidebar = bslib::sidebar(width = 320, title = "Paare wählen",
      shiny::textInput(ns("qa"), "Paar A suchen", placeholder = "Name oder Verein …"),
      shiny::uiOutput(ns("hits_a")),
      shiny::selectizeInput(ns("a"), "Paar A", choices = NULL),
      shiny::textInput(ns("qb"), "Paar B suchen", placeholder = "Name oder Verein …"),
      shiny::uiOutput(ns("hits_b")),
      shiny::selectizeInput(ns("b"), "Paar B", choices = NULL),
      shiny::actionButton(ns("suggest"), "Häufigsten Gegner von A wählen", icon = shiny::icon("wand-magic-sparkles"),
                          class = "btn-outline-primary btn-sm w-100"),
      shiny::checkboxGroupInput(ns("feds"), "Wettbewerbe einbeziehen",
        c("TAF (national)" = "TAF", "Archiv vor 2008 (TAF/offen)" = "offen/andere", "IDO international (WM/EM/WC)" = "IDO"),
        selected = c("TAF", "offen/andere")),
      note("Standard ohne IDO: Bei WM/EM mit internationalem Wertungsgericht und großen Feldern entstehen oft Ausreißer, die den nationalen Vergleich verzerren. ",
           "IDO-Duelle erscheinen eingeschaltet als ◆ Raute."),
      shiny::hr(),
      note(shiny::tags$b("Direkte Duelle"), " = beide Paare im selben Wettbewerb (gleiches Turnier, gleiche Alters- und Leistungsklasse) mit Platzierung."),
      note(shiny::tags$b("Vorzeichentest"), ": Ist die Siegquote von A signifikant ≠ 50 %? (exakter Binomialtest)"),
      note(shiny::tags$b("Wilcoxon"), ": Unterscheiden sich die Leistungsindizes in denselben Wettbewerben systematisch?"),
      note(shiny::tags$b("Elo-Prognose"), ": Siegwahrscheinlichkeit aus aktuellen Ratings.")
    ),
    shiny::uiOutput(ns("kpis")),
    bslib::layout_columns(col_widths = c(7, 5),
      bslib::card(full_screen = TRUE, bslib::card_header("Direkte Duelle: Platz A vs. Platz B"),
                  plotly::plotlyOutput(ns("duel_plot"), height = "380px")),
      bslib::card(bslib::card_header("Statistische Auswertung"), shiny::uiOutput(ns("tests")))
    ),
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(full_screen = TRUE, bslib::card_header("Elo-Verlauf beider Paare"),
                  plotly::plotlyOutput(ns("elo_plot"), height = "320px")),
      bslib::card(full_screen = TRUE, bslib::card_header("Kontext: Leistungsindex von A mit/ohne B im Turnier"),
                  plotly::plotlyOutput(ns("context_plot"), height = "320px"))
    ),
    bslib::card(bslib::card_header("Alle direkten Duelle"), DT::DTOutput(ns("table")))
  )
}

mod_h2h_server <- function(id, db, default_pair) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::updateSelectizeInput(session, "a", choices = db$pair_choices, selected = default_pair, server = TRUE)
    shiny::updateSelectizeInput(session, "b", choices = db$pair_choices, server = TRUE)

    top_rival <- function(a) {
      s <- st()
      x <- s |> dplyr::filter(pair_id == a, start_type == "Paar", !is.na(place_num))
      s |> dplyr::filter(competition_id %in% x$competition_id, pair_id != a, start_type == "Paar",
                                 grepl("^PAIR_", pair_id)) |>
        dplyr::count(pair_id, sort = TRUE) |> dplyr::slice_head(n = 1) |> dplyr::pull(pair_id)
    }
    shiny::observeEvent(input$a, {
      if (!nzchar(input$b %||% "")) {
        r <- top_rival(input$a)
        if (length(r)) shiny::updateSelectizeInput(session, "b", choices = db$pair_choices, selected = r, server = TRUE)
      }
    })
    shiny::observeEvent(input$suggest, {
      r <- top_rival(input$a)
      if (length(r)) shiny::updateSelectizeInput(session, "b", choices = db$pair_choices, selected = r, server = TRUE)
    })

    # Freitextsuche für Paar A und B
    idx <- pair_search_index(db)
    hits_ui <- function(q, pick_id) {
      h <- pair_search(idx, q)
      if (is.null(h)) return(NULL)
      if (!nrow(h)) return(shiny::div(class = "df-kpi-sub", "Keine Treffer."))
      shiny::div(class = "df-hits", lapply(seq_len(nrow(h)), function(i) shiny::tags$a(href = "#",
        shiny::HTML(paste0("<b>", h$pair_label[i], "</b> <span>", h$first_year[i], "–", h$last_year[i], " · ", h$n_starts[i], " Starts",
                           ifelse(isTRUE(h$active[i]), " · <span class='df-active'>aktiv</span>", ""), "</span>")),
        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;", session$ns(pick_id), h$pair_id[i]))))
    }
    output$hits_a <- shiny::renderUI(hits_ui(input$qa, "pick_a"))
    output$hits_b <- shiny::renderUI(hits_ui(input$qb, "pick_b"))
    shiny::observeEvent(input$pick_a, { shiny::updateSelectizeInput(session, "a", choices = db$pair_choices, selected = input$pick_a, server = TRUE)
                                        shiny::updateTextInput(session, "qa", value = "") })
    shiny::observeEvent(input$pick_b, { shiny::updateSelectizeInput(session, "b", choices = db$pair_choices, selected = input$pick_b, server = TRUE)
                                        shiny::updateTextInput(session, "qb", value = "") })

    st <- shiny::reactive({ f <- input$feds; if (!length(f)) f <- "TAF"; db$starts |> dplyr::filter(federation %in% f) })
    lab <- function(id) db$pairs$pair_label[match(id, db$pairs$pair_id)]
    duels <- shiny::reactive({
      shiny::req(input$a, input$b)
      shiny::validate(shiny::need(input$a != input$b, "Bitte zwei unterschiedliche Paare wählen."))
      h2h_duels(st(), input$a, input$b)
    })
    elo_now <- function(id) { v <- db$pairs$elo_current[match(id, db$pairs$pair_id)]; ifelse(is.na(v), 1500, v) }

    output$kpis <- shiny::renderUI({
      d <- duels()
      ea <- elo_now(input$a); eb <- elo_now(input$b)
      pa <- 1 / (1 + 10^((eb - ea) / 400))
      bslib::layout_columns(fill = FALSE, col_widths = c(3, 3, 3, 3),
        kpi("Direkte Duelle", nrow(d), if (nrow(d)) paste0(format(min(d$event_date), "%Y"), "–", format(max(d$event_date), "%Y")) else ""),
        kpi(paste("vorn:", lab(input$a)), sum(d$result == "A vorn"), paste0(round(100 * mean(d$result == "A vorn")), " %")),
        kpi(paste("vorn:", lab(input$b)), sum(d$result == "B vorn"), paste0(round(100 * mean(d$result == "B vorn")), " %")),
        kpi("Elo-Prognose A schlägt B", paste0(round(100 * pa), " %"), paste0("Elo ", round(ea), " vs. ", round(eb), " (alle Turniere)")))
    })

    output$tests <- shiny::renderUI({
      d <- duels()
      if (nrow(d) == 0) return(note("Noch keine direkten Duelle – die Kontextanalyse unten funktioniert trotzdem."))
      wa <- sum(d$result == "A vorn"); wb <- sum(d$result == "B vorn"); n <- wa + wb
      bt <- if (n > 0) stats::binom.test(wa, n, 0.5) else NULL
      wt <- if (nrow(d) >= 5) suppressWarnings(stats::wilcox.test(d$rel_a, d$rel_b, paired = TRUE, exact = FALSE)) else NULL
      diff <- mean(d$rel_a - d$rel_b, na.rm = TRUE)
      sig <- function(p) if (is.null(p) || is.na(p)) "–" else if (p < 0.01) "hoch signifikant (p < 0,01)" else
        if (p < 0.05) "signifikant (p < 0,05)" else "nicht signifikant"
      shiny::tagList(
        shiny::tags$table(class = "table table-sm df-stat",
          shiny::tags$tr(shiny::tags$th("Siegquote A (ohne Gleichstände)"),
                         shiny::tags$td(if (n) paste0(round(100 * wa / n), " % (", wa, " von ", n, ")") else "–")),
          shiny::tags$tr(shiny::tags$th("95 %-Konfidenzintervall"),
                         shiny::tags$td(if (!is.null(bt)) paste0(round(100 * bt$conf.int[1]), "–", round(100 * bt$conf.int[2]), " %") else "–")),
          shiny::tags$tr(shiny::tags$th("Binomialtest H0: 50 %"),
                         shiny::tags$td(if (!is.null(bt)) paste0("p = ", format.pval(bt$p.value, digits = 2), " → ", sig(bt$p.value)) else "–")),
          shiny::tags$tr(shiny::tags$th("Ø Differenz Leistungsindex A − B"),
                         shiny::tags$td(paste0(ifelse(diff > 0, "+", ""), round(100 * diff), " Prozentpunkte"))),
          shiny::tags$tr(shiny::tags$th("Wilcoxon (gepaart)"),
                         shiny::tags$td(if (!is.null(wt)) paste0("p = ", format.pval(wt$p.value, digits = 2), " → ", sig(wt$p.value)) else "ab 5 Duellen")),
          shiny::tags$tr(shiny::tags$th("Letztes Duell"),
                         shiny::tags$td(paste0(fmt_date(max(d$event_date)), ": ", d$place_a[nrow(d)], ". vs. ", d$place_b[nrow(d)], "."))),
          shiny::tags$tr(shiny::tags$th("Serie zuletzt"),
                         shiny::tags$td({ r <- rev(d$result); k <- sum(cumprod(r == r[1])); paste0(k, "× in Folge: ", r[1]) }))
        ),
        note("Kleine Fallzahlen: p-Werte sind Orientierung, keine Urteile. Duelle sind nicht unabhängig (gleiche Saison, gleiche Wertungsrichter).")
      )
    })

    output$duel_plot <- plotly::renderPlotly({
      d <- duels()
      shiny::validate(shiny::need(nrow(d) > 0, "Keine direkten Duelle."))
      mx <- max(c(d$place_a, d$place_b)) + 1
      col <- ifelse(d$result == "A vorn", PAIR_COL[1], ifelse(d$result == "B vorn", PAIR_COL[2], INK$muted))
      p <- plotly::plot_ly(d, x = ~place_b, y = ~place_a, type = "scatter", mode = "markers",
                           marker = list(size = ifelse(d$federation == "IDO", 14, 12), color = col,
                                         symbol = ifelse(d$federation == "IDO", "diamond", "circle"), line = list(color = "white", width = 1.5)),
                           text = ~paste0(fmt_date(event_date), " · ", event_label, ifelse(federation == "IDO", " (IDO)", ""), "<br>", event_title, "<br>", age_group, " ", dplyr::coalesce(perf_class, ""),
                                          "<br>A: ", place_a, ". · B: ", place_b, ". (Feld ", field_size, ")"),
                           hoverinfo = "text") |>
        plotly::add_segments(x = 0.5, xend = mx, y = 0.5, yend = mx, line = list(color = INK$axis, dash = "dot"),
                             hoverinfo = "skip", inherit = FALSE, showlegend = FALSE)
      plotly_base(p, showlegend = FALSE,
                  xaxis = list(title = paste("Platz", lab(input$b)), autorange = "reversed", dtick = 1, gridcolor = INK$grid),
                  yaxis = list(title = paste("Platz", lab(input$a)), autorange = "reversed", dtick = 1, gridcolor = INK$grid),
                  annotations = list(list(x = 0.02, y = 0.98, xref = "paper", yref = "paper", showarrow = FALSE,
                                          text = "oberhalb der Diagonale: A vorn", font = list(color = INK$muted, size = 11), xanchor = "left")))
    })

    output$elo_plot <- plotly::renderPlotly({
      ids <- c(input$a, input$b)
      e <- db$elo |> dplyr::filter(pair_id %in% ids)
      shiny::validate(shiny::need(nrow(e) > 0, "Kein Elo-Verlauf."))
      p <- plotly::plot_ly()
      for (k in 1:2) {
        ek <- e |> dplyr::filter(pair_id == ids[k]) |> dplyr::arrange(event_date)
        if (nrow(ek)) p <- p |> plotly::add_trace(data = ek, x = ~event_date, y = ~elo_after, type = "scatter", mode = "lines",
                                                   line = list(color = PAIR_COL[k], width = 2, shape = "hv"), name = lab(ids[k]),
                                                   text = ~paste0(fmt_date(event_date), ": ", round(elo_after)), hoverinfo = "text+name")
      }
      plotly_base(p, legend = list(orientation = "h", y = -0.2), xaxis = list(title = "", gridcolor = INK$grid),
                  yaxis = list(title = "Elo", gridcolor = INK$grid))
    })

    output$context_plot <- plotly::renderPlotly({
      shiny::req(input$a, input$b)
      a <- st() |> dplyr::filter(pair_id == input$a, start_type == "Paar", !is.na(rel_place))
      b_events <- unique(st()$event_id[st()$pair_id == input$b])
      a <- a |> dplyr::mutate(ctx = ifelse(event_id %in% b_events, "B im Turnier", "B nicht im Turnier"))
      shiny::validate(shiny::need(dplyr::n_distinct(a$ctx) == 2, "Für den Vergleich fehlen Turniere mit bzw. ohne Paar B."))
      mw <- suppressWarnings(stats::wilcox.test(rel_place ~ ctx, data = a, exact = FALSE))
      p <- plotly::plot_ly(a, x = ~ctx, y = ~I(100 * rel_place), type = "box", boxpoints = "all", jitter = 0.35, pointpos = 0,
                           marker = list(color = PAIR_COL[1], size = 6, opacity = 0.6), line = list(color = INK$secondary),
                           fillcolor = "rgba(42,120,214,0.10)",
                           text = ~paste0(fmt_date(event_date), " · ", event_label, " · Platz ", place_num), hoverinfo = "text+y")
      plotly_base(p, showlegend = FALSE, xaxis = list(title = ""),
                  yaxis = list(title = paste("Index", lab(input$a), "(%)"), range = c(-5, 105), gridcolor = INK$grid),
                  annotations = list(list(x = 0.5, y = 1.06, xref = "paper", yref = "paper", showarrow = FALSE,
                                          text = paste0("Mann-Whitney-U: p = ", format.pval(mw$p.value, digits = 2)),
                                          font = list(size = 11, color = INK$secondary))))
    })

    output$table <- DT::renderDT({
      duels() |> dplyr::arrange(dplyr::desc(event_date)) |>
        dplyr::transmute(Datum = event_date, Verband = federation, Turnier = event_label, Veranstaltung = event_title,
                         Altersgruppe = age_group, Klasse = perf_class, `Platz A` = place_a, `Platz B` = place_b,
                         Feld = field_size, Ergebnis = result) |>
        dt_de(pageLength = 10)
    })
  })
}
