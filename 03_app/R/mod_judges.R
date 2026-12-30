# =============================================================================
# mod_judges.R – Wertungsrichter Discofox: wer wertet – und wie haben sie selbst getanzt?
# Nur öffentliche Angaben (TAF-Wertungsrichterliste, Turnierberichte). Keine Einzelwertungen.
# =============================================================================

JUDGE_PAGE <- "https://taf-germany.de/turniere/taf-wertungsrichter/taf-wertungsrichter-discofox/index.html"

# Öffentliche Website: nur die Angaben der TAF-Liste (Kürzel, Rolle, Lizenz, Status) – ohne die
# intern rekonstruierte Zuordnung zu vollen Namen und Tanzlaufbahnen. Erkennbar an leeren voller_name.
judges_public <- function(judges) is.null(judges$voller_name) || all(is.na(judges$voller_name))

mod_judges_ui <- function(id, public = FALSE) {
  ns <- shiny::NS(id)
  filt <- c("Alle" = "all", "aktiv" = "active", "Supervisor" = "sup", "mit eigener Turnierlaufbahn" = "dancer")
  if (public) filt <- filt[1:3]
  bslib::navset_card_underline(
    bslib::nav_panel("Aktuelle TAF-Wertungsrichter",
      shiny::div(class = "d-flex flex-wrap gap-3 align-items-end mb-2",
        shiny::radioButtons(ns("filter"), NULL, inline = TRUE, filt, selected = "all"),
        if (!public) shiny::radioButtons(ns("sort"), NULL, inline = TRUE, c("A–Z" = "az", "nach Erfolgen" = "erfolg"), selected = "az")),
      shiny::uiOutput(ns("kpis")),
      shiny::uiOutput(ns("cards")),
      if (public) note("Liste, Rollen und Lizenzen laut ", shiny::tags$a(href = JUDGE_PAGE, target = "_blank", "TAF-Wertungsrichterseite Discofox"),
                       " (dort mit Fotos). Angezeigt werden die Bezeichnungen, unter denen die TAF ihre Wertungsrichter selbst veröffentlicht.") else
      note("Liste und Rollen laut ", shiny::tags$a(href = JUDGE_PAGE, target = "_blank", "TAF-Wertungsrichterseite Discofox"),
           " (dort mit Fotos). Die TAF nennt nur Vornamen; volle Namen stammen aus öffentlichen Turnierberichten oder dem Abgleich mit der Tänzerdatenbank ",
           "und sind gekennzeichnet: ", shiny::tags$b("belegt"), " = voller Name als TAF-Wertungsrichter/in in einer Ergebnisliste oder einem Bericht · ",
           shiny::tags$b("stark"), " = mehrere eindeutige Indizien · ", shiny::tags$b("offen"), " = noch keine belastbare Zuordnung. ",
           "Meistertitel = Deutscher Meister (S-Klasse, Kür, Formation) sowie IDO-Welt- und Europameister. Gebietsmeistertitel (Reglement B.11) werden extra gezählt. ",
           "Siege im Deutschland Cup/German Masters sind normale Siege, Siege in C/B/A bei Meisterschaften Klassensiege. S1/S2/S3 = S-Klasse Erwachsene 1/2/3 (früher Hauptgruppe I/II/III). Karte anklicken → Tanzkarriere im Reiter „Personen“.")),
    if (!public) bslib::nav_panel("TAF: Vom Parkett ans Wertungspult",
      bslib::card(full_screen = TRUE, bslib::card_header("Eigene Turnierjahre der aktuellen TAF-Wertungsrichter (dunkel = Jahre in der S-Klasse)"),
                  plotly::plotlyOutput(ns("gantt"), height = "620px")),
      shiny::uiOutput(ns("exceptions")),
      bslib::card(bslib::card_header("Aktuelle TAF-Wertungsrichter als Tänzer"), DT::DTOutput(ns("dancer_table")))),
    bslib::nav_panel("Archiv: Wertungsgerichte 2000–2006",
      note(shiny::tags$b("Historisch / anekdotisch: "), "Wertungsgerichte, die das discofox.de-Archiv 2000–2006 mit vollem Namen veröffentlicht hat – ",
           "nicht identisch mit der heutigen TAF-Liste und nur für einzelne Turniere überliefert. Spalte „Verband“: TAF-Meisterschaften (NDM 2000, WDM 2001, DM 2002), ",
           "IDO (EM 2001, WM 2005) und offene Turniere (z. B. JUST FOR FUN, Bodensee Cup). Aktuelle TAF-Ergebnislisten (taf.k5v.de) nennen keine Wertungsrichter."),
      bslib::layout_columns(col_widths = c(5, 7),
        DT::DTOutput(ns("hist_people")),
        DT::DTOutput(ns("hist_table"))))
  )
}

mod_judges_server <- function(id, db, parent_session = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    # erst beim Öffnen des Reiters rechnen (spart Startzeit, v. a. in der Browser-Version)
    public <- judges_public(db$judges)
    jr <- shiny::reactive({
    j <- db$judges |>
      dplyr::left_join(db$persons |> dplyr::select(person_id, n_partners), by = "person_id")
    cs <- lapply(j$person_id, function(pid) {
      if (is.na(pid)) return(NULL)
      career_summary(db$starts |> dplyr::filter(person_1_id == pid | person_2_id == pid))
    })
    g <- function(k, f = NA) vapply(cs, function(z) if (is.null(z) || is.null(z[[k]])) f else z[[k]], f)
    j <- j |> dplyr::mutate(has_c = !vapply(cs, is.null, TRUE),
      von = g("von", NA_integer_), bis = g("bis", NA_integer_), starts = g("starts", NA_integer_), best_class = g("best", NA_character_),
      s_von = g("s_von", NA_integer_), s_bis = g("s_bis", NA_integer_), s_starts = g("s_starts", NA_integer_), s_groups = g("s_groups", NA_character_),
      wins = g("wins", NA_integer_), podiums = g("podiums", NA_integer_), titles = g("titles", NA_integer_),
      class_wins = g("class_wins", NA_integer_), title_txt = g("title_txt", NA_character_),
      region_titles = g("region_titles", NA_integer_), region_txt = g("region_txt", NA_character_))
    j$person_id[!j$has_c] <- NA
    j
    })

    sel <- shiny::reactive({
      j <- jr()
      s <- switch(input$filter, active = j |> dplyr::filter(aktiv == "ja"), sup = j |> dplyr::filter(grepl("Supervisor", rolle)),
             dancer = j |> dplyr::filter(!is.na(person_id)), j)
      if (identical(input$sort, "erfolg")) s <- s |> dplyr::arrange(dplyr::desc(dplyr::coalesce(titles, -1)), dplyr::desc(dplyr::coalesce(region_titles, -1)), dplyr::desc(dplyr::coalesce(s_starts, -1)), dplyr::desc(dplyr::coalesce(starts, -1)))
      s
    })
    output$kpis <- shiny::renderUI({
      j <- jr()
      if (public) return(bslib::layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
        kpi("TAF-Wertungsrichter Discofox", nrow(j), "laut TAF-Liste"),
        kpi("aktiv", sum(j$aktiv == "ja", na.rm = TRUE), ""),
        kpi("Supervisor", sum(grepl("Supervisor", j$rolle)), "")))
      d <- j |> dplyr::filter(!is.na(person_id))
      ttl <- lapply(j$person_id[!is.na(j$person_id)], function(pid) title_rows(db$starts |> dplyr::filter(person_1_id == pid | person_2_id == pid)))
      n_dm <- sum(vapply(ttl, function(t) any(grepl("^Deutscher Meister", t$typ)), TRUE))
      n_geb <- sum(vapply(ttl, function(t) any(t$kind == "gebiet"), TRUE))
      n_int <- sum(vapply(ttl, function(t) any(grepl("IDO", t$typ) & grepl("Welt|Europa", t$typ)), TRUE))
      act <- sum(db$persons$active[match(d$person_id, db$persons$person_id)], na.rm = TRUE)
      bslib::layout_columns(fill = FALSE, col_widths = c(3, 3, 3, 3),
        kpi("Selbst Turniertänzer", paste0(nrow(d), " von ", nrow(j), " TAF-WR"), paste0(sum(d$best_class %in% "S"), " bis in die S-Klasse")),
        kpi("Ø eigene Laufbahn", paste0(round(mean(d$bis - d$von + 1)), " Jahre"),
            paste0("davon Ø ", round(mean(d$s_bis - d$s_von + 1, na.rm = TRUE)), " Jahre S-Klasse · Ø ", round(mean(d$starts)), " Starts")),
        kpi("Mit Meistertitel (DM/EM/WM)", sum(d$titles > 0, na.rm = TRUE), paste0(n_dm, " Deutsche Meister · ", n_int, " Welt-/Europameister · ", n_geb, " Gebietsmeister")),
        kpi("Tanzen noch selbst", act, "Start in den letzten 24 Monaten"))
    })
    output$cards <- shiny::renderUI({
      s <- sel()
      span_y <- function(a, b) if (is.na(a)) "" else if (a == b) as.character(a) else paste0(a, "–", b)
      shiny::div(class = "df-judges", lapply(seq_len(nrow(s)), function(i) {
        r <- s[i, ]
        conf <- dplyr::coalesce(r$sicherheit, "offen")
        dancer <- !is.na(r$person_id)
        shiny::div(class = paste("df-judge", if (!dancer) "df-judge-nodata"),
          onclick = if (dancer) sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", session$ns("pick"), r$person_id) else NULL,
          shiny::div(class = "df-judge-head",
            shiny::span(class = "df-judge-name", r$kurzname),
            if (grepl("Supervisor", r$rolle)) shiny::span(class = "df-chip", "Supervisor"),
            if (!is.na(r$lizenz) && nzchar(r$lizenz)) shiny::span(class = "df-chip", paste0("Lizenz ", r$lizenz)),
            if (r$aktiv != "ja") shiny::span(class = "df-badge df-badge-off", "nicht aktiv")),
          if (!public) shiny::div(class = "df-judge-full", if (!is.na(r$voller_name) && nzchar(r$voller_name)) r$voller_name else "Name noch offen",
                     shiny::span(class = paste0("df-conf df-conf-", conf), conf)),
          if (!is.na(r$alias) && nzchar(r$alias)) shiny::div(class = "df-judge-meta",
            if (grepl("^alternativ", r$alias)) r$alias else paste0("auch: ", r$alias)),
          if (dancer) shiny::tagList(
            shiny::div(class = "df-judge-stats",
              shiny::div(shiny::span("Turniere"), shiny::tags$b(span_y(r$von, r$bis)), shiny::span(paste0(r$bis - r$von + 1, " J. · ", r$starts, " Starts"))),
              shiny::div(shiny::span("höchste Klasse"), shiny::tags$b(dplyr::coalesce(r$best_class, "–")),
                         shiny::span(if (isTRUE(r$s_starts > 0)) paste0(r$s_groups, " · ", r$s_starts, " Starts") else "")),
              shiny::div(shiny::span("S-Klasse"), shiny::tags$b(if (isTRUE(r$s_starts > 0)) span_y(r$s_von, r$s_bis) else "–"),
                         shiny::span(if (isTRUE(r$s_starts > 0)) paste0(r$s_bis - r$s_von + 1, " J.") else "")),
              shiny::div(shiny::span("Siege"), shiny::tags$b(r$wins), shiny::span(paste0(r$podiums, " Podien")))),
            shiny::div(class = "df-judge-titles",
              if (!is.na(r$title_txt)) shiny::tagList(shiny::icon("trophy"), " ", shiny::tags$b(paste0(r$titles, " Meistertitel: ")), r$title_txt)
              else shiny::span(class = "df-muted", "keine Meistertitel (DM/EM/WM)"),
              if (!is.na(r$region_txt)) shiny::div(class = "df-judge-region", shiny::icon("map"), " ", shiny::tags$b(paste0(r$region_titles, "× Gebietsmeister: ")), r$region_txt),
              if (isTRUE(r$class_wins > 0)) shiny::span(class = "df-muted", paste0(r$class_wins, " Klassensiege (C–A)"))))
          else if (!public) shiny::div(class = "df-judge-meta df-muted", "keine eigenen Turnierstarts erfasst (ab 2000)"))
      }))
    })
    shiny::observeEvent(input$pick, {
      if (is.null(parent_session)) return()
      shiny::updateSelectizeInput(parent_session, "person-person", selected = input$pick, server = TRUE, choices = db$person_choices)
      bslib::nav_select("nav", "Personen", session = parent_session)
    })

    dancers_r <- shiny::reactive(jr() |> dplyr::filter(!is.na(person_id)) |> dplyr::mutate(first_year = von, last_year = bis, n_starts = starts) |> dplyr::arrange(first_year))
    output$gantt <- plotly::renderPlotly({
      dancers <- dancers_r()
      shiny::validate(shiny::need(nrow(dancers) > 0, "Keine Zuordnung."))
      d <- dancers |> dplyr::arrange(first_year, last_year) |>
        dplyr::mutate(lab = paste0(voller_name, " (", kurzname, ")"), lab = factor(lab, levels = rev(unique(lab))))
      p <- plotly::plot_ly(d, type = "bar", orientation = "h", y = ~lab, base = ~first_year - 0.45, x = ~last_year - first_year + 0.9,
                           marker = list(color = "#c9dcf5"), name = "Turnierjahre",
                           text = ~paste0("<b>", voller_name, "</b><br>", first_year, "–", last_year, " · ", n_starts, " Starts · höchste Klasse ", dplyr::coalesce(best_class, "–"),
                                          ifelse(is.na(title_txt), "", paste0("<br>", title_txt))), hoverinfo = "text", textposition = "none")
      ds <- d |> dplyr::filter(!is.na(s_von))
      if (nrow(ds)) p <- p |> plotly::add_bars(data = ds, y = ~lab, base = ~s_von - 0.45, x = ~s_bis - s_von + 0.9, orientation = "h",
                                                 marker = list(color = PAL[["blue"]]), name = "S-Klasse", width = 0.5,
                                                 text = ~paste0(voller_name, ": S-Klasse ", s_von, "–", s_bis, " (", s_groups, ") · ", s_starts, " Starts"),
                                                 hoverinfo = "text", textposition = "none")
      plotly_base(p, barmode = "overlay", xaxis = list(title = "", dtick = 2, gridcolor = INK$grid), yaxis = list(title = "", tickfont = list(size = 10)),
                  margin = list(l = 230), legend = list(orientation = "h", y = -0.06))
    })
    output$exceptions <- shiny::renderUI({
      j <- jr()
      none <- j |> dplyr::filter(is.na(person_id))
      lowc <- j |> dplyr::filter(!is.na(person_id), !best_class %in% "S")
      note(shiny::tags$b("Ausnahmen: "), "Nach heutigem Reglement tanzen Wertungsrichter in der Regel bis in die S-Klasse. ",
           if (nrow(lowc)) paste0("Höchste Klasse unter S: ", paste0(lowc$voller_name, " (", lowc$best_class, ")", collapse = ", "), ". ") else "",
           if (nrow(none)) paste0("Keine eigenen Starts in den Ergebnislisten ab 2000 (früher getanzt, nur als Trainer aktiv oder Name nicht zugeordnet): ",
                                  paste(dplyr::coalesce(none$voller_name, paste0(none$kurzname, " (Name offen)")), collapse = ", "), "."))
    })
    output$dancer_table <- DT::renderDT({
      dancers_r() |> dplyr::arrange(dplyr::desc(titles), dplyr::desc(s_starts)) |>
        dplyr::transmute(Wertungsrichter = kurzname, Name = voller_name, Turnierjahre = paste0(first_year, "–", last_year),
                         `S-Klasse` = ifelse(is.na(s_von), "–", paste0(s_von, "–", s_bis, " (", s_groups, ")")),
                         Partner = n_partners, Starts = n_starts, `S-Starts` = s_starts, Siege = wins,
                         Meistertitel = titles, Gebietstitel = region_titles, Klassensiege = class_wins,
                         Erfolge = dplyr::coalesce(title_txt, ""), Gebietsmeister = dplyr::coalesce(region_txt, "")) |>
        DT::datatable(rownames = FALSE, options = list(dom = "ftp", pageLength = 30, scrollX = TRUE, language = DT_DE))
    })
    output$hist_people <- DT::renderDT({
      db$judges_hist |> dplyr::group_by(Name = name) |>
        dplyr::summarise(Einsätze = dplyr::n(), `davon TAF` = sum(verband == "TAF"), Jahre = paste(sort(unique(jahr)), collapse = ", "),
                         `heute TAF-WR` = ifelse(any(name %in% db$judges$voller_name), "ja", ""),
                         `selbst getanzt` = ifelse(any(!is.na(person_id)), "ja", ""), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Einsätze)) |>
        (\(x) if (public) dplyr::select(x, -`heute TAF-WR`, -`selbst getanzt`) else x)() |>
        DT::datatable(rownames = FALSE, options = list(dom = "ftp", pageLength = 10, scrollX = TRUE, language = DT_DE))
    })
    output$hist_table <- DT::renderDT({
      db$judges_hist |> dplyr::group_by(Jahr = jahr, Turnier = turnier, Verband = verband, source = quelle_url) |>
        dplyr::summarise(Wertungsgericht = paste(name, collapse = ", "), .groups = "drop") |>
        dplyr::mutate(Quelle = sprintf('<a href="%s" target="_blank">Ergebnisliste</a>', source)) |>
        dplyr::select(Jahr, Turnier, Verband, Wertungsgericht, Quelle) |>
        DT::datatable(rownames = FALSE, escape = FALSE, options = list(dom = "tp", pageLength = 10, scrollX = TRUE, language = DT_DE))
    })
  })
}
