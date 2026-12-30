# =============================================================================
# mod_hof.R – Hall of Fame: TAF (national), IDO (international), Rekorde
# =============================================================================

mod_hof_ui <- function(id, years) {
  ns <- shiny::NS(id)
  bslib::navset_card_underline(
    bslib::nav_panel("TAF – Deutsche Titel",
      bslib::layout_sidebar(fillable = FALSE, 
        sidebar = bslib::sidebar(width = 300,
          shiny::sliderInput(ns("t_years"), "Jahre", years[1], years[2], value = years, sep = "", step = 1),
          shiny::checkboxGroupInput(ns("t_codes"), "Titel",
            c("Deutsche Meisterschaft" = "DM", "Deutschland Cup" = "DC", "German Masters" = "GM",
              "Gebietsmeisterschaften (N/O/W/S)" = "GEB"), selected = c("DM")),
          shiny::checkboxGroupInput(ns("t_age"), "Altersgruppe", c("Kinder","Junioren","Adult 1","Adult 2","Adult 3","Altersübergreifend"),
                                    selected = c("Adult 1","Adult 2","Adult 3")),
          shiny::checkboxGroupInput(ns("t_class"), "Klasse / Wettbewerb", c("S","A","B","C","D","Kür","Formation","ohne Klasse" = "none"),
                                    selected = c("S"), inline = TRUE),
          note("Titel = Platz 1 im jeweiligen Wettbewerb. Meisterschaften vor 2008 stammen aus Archiven: alte TAF-Datenbank (2004), discofox.de und discofox-turnierinfo.de (2001–2008) – noch lückenhaft (u. a. DM 2005–2007).")),
        bslib::card(bslib::card_header("Ranking nach Titeln"), DT::DTOutput(ns("t_rank"))),
        bslib::card(bslib::card_header("Ehrentafel: Sieger je Jahr"), DT::DTOutput(ns("t_roll")))
      )),
    bslib::nav_panel("TAF – Ranglisten",
      bslib::layout_sidebar(fillable = FALSE,
        sidebar = bslib::sidebar(width = 300,
          shiny::sliderInput(ns("rl_years"), "Jahre", years[1], years[2], value = c(years[1], years[2]), sep = "", step = 1),
          shiny::checkboxGroupInput(ns("rl_class"), "Startklasse", c("S", "A", "B", "C", "D", "Nachwuchs"), selected = "S", inline = TRUE),
          shiny::checkboxGroupInput(ns("rl_age"), "Altersgruppe", c("Kinder", "Junioren", "Adult 1", "Adult 2", "Adult 3"),
                                    selected = c("Adult 1", "Adult 2", "Adult 3")),
          shiny::radioButtons(ns("rl_who"), "Ewige Rangliste für", c("Paare" = "pair", "Personen (alle Partner)" = "person"), selected = "pair"),
          note(shiny::tags$b("Ranglistenpunkte nach Reglement F.2.8.15: "), "überregional (Gebietsmeisterschaften, DC, GM, DM) 2 Punkte je geschlagenem Paar, ",
               "max. 50; regional 1 Punkt, max. 25; dazu Mindestpunkte 20/18/16 … bzw. 10/9/8 … ",
               "Kür, Formation, Hobby, Jack & Jill und IDO bringen keine Punkte. Wer in zwei Altersgruppen startet (z. B. S1 und S2), ",
               "steht in beiden Ranglisten. Berechnet aus den Ergebnislisten – geprüft gegen die TAF-Ranglisten 2024/25 (98 % identisch). ",
               "Vor 2008 nur soweit Ergebnislisten erhalten sind (Archiv) – Jahressummen dort unvollständig.")),
        bslib::layout_columns(col_widths = c(6, 6),
          bslib::card(bslib::card_header("Ewige Rangliste (Summe aller Punkte)"), DT::DTOutput(ns("rl_life"))),
          bslib::card(bslib::card_header("Meiste Ranglistensiege"), DT::DTOutput(ns("rl_wins")))),
        bslib::card(bslib::card_header("Ranglistensieger je Jahr"), DT::DTOutput(ns("rl_roll")))
      )),
    bslib::nav_panel("TAF – Gebietsmeister (N/O/W/S)",
      bslib::layout_sidebar(fillable = FALSE,
        sidebar = bslib::sidebar(width = 300,
          shiny::sliderInput(ns("g_years"), "Jahre", years[1], years[2], value = c(years[1], years[2]), sep = "", step = 1),
          shiny::checkboxGroupInput(ns("g_region"), "Gebiet", c("Norddeutsche M." = "Nord", "Ostdeutsche M." = "Ost",
                                                              "Westdeutsche M." = "West", "Süddeutsche M." = "Süd"),
                                    selected = c("Nord", "Ost", "West", "Süd")),
          shiny::checkboxGroupInput(ns("g_age"), "Altersgruppe", c("Adult 1", "Adult 2", "Adult 3"), selected = c("Adult 1", "Adult 2", "Adult 3")),
          shiny::radioButtons(ns("g_mode"), "Wertung", c("Gebietsmeister-Titel (Reglement B.11)" = "title", "Turniersieg (Platz 1, auch Gäste)" = "win"),
                              selected = "title"),
          note("Reglement B.11: Gebietsmeister ist das bestplatzierte Paar ", shiny::tags$b("aus dem eigenen Gebiet"),
               " in der höchsten Startklasse (S). Gasttänzer anderer Gebiete erreichen nur Platzierungen. ",
               "Heimatgebiet = Vereinsort (Bundesland → Gebiet B.9.1), ersatzweise das Gebiet, in dem das Paar am häufigsten startet.")),
        shiny::uiOutput(ns("g_tiles")),
        bslib::navset_card_tab(full_screen = TRUE,
          title = "Ranking Gebietsmeister",
          bslib::nav_panel("Top 15 (Grafik)",
            plotly::plotlyOutput(ns("g_top"), height = "520px"),
            note("Balken = Titel je Paar, Farbe = Gebiet. Mauszeiger auf einen Balken zeigt die Jahre.")),
          bslib::nav_panel("Alle Paare (Tabelle)", shiny::div(class = "df-compact", DT::DTOutput(ns("g_rank")))),
          bslib::nav_panel("Titel je Gebiet & Altersgruppe", plotly::plotlyOutput(ns("g_plot"), height = "380px"))),
        bslib::card(bslib::card_header("Ehrentafel Gebietsmeister (alle Titel einzeln)"), shiny::div(class = "df-compact", DT::DTOutput(ns("g_roll"))))
      )),
    bslib::nav_panel("IDO – WM / EM / World Cup",
      bslib::layout_sidebar(fillable = FALSE, 
        sidebar = bslib::sidebar(width = 300,
          shiny::sliderInput(ns("i_years"), "Jahre", years[1], years[2], value = years, sep = "", step = 1),
          shiny::checkboxGroupInput(ns("i_codes"), "Meisterschaft",
            c("Weltmeisterschaft" = "WM", "Europameisterschaft" = "EM", "World Cup" = "WC", "Grand Prix" = "IGP"),
            selected = c("WM", "EM")),
          shiny::checkboxGroupInput(ns("i_age"), "IDO-Altersgruppe",
            c("Kinder (Children)" = "Kinder", "Junioren (Juniors / Junior 1+2)" = "Junioren", "Adults" = "Adult 1",
              "Adults 2" = "Adult 2", "Seniors" = "Senioren"),
            selected = c("Kinder","Junioren","Adult 1","Adult 2","Senioren")),
          shiny::checkboxInput(ns("i_jj"), "Jack & Jill (Solo) einbeziehen", FALSE),
          note("Quelle: IDO Results Archive (2007–) + discofox.de-Archiv (EM 2001, WM 2005). 2020, 2021 und 2023 fanden laut Archiv keine Discofox-WM/EM statt bzw. sind nicht gelistet.")),
        bslib::layout_columns(col_widths = c(6, 6),
          bslib::card(full_screen = TRUE, bslib::card_header("Medaillenspiegel nach Nation"), plotly::plotlyOutput(ns("i_medal_plot"), height = "360px")),
          bslib::card(bslib::card_header("Nationenwertung"), DT::DTOutput(ns("i_nations")))),
        bslib::card(bslib::card_header("Paare mit IDO-Medaillen"), DT::DTOutput(ns("i_pairs"))),
        bslib::card(bslib::card_header("Ehrentafel IDO-Sieger"), DT::DTOutput(ns("i_roll")))
      )),
    bslib::nav_panel("Rekorde",
      note(shiny::span(class = "df-badge df-badge-on", "aktiv"), " = Paar ist in den letzten 24 Monaten gestartet – Starts und Elo können noch wachsen. Gilt für alle Tabellen der Hall of Fame."),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header("Meiste Starts"), DT::DTOutput(ns("r_starts"))),
        bslib::card(bslib::card_header("Höchstes Elo (Spitzenwert)"), DT::DTOutput(ns("r_elo")))),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header("Längste Karrieren als Paar"), DT::DTOutput(ns("r_long"))),
        bslib::card(bslib::card_header("Größte Turniere"), DT::DTOutput(ns("r_big")))),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header("Mehrfachstarter: meiste Turniertage mit 3+ Wettbewerben"), DT::DTOutput(ns("r_multi"))),
        bslib::card(bslib::card_header("Meiste Wettbewerbe an einem Turniertag"), DT::DTOutput(ns("r_multi_max")))),
      bslib::card(bslib::card_header("Vielfahrer: meiste Kilometer zu Turnieren in Deutschland"), DT::DTOutput(ns("r_travel")),
        note("Geschätzte Fahrstrecke hin und zurück (Luftlinie × 1,3) vom Ort des Vereins, für den das Paar jeweils startete, zum Turnierort – ",
             "eine Fahrt je Turnierwochenende, Doppelstarts zählen einmal. Gezählt werden nur Turniere in Deutschland (Auto/Bahn); ",
             "Auslandsturniere (meist Flug) stehen getrennt daneben. Ø = mittlere einfache Entfernung. ",
             "„Rang Starts“ zeigt zum Vergleich, auf welchem Platz das Paar bei der Zahl der Starts liegt. Karte aller Strecken: Karte → Reisewege."))
    )
  )
}

mod_hof_server <- function(id, db) {
  shiny::moduleServer(id, function(input, output, session) {
    small <- function(df, n = 10) dt_active(df, db$pairs, n)

    # ---- Ranglisten ----
    rl <- shiny::reactive({
      db$ranglisten |> dplyr::filter(year >= input$rl_years[1], year <= input$rl_years[2],
                                     rl_class %in% input$rl_class, age_group %in% input$rl_age)
    })
    lab_list <- function(age, cls) paste0(sub("Adult ", "Erw. ", age), " · ", cls)
    output$rl_life <- DT::renderDT({
      x <- rl(); shiny::validate(shiny::need(nrow(x) > 0, "Keine Einträge."))
      if (input$rl_who == "person") {
        pp <- db$pairs |> dplyr::select(pair_id, person_1_id, person_2_id)
        x <- x |> dplyr::left_join(pp, by = "pair_id") |>
          tidyr::pivot_longer(c(person_1_id, person_2_id), names_to = "slot", values_to = "person_id") |>
          dplyr::left_join(db$persons |> dplyr::select(person_id, name, active), by = "person_id") |>
          dplyr::group_by(person_id, name) |>
          dplyr::summarise(Punkte = sum(points), Jahre = dplyr::n_distinct(year), Turniere = sum(n_turniere),
                           Ranglistensiege = sum(rank == 1), Partner = dplyr::n_distinct(pair_id), aktiv = any(dplyr::coalesce(active, FALSE)), .groups = "drop") |>
          dplyr::arrange(dplyr::desc(Punkte)) |> utils::head(200) |>
          dplyr::transmute(Rang = dplyr::row_number(), Person = name, Punkte, Jahre, Turniere, Ranglistensiege, Partner,
                           Status = ifelse(aktiv, "aktiv", ""))
        col <- which(names(x) == "Status") - 1
        return(DT::datatable(x, rownames = FALSE, options = list(pageLength = 10, dom = "tip", scrollX = TRUE, language = DT_DE,
          rowCallback = DT::JS(sprintf("function(r,d){ if(d[%d]==='aktiv'){ $(r).addClass('df-row-active'); } }", col)))))
      }
      x |> dplyr::group_by(pair_id, Paar = pair_label) |>
        dplyr::summarise(Punkte = sum(points), Jahre = dplyr::n_distinct(year), Turniere = sum(n_turniere),
                         Ranglistensiege = sum(rank == 1), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Punkte)) |> utils::head(200) |>
        dplyr::transmute(Rang = dplyr::row_number(), Paar, Punkte, Jahre, Turniere, `RL-Siege` = Ranglistensiege) |> small()
    })
    output$rl_wins <- DT::renderDT({
      x <- rl() |> dplyr::filter(rank == 1); shiny::validate(shiny::need(nrow(x) > 0, "Keine Ranglistensieger im Filter."))
      x |> dplyr::group_by(Paar = pair_label) |>
        dplyr::summarise(Siege = dplyr::n(), Jahre = paste(sort(unique(year)), collapse = ", "),
                         Listen = paste(sort(unique(lab_list(age_group, rl_class))), collapse = ", "), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Siege)) |> small()
    })
    output$rl_roll <- DT::renderDT({
      x <- rl(); shiny::validate(shiny::need(nrow(x) > 0, "Keine Einträge."))
      x |> dplyr::filter(rank <= 3) |>
        dplyr::mutate(Liste = lab_list(age_group, rl_class), txt = paste0(pair_label, " (", points, ")")) |>
        dplyr::group_by(Jahr = year, Liste) |>
        dplyr::summarise(`1.` = paste(txt[rank == 1], collapse = " / "), `2.` = paste(txt[rank == 2], collapse = " / "),
                         `3.` = paste(txt[rank == 3], collapse = " / "), Paare = dplyr::first(n_paare), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Jahr), Liste) |>
        DT::datatable(rownames = FALSE, options = list(pageLength = 10, dom = "tip", scrollX = TRUE, language = DT_DE))
    })

    # ---- Mehrfachstarts (mehrere Wettbewerbe am selben Turniertag) ----
    multi <- shiny::reactive(db$starts |> dplyr::filter(start_type == "Paar", grepl("^PAIR_", pair_id), !level %in% c("Hobby/Breitensport", "Spaßturnier")) |>
      dplyr::group_by(pair_id, pair_label, event_date, event_title) |>
      dplyr::summarise(k = dplyr::n_distinct(paste(age_group, perf_class)),
                       was = paste(sort(unique(paste(sub("Adult ", "Erw. ", age_group), dplyr::coalesce(perf_class, "")))), collapse = " + "), .groups = "drop"))
    output$r_multi <- DT::renderDT(small(multi() |> dplyr::filter(k >= 3) |> dplyr::group_by(Paar = pair_label) |>
      dplyr::summarise(`Turniertage mit 3+` = dplyr::n(), `davon 4+` = sum(k >= 4), `Doppelstarts (2)` = NA_integer_, .groups = "drop") |>
      dplyr::left_join(multi() |> dplyr::filter(k == 2) |> dplyr::count(Paar = pair_label, name = "d2"), by = "Paar") |>
      dplyr::mutate(`Doppelstarts (2)` = dplyr::coalesce(d2, 0L)) |> dplyr::select(-d2) |>
      dplyr::arrange(dplyr::desc(`Turniertage mit 3+`))))
    output$r_multi_max <- DT::renderDT(small(multi() |> dplyr::filter(k >= 3) |> dplyr::arrange(dplyr::desc(k), dplyr::desc(event_date)) |>
      dplyr::transmute(Paar = pair_label, Datum = event_date, Turnier = event_title, Wettbewerbe = k, Felder = was)))

    taf_wins <- shiny::reactive({
      codes <- input$t_codes
      if ("GEB" %in% codes) codes <- c(codes, "NDM", "ODM", "WDM", "SDM", "NDM/ODM")
      cls <- input$t_class
      db$starts |>
        dplyr::filter(federation %in% c("TAF", "offen/andere"), win, !grepl("team_membership", record_origin), event_code %in% codes,
                      year >= input$t_years[1], year <= input$t_years[2], age_group %in% input$t_age,
                      dplyr::coalesce(perf_class, "none") %in% cls |
                        (start_type == "Kür" & "Kür" %in% cls) | (start_type == "Formation" & "Formation" %in% cls)) |>
        dplyr::filter(age_group %in% input$t_age | start_type %in% c("Kür", "Formation"))
    })

    output$t_rank <- DT::renderDT({
      taf_wins() |> dplyr::group_by(Paar = pair_label) |>
        dplyr::summarise(Titel = dplyr::n(), DM = sum(event_code == "DM"), DC = sum(event_code == "DC"),
                         GM = sum(event_code == "GM"), Gebiet = sum(event_code %in% c("NDM","ODM","WDM","SDM","NDM/ODM")),
                         `DM-Jahre` = paste(sort(unique(year[event_code == "DM"])), collapse = ", "),
                         Altersgruppen = paste(sort(unique(age_group)), collapse = ", "), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Titel), dplyr::desc(DM)) |>
        # nur Spalten der links gewählten Titel (sonst stünden dort nur Nullen)
        dplyr::select(-dplyr::any_of(c(DM = "DM", DC = "DC", GM = "GM", GEB = "Gebiet")[setdiff(c("DM", "DC", "GM", "GEB"), input$t_codes)]),
                      -dplyr::any_of(if (!"DM" %in% input$t_codes) "DM-Jahre"),
                      -dplyr::any_of(if (length(input$t_codes) == 1) "Titel")) |>
        dt_active(db$pairs, 10, "ftip")
    })
    output$t_roll <- DT::renderDT({
      taf_wins() |> dplyr::arrange(dplyr::desc(event_date)) |>
        dplyr::transmute(Jahr = year, Datum = event_date, Titel = event_label, Wettbewerb = start_type,
                         Altersgruppe = age_group, Klasse = perf_class, Sieger = pair_label, Feld = field_size, Ort = city) |>
        dt_de()
    })

    reg <- shiny::reactive({
      x <- db$starts |> dplyr::filter(federation == "TAF", !is.na(title_region), start_type == "Paar",
                                      year >= input$g_years[1], year <= input$g_years[2],
                                      title_region %in% input$g_region, age_group %in% input$g_age)
      if (input$g_mode == "title") x |> dplyr::filter(region_title) else x |> dplyr::filter(win, perf_class %in% "S")
    })
    REG_COL <- c(Nord = PAL[["blue"]], Ost = PAL[["orange"]], West = PAL[["aqua"]], `Süd` = PAL[["violet"]])
    REG_NAME <- c(Nord = "Norddeutsche M.", Ost = "Ostdeutsche M.", West = "Westdeutsche M.", `Süd` = "Süddeutsche M.")
    year_runs <- function(y) {                       # 2012, 2013, 2014, 2016 -> „2012–14, 2016“
      y <- sort(unique(y)); if (!length(y)) return("")
      grp <- cumsum(c(1, diff(y) != 1))
      paste(vapply(split(y, grp), function(v) if (length(v) == 1) as.character(v) else
        paste0(v[1], "–", substr(v[length(v)], 3, 4)), character(1)), collapse = ", ")
    }
    output$g_tiles <- shiny::renderUI({
      r <- reg()
      tiles <- lapply(names(REG_COL), function(g) {
        x <- r |> dplyr::filter(title_region == g)
        if (!g %in% input$g_region) return(NULL)
        top <- x |> dplyr::count(pair_label, sort = TRUE) |> utils::head(1)
        last <- x |> dplyr::filter(year == max(year, -Inf)) |> dplyr::arrange(age_order)
        shiny::div(class = "df-kpi", style = paste0("border-top:4px solid ", REG_COL[[g]], ";"),
          shiny::div(class = "df-kpi-label", REG_NAME[[g]]),
          shiny::div(class = "df-kpi-value", nrow(x), shiny::span(class = "df-kpi-sub", " Titel")),
          if (nrow(top)) shiny::div(class = "df-kpi-sub", shiny::tags$b("Rekord: "), top$pair_label, " (", top$n, ")"),
          if (nrow(last)) shiny::div(class = "df-kpi-sub", shiny::tags$b(paste0("Zuletzt ", last$year[1], ": ")),
                                     paste(unique(last$pair_label), collapse = " · ")))
      })
      do.call(bslib::layout_column_wrap, c(list(width = "240px", fill = FALSE, class = "mb-3"), Filter(Negate(is.null), tiles)))
    })
    output$g_top <- plotly::renderPlotly({
      r <- reg()
      shiny::validate(shiny::need(nrow(r) > 0, "Keine Titel in der Auswahl."))
      tot <- r |> dplyr::count(pair_label, name = "tot") |> dplyr::arrange(dplyr::desc(tot), pair_label) |> utils::head(15)
      yrs <- r |> dplyr::group_by(pair_label) |> dplyr::summarise(jahre = year_runs(year), .groups = "drop")
      x <- r |> dplyr::filter(pair_label %in% tot$pair_label) |> dplyr::count(pair_label, title_region) |>
        dplyr::left_join(yrs, by = "pair_label")
      lv <- rev(tot$pair_label)
      p <- plotly::plot_ly()
      for (g in intersect(names(REG_COL), unique(x$title_region))) {
        xg <- x |> dplyr::filter(title_region == g)
        p <- p |> plotly::add_bars(data = xg, y = ~factor(pair_label, levels = lv), x = ~n, orientation = "h",
                                   name = REG_NAME[[g]], marker = list(color = REG_COL[[g]], line = list(color = INK$surface, width = 2)),
                                   customdata = ~jahre,
                                   hovertemplate = paste0("%{y}<br>", REG_NAME[[g]], ": %{x} Titel<br>Jahre gesamt: %{customdata}<extra></extra>"))
      }
      p <- p |> plotly::add_annotations(data = tot, x = ~tot, y = ~pair_label, text = ~tot, xanchor = "left", xshift = 6,
                                        showarrow = FALSE, font = list(color = INK$secondary, size = 12))
      plotly_base(p, barmode = "stack", bargap = 0.35,
                  xaxis = list(title = "Titel", gridcolor = INK$grid, dtick = 2, range = c(0, max(tot$tot) * 1.12)),
                  yaxis = list(title = "", automargin = TRUE, categoryorder = "array", categoryarray = lv),
                  legend = list(orientation = "h", y = 1.08, x = 0, traceorder = "normal"), margin = list(l = 10, r = 20, t = 30, b = 40))
    })
    output$g_plot <- plotly::renderPlotly({
      r <- reg() |> dplyr::count(title_region, age_group) |>
        dplyr::mutate(title_region = factor(title_region, levels = c("Nord", "Ost", "West", "Süd")))
      shiny::validate(shiny::need(nrow(r) > 0, "Keine Titel in der Auswahl."))
      cols <- c("Adult 1" = PAL[["blue"]], "Adult 2" = PAL[["orange"]], "Adult 3" = PAL[["aqua"]])
      p <- plotly::plot_ly()
      for (a in intersect(names(cols), unique(r$age_group))) {
        ra <- r |> dplyr::filter(age_group == a)
        p <- p |> plotly::add_bars(data = ra, x = ~title_region, y = ~n, name = a, marker = list(color = cols[[a]]),
                                   hovertemplate = paste0("%{x} · ", a, ": %{y}<extra></extra>"))
      }
      plotly_base(p, barmode = "stack", xaxis = list(title = ""), yaxis = list(title = "Titel", gridcolor = INK$grid),
                  legend = list(orientation = "h", y = -0.15))
    })
    output$g_rank <- DT::renderDT({
      reg() |> dplyr::group_by(Paar = pair_label) |>
        dplyr::summarise(Titel = dplyr::n(), Nord = sum(title_region == "Nord"), Ost = sum(title_region == "Ost"),
                         West = sum(title_region == "West"), `Süd` = sum(title_region == "Süd"),
                         Jahre = year_runs(year), Altersgruppen = paste(sort(unique(age_group)), collapse = ", "),
                         .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Titel), Paar) |>
        dplyr::mutate(dplyr::across(c(Nord, Ost, West, `Süd`), ~ ifelse(.x == 0, "", as.character(.x))),
                      Altersgruppen = gsub("Adult ", "A", Altersgruppen)) |>
        dt_active(db$pairs, 10, "ftip")
    })
    output$g_roll <- DT::renderDT({
      reg() |> dplyr::arrange(dplyr::desc(event_date), title_region, age_order) |>
        dplyr::transmute(Jahr = year, Datum = event_date, Gebiet = title_region, Meisterschaft = event_label, Altersgruppe = age_group,
                         Paar = pair_label, Platz = place_num, Feld = field_size, Heimatgebiet = home_region, Ort = city) |>
        dt_de()
    })

    ido <- shiny::reactive({
      db$starts |> dplyr::filter(federation == "IDO", event_code %in% input$i_codes,
                                 year >= input$i_years[1], year <= input$i_years[2],
                                 age_group %in% input$i_age,
                                 start_type %in% c("Paar", if (isTRUE(input$i_jj)) "Jack & Jill"))
    })
    medals <- shiny::reactive({
      ido() |> dplyr::filter(!is.na(nation)) |> dplyr::group_by(Nation = nation) |>
        dplyr::summarise(Gold = sum(place_num == 1, na.rm = TRUE), Silber = sum(place_num == 2, na.rm = TRUE),
                         Bronze = sum(place_num == 3, na.rm = TRUE), Starts = dplyr::n(),
                         Finale = sum(place_num <= 6, na.rm = TRUE), Paare = dplyr::n_distinct(pair_id), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Gold), dplyr::desc(Silber), dplyr::desc(Bronze), dplyr::desc(Starts))
    })
    output$i_medal_plot <- plotly::renderPlotly({
      m <- medals() |> dplyr::filter(Gold + Silber + Bronze > 0) |> utils::head(12)
      shiny::validate(shiny::need(nrow(m) > 0, "Keine Medaillen in der Auswahl."))
      m$Nation <- factor(m$Nation, levels = rev(m$Nation))
      p <- plotly::plot_ly(m, y = ~Nation, x = ~Gold, type = "bar", orientation = "h", name = "Gold",
                           marker = list(color = "#d4a017"), hovertemplate = "%{y}: %{x} Gold<extra></extra>") |>
        plotly::add_bars(x = ~Silber, name = "Silber", marker = list(color = "#9aa0a6"), hovertemplate = "%{y}: %{x} Silber<extra></extra>") |>
        plotly::add_bars(x = ~Bronze, name = "Bronze", marker = list(color = "#b0703c"), hovertemplate = "%{y}: %{x} Bronze<extra></extra>")
      plotly_base(p, barmode = "stack", xaxis = list(title = "Medaillen", gridcolor = INK$grid), yaxis = list(title = ""),
                  legend = list(orientation = "h", y = -0.15), margin = list(l = 120))
    })
    output$i_nations <- DT::renderDT(small(medals()))
    output$i_pairs <- DT::renderDT({
      ido() |> dplyr::group_by(Paar = pair_label, Nation = nation) |>
        dplyr::summarise(Gold = sum(place_num == 1, na.rm = TRUE), Silber = sum(place_num == 2, na.rm = TRUE),
                         Bronze = sum(place_num == 3, na.rm = TRUE), Starts = dplyr::n(),
                         `Bester Platz` = min(place_num, na.rm = TRUE),
                         Titel = paste(unique(paste(event_code, year, age_group)[place_num %in% 1]), collapse = "; "),
                         .groups = "drop") |>
        dplyr::filter(Gold + Silber + Bronze > 0) |>
        dplyr::arrange(dplyr::desc(Gold), dplyr::desc(Silber), dplyr::desc(Bronze)) |> dt_active(db$pairs, 10, "ftip")
    })
    output$i_roll <- DT::renderDT({
      ido() |> dplyr::filter(place_num == 1) |> dplyr::arrange(dplyr::desc(event_date), age_order) |>
        dplyr::transmute(Jahr = year, Meisterschaft = event_label, Altersgruppe = age_group_raw, Sieger = pair_label,
                         Nation = nation, Feld = field_size, Ort = city, Land = event_country) |> dt_de()
    })

    pp <- db$pairs |> dplyr::filter(grepl("^PAIR_", pair_id))
    output$r_starts <- DT::renderDT(small(pp |> dplyr::arrange(dplyr::desc(n_starts)) |> utils::head(100) |>
      dplyr::transmute(Paar = pair_label, Starts = n_starts, Siege = wins, Jahre = paste0(first_year, "–", last_year))))
    output$r_elo <- DT::renderDT(small(pp |> dplyr::filter(!is.na(elo_peak)) |> dplyr::arrange(dplyr::desc(elo_peak)) |> utils::head(100) |>
      dplyr::transmute(Paar = pair_label, `Elo Spitze` = round(elo_peak), `Elo aktuell` = round(elo_current), Starts = n_starts)))
    output$r_long <- DT::renderDT(small(pp |> dplyr::mutate(Jahre = last_year - first_year + 1) |> dplyr::arrange(dplyr::desc(Jahre), dplyr::desc(n_starts)) |>
      utils::head(100) |> dplyr::transmute(Paar = pair_label, Jahre, von = first_year, bis = last_year, Starts = n_starts)))
    output$r_travel <- DT::renderDT({
      shiny::req(!is.null(db$reisen_paare))
      f <- function(x) ifelse(is.na(x), "–", format(round(x), big.mark = ".", decimal.mark = ","))
      rang_starts <- rank(-db$pairs$n_starts, ties.method = "min"); names(rang_starts) <- db$pairs$pair_id
      small(db$reisen_paare |> dplyr::filter(turniere_inland > 0) |> dplyr::arrange(dplyr::desc(km_inland)) |> utils::head(100) |>
        dplyr::transmute(Paar = pair_label, Vereinsort = heimat, Fahrten = turniere_inland, `km Inland ≈` = round(km_inland),
                         `Ø km` = km_schnitt_inland, `weiteste Fahrt` = paste0(weitestes_inland, " (", f(weitestes_inland_km), " km)"),
                         `Ausland (Flug)` = ifelse(turniere_ausland > 0, paste0(turniere_ausland, "× · ≈ ", f(km_ausland), " km"), "–"),
                         `Rang Starts` = unname(rang_starts[pair_id]))) |>
        DT::formatRound("km Inland ≈", digits = 0, mark = ".", dec.mark = ",")
    })
    output$r_big <- DT::renderDT(small(db$events |> dplyr::arrange(dplyr::desc(n_pairs)) |> utils::head(100) |>
      dplyr::transmute(Datum = date_from, Turnier = event_title, Ort = city, Paare = n_pairs, Wettbewerbe = n_competitions)))
  })
}
