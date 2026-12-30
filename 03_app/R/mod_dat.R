# =============================================================================
# mod_dat.R – DAT (Deutsches Amateur Turnieramt im BDT): eigener Bereich, NICHT in Gesamtzahlen/Elo/Titel
# =============================================================================

DAT_TO_URL <- "https://deutsches-amateur-turnieramt.de/images/3SeiteTurniere/DAT-Turnierordnung_2026_08_27.pdf"
DAT_RES_URL <- "https://deutsches-amateur-turnieramt.de/turniere/turnierergebnisse"
DAT_LEVEL_ORDER <- c("HobbyLeague" = 1, "Rising Star" = 2, "SupaLeague" = 3)
DAT_LEVEL_COL <- c("HobbyLeague" = "#9fc4f0", "Rising Star" = "#3a86dd", "SupaLeague" = "#0d3d7a", "Kür" = "#eb6834",
                   "Jack & Jill" = "#1baf7a", "ohne Startklasse" = "#b5b3ad")

dat_best <- function(x) {
  x <- x[x$level %in% names(DAT_LEVEL_ORDER), ]
  if (!nrow(x)) return(NA_character_)
  o <- DAT_LEVEL_ORDER[x$level]; top <- names(DAT_LEVEL_ORDER)[max(o)]
  r <- x$reihe[x$level == top]; paste0(top, if ("M" %in% r) " M-Reihe" else if (length(r)) paste0(" ", sort(r)[1], "-Reihe") else "")
}
# Kurzinfo für Profile (Person oder Paar)
dat_line <- function(db, person_id = NULL, pair_id = NULL) {
  d <- db$dat_starts
  if (is.null(d)) return(NULL)
  x <- if (!is.null(pair_id)) d[d$pair_id %in% pair_id, ] else d[d$person_1_id %in% person_id | d$person_2_id %in% person_id, ]
  if (!nrow(x)) return(NULL)
  t <- sum(x$win & x$title_event, na.rm = TRUE)
  shiny::div(class = "df-profile-clubs", shiny::icon("circle-info"), " Auch im DAT (separater Verband, nicht eingerechnet): ",
             shiny::tags$b(paste0(nrow(x), if (nrow(x) == 1) " Start" else " Starts")), " ", min(x$year), if (max(x$year) > min(x$year)) paste0("–", max(x$year)) else "",
             " · höchste Startklasse ", dat_best(x), if (t) paste0(" · ", t, " DAT-Meistertitel") else "", " → Reiter „DAT“")
}

mod_dat_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    note(shiny::tags$b("DAT – Deutsches Amateur Turnieramt im BDT e.V."), " Eigener Verband mit eigenem Klassensystem und ohne internationale Anbindung an IDO-WM/EM. ",
         "Die Daten stehen hier getrennt: Sie fließen ", shiny::tags$b("nicht"), " in Gesamtzahlen, Elo, Titel, Hall of Fame oder Karte ein. ",
         "Quelle: ", shiny::tags$a(href = DAT_RES_URL, target = "_blank", "DAT-Turnierergebnisse"), " (2017–2026, Stand 04.10.2026)."),
    bslib::navset_card_underline(
      bslib::nav_panel("Überblick",
        shiny::uiOutput(ns("kpis")),
        bslib::layout_columns(col_widths = c(7, 5),
          bslib::card(full_screen = TRUE, bslib::card_header("Discofox-Starts im DAT je Jahr und Startklasse"), plotly::plotlyOutput(ns("years"), height = "330px")),
          bslib::card(bslib::card_header("Austragungsorte"), plotly::plotlyOutput(ns("cities"), height = "330px"))),
        bslib::card(bslib::card_header("Turniere mit Discofox"), DT::DTOutput(ns("events")))),
      bslib::nav_panel("Klassen & Turnierordnung",
        bslib::layout_columns(col_widths = c(6, 6),
          bslib::card(bslib::card_header("Startklassen, Reihen und Altersklassen (DAT-TO 08/2026, Kap. 8)"), shiny::uiOutput(ns("rules"))),
          bslib::card(bslib::card_header("Vergleich mit der TAF"), DT::DTOutput(ns("compare")),
                      note("Die Systeme lassen sich nicht 1:1 umrechnen – deshalb keine gemeinsame Wertung. ",
                           "Ältere DAT-Ergebnisse (vor 2024) nutzen teils andere Altersklassen-Bezeichnungen (z. B. „H3“, „AK2“)."))),
        bslib::card(bslib::card_header("Beobachtete Klassen in den Ergebnislisten"), DT::DTOutput(ns("observed")))),
      bslib::nav_panel("TAF ↔ DAT",
        note("Tänzerinnen und Tänzer, die in beiden Verbänden starten. Abgleich über dieselben Namensschlüssel wie in der übrigen App (inkl. Namensänderungen)."),
        shiny::uiOutput(ns("both_kpis")),
        bslib::layout_columns(col_widths = c(5, 7),
          bslib::card(bslib::card_header("Doppelstarter je Jahr"), plotly::plotlyOutput(ns("both_year"), height = "320px")),
          bslib::card(bslib::card_header("Höchste Klasse: TAF vs. DAT"), plotly::plotlyOutput(ns("both_cls"), height = "320px"))),
        bslib::card(bslib::card_header("Personen in TAF/IDO und DAT"), DT::DTOutput(ns("both_table")))),
      bslib::nav_panel("DAT-Meister",
        note("Siege in DAT-Meisterschaften. Als DAT-Meistertitel zählt nur die Deutsche DAT-Meisterschaft; Landesmeisterschaften sind getrennt ausgewiesen (wie Gebietsmeister bei der TAF). Titelbezeichnung laut DAT-TO z. B. „Deutscher Meister 2025 DAT SL M-Reihe“."),
        DT::DTOutput(ns("champs"))),
      bslib::nav_panel("Alle Ergebnisse", DT::DTOutput(ns("all")))
    )
  )
}

mod_dat_server <- function(id, db) {
  shiny::moduleServer(id, function(input, output, session) {
    d <- db$dat_starts
    if (is.null(d)) { output$kpis <- shiny::renderUI(note("Keine DAT-Daten in der Datenbank.")); return() }
    persons_d <- dplyr::bind_rows(
      d |> dplyr::transmute(pid = person_1_id, name = person_1, in_taf = in_taf_1, year, level, reihe, win, title_event, event),
      d |> dplyr::transmute(pid = person_2_id, name = person_2, in_taf = in_taf_2, year, level, reihe, win, title_event, event)) |>
      dplyr::filter(!is.na(name), nzchar(name))

    output$kpis <- shiny::renderUI({
      bslib::layout_columns(fill = FALSE, col_widths = c(2, 2, 2, 2, 2, 2),
        kpi("Turniere", dplyr::n_distinct(d$event), paste0(min(d$year), "–", max(d$year))),
        kpi("Wettbewerbe", dplyr::n_distinct(d$source_url), paste0("Ø ", round(mean(d$field_size)), " Paare")),
        kpi("Starts", nrow(d), "Paar × Wettbewerb"),
        kpi("Paare", dplyr::n_distinct(d$pair_id), paste0(dplyr::n_distinct(d$pair_id[d$pair_in_taf]), " auch TAF/IDO")),
        kpi("Personen", dplyr::n_distinct(persons_d$pid), paste0(dplyr::n_distinct(persons_d$pid[persons_d$in_taf]), " auch TAF/IDO")),
        kpi("Meisterschaften", dplyr::n_distinct(d$event[d$title_event]), paste0("Deutsche DAT-Meisterschaften · ", dplyr::n_distinct(d$event[d$regional_title]), " Landesmeisterschaften")))
    })
    output$years <- plotly::renderPlotly({
      x <- d |> dplyr::count(year, level)
      p <- plotly::plot_ly()
      for (l in intersect(names(DAT_LEVEL_COL), unique(x$level))) {
        xl <- x |> dplyr::filter(level == l)
        p <- p |> plotly::add_bars(data = xl, x = ~year, y = ~n, name = l, marker = list(color = DAT_LEVEL_COL[[l]]),
                                   hovertemplate = paste0("%{x} · ", l, ": %{y} Starts<extra></extra>"))
      }
      plotly_base(p, barmode = "stack", bargap = 0.15, xaxis = list(title = "", dtick = 1), yaxis = list(title = "Starts", gridcolor = INK$grid),
                  legend = list(orientation = "h", y = -0.2))
    })
    output$cities <- plotly::renderPlotly({
      x <- d |> dplyr::distinct(event, city) |> dplyr::count(city, sort = TRUE) |> utils::head(12)
      p <- plotly::plot_ly(x, y = ~stats::reorder(city, n), x = ~n, type = "bar", orientation = "h", marker = list(color = PAL[["blue"]]),
                           text = ~n, textposition = "outside", cliponaxis = FALSE, hovertemplate = "%{y}: %{x} Turniere<extra></extra>")
      plotly_base(p, xaxis = list(title = "Turniere", gridcolor = INK$grid), yaxis = list(title = ""), margin = list(l = 140, r = 30))
    })
    output$events <- DT::renderDT({
      d |> dplyr::group_by(Datum = event_date, Turnier = sub(" am .*$", "", event), Ort = city) |>
        dplyr::summarise(Wettbewerbe = dplyr::n_distinct(source_url), Paare = dplyr::n_distinct(pair_id),
                         Klassen = paste(intersect(names(DAT_LEVEL_COL), unique(level)), collapse = ", "),
                         Quelle = sprintf('<a href="%s" target="_blank">Ergebnisse</a>', sub("[^/]+/erg\\.htm$", "index.htm", dplyr::first(source_url))),
                         .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Datum)) |> dt_de(escape = FALSE, pageLength = 10)
    })

    output$rules <- shiny::renderUI(shiny::HTML(paste0(
      "<h6>Startklassen (Leistung)</h6><ul>",
      "<li><b>HobbyLeague (H)</b> – Einstieg; Wertungsrichter können in der Sichtungsrunde in die nächsthöhere Klasse „hochwerten“. ",
      "Nach 10× Platz 1–3 in der M-Reihe wird der Wechsel in die SupaLeague empfohlen.</li>",
      "<li><b>Rising Star (RS)</b> – Zwischenstufe (im Discofox selten ausgeschrieben).</li>",
      "<li><b>SupaLeague (S/SL)</b> – höchste Amateur-Startklasse.</li>",
      "<li>Daneben <b>Kür</b>, <b>Jack &amp; Jill</b> sowie die <b>ProfiLeague</b> (Profis).</li></ul>",
      "<h6>Reihen (Leistungsreihen innerhalb einer Startklasse)</h6><p><b>M-Reihe</b> = Meisterreihe (höchste), danach A-, B-, C-Reihe.</p>",
      "<h6>Altersklassen (älterer Partner, Geburtsjahr zählt)</h6><p>AK 1 bis 15 · AK 2 bis 18 · AK 3 bis 25 · AK 4 bis 35 · AK 5 bis 47 · AK 6 bis 59 · AK 7 ab 60 Jahre. ",
      "Zu kleine Felder dürfen zusammengelegt werden (z. B. „S2-4“, „H6/7“).</p>",
      "<h6>Tänze &amp; Wertung</h6><p>Slow Discofox und Quick Discofox. Vorrunden mit Noten 1/3/5/7, Endrunde mit Platzziffern nach Skating-System. ",
      "Alle Paarkonstellationen erlaubt; freie Kleiderordnung.</p>",
      "<h6>Titel</h6><p>z. B. „Deutscher Meister 20XX DAT SL M-Reihe“, „Landesmeister NRW 20XX SL M-Reihe“.</p>",
      '<p><a href="', DAT_TO_URL, '" target="_blank">DAT-Turnierordnung (PDF, Stand 08/2026)</a></p>')))
    output$compare <- DT::renderDT({
      tibble::tribble(~Aspekt, ~TAF, ~DAT,
        "Leistungsklassen", "C · B · A · S (+ Kür)", "HobbyLeague · Rising Star · SupaLeague (+ Kür, J&J)",
        "Feinere Stufung", "–", "M-, A-, B-Reihe je Startklasse",
        "Altersklassen", "Kinder ≤12 · Jun. 1/2 · Erw. 1 ab 17 · Erw. 2 ab 31 · Senioren ab 50", "AK 1–7: ≤15 · ≤18 · ≤25 · ≤35 · ≤47 · ≤59 · 60+",
        "Tänze", "Discofox (Vor-, Zwischen-, Endrunde)", "Slow + Quick Discofox",
        "Aufstieg", "Punkte + Platzierungen (Reglement F.2)", "Empfehlung nach Platzierungen, Hochwerten in der Sichtung",
        "International", "IDO-WM/EM/World Cup", "keine Anbindung an IDO",
        "Regionale Titel", "Gebietsmeisterschaften N/O/W/S", "Landesmeisterschaften, Westdeutsche DAT-Meisterschaft") |>
        DT::datatable(rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
    })
    output$observed <- DT::renderDT({
      d |> dplyr::group_by(Startklasse = level, Reihe = reihe, Altersklassen = ak) |>
        dplyr::summarise(Starts = dplyr::n(), Jahre = paste0(min(year), "–", max(year)), Beispiel = dplyr::first(comp_sub), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Starts)) |> dt_de(pageLength = 10)
    })

    # erst beim Öffnen des Unterreiters rechnen (spart Startzeit)
    both_r <- shiny::reactive({
    both <- persons_d |> dplyr::filter(in_taf) |> dplyr::group_by(pid) |>
      dplyr::summarise(name = dplyr::first(name), dat_starts = dplyr::n(), dat_von = min(year), dat_bis = max(year),
                       dat_best = dat_best(data.frame(level = level, reihe = reihe)), dat_titles = sum(win & title_event, na.rm = TRUE), .groups = "drop")
    taf_info <- lapply(both$pid, function(p) career_summary(db$starts |> dplyr::filter(person_1_id == p | person_2_id == p)))
    both$taf_starts <- vapply(taf_info, function(z) z$starts %||% NA_integer_, 1L)
    both$taf_years <- vapply(taf_info, function(z) if (is.null(z)) "" else paste0(z$von, "–", z$bis), "")
    both$taf_best <- vapply(taf_info, function(z) z$best %||% NA_character_, "")
    both$taf_titles <- vapply(taf_info, function(z) z$titles %||% 0L, 1L)
    both
    })

    output$both_kpis <- shiny::renderUI({
      both <- both_r()
      bslib::layout_columns(fill = FALSE, col_widths = c(3, 3, 3, 3),
        kpi("Personen in beiden Verbänden", nrow(both), paste0("von ", dplyr::n_distinct(persons_d$pid), " DAT-Personen")),
        kpi("Paare in beiden Verbänden", dplyr::n_distinct(d$pair_id[d$pair_in_taf]), "gleiche Partnerschaft"),
        kpi("davon TAF S-Klasse", sum(both$taf_best %in% "S"), ""),
        kpi("davon DAT SupaLeague", sum(grepl("SupaLeague", both$dat_best)), ""))
    })
    output$both_year <- plotly::renderPlotly({
      x <- persons_d |> dplyr::distinct(year, pid, in_taf) |> dplyr::count(year, in_taf)
      p <- plotly::plot_ly()
      for (k in c(TRUE, FALSE)) {
        xk <- x |> dplyr::filter(in_taf == k)
        p <- p |> plotly::add_bars(data = xk, x = ~year, y = ~n, name = if (k) "auch TAF/IDO" else "nur DAT",
                                   marker = list(color = if (k) PAL[["blue"]] else "#c9dcf5"),
                                   hovertemplate = paste0("%{x}: %{y} Personen<extra>", if (k) "auch TAF/IDO" else "nur DAT", "</extra>"))
      }
      plotly_base(p, barmode = "stack", xaxis = list(title = "", dtick = 1), yaxis = list(title = "Personen", gridcolor = INK$grid),
                  legend = list(orientation = "h", y = -0.2))
    })
    output$both_cls <- plotly::renderPlotly({
      x <- both_r() |> dplyr::mutate(t = dplyr::coalesce(taf_best, "ohne Klasse"), dl = sub(" .*$", "", dplyr::coalesce(dat_best, "ohne Startklasse"))) |>
        dplyr::count(t, dl)
      x$t <- factor(x$t, levels = c("ohne Klasse", "D", "C", "B", "A", "S"))
      p <- plotly::plot_ly()
      for (l in intersect(c("HobbyLeague", "Rising", "SupaLeague", "ohne"), unique(x$dl))) {
        xl <- x |> dplyr::filter(dl == l)
        lab <- c(HobbyLeague = "HobbyLeague", Rising = "Rising Star", SupaLeague = "SupaLeague", ohne = "ohne Startklasse")[[l]]
        p <- p |> plotly::add_bars(data = xl, x = ~t, y = ~n, name = paste("DAT:", lab), marker = list(color = DAT_LEVEL_COL[[lab]]),
                                   hovertemplate = paste0("TAF %{x} · DAT ", lab, ": %{y}<extra></extra>"))
      }
      plotly_base(p, barmode = "stack", xaxis = list(title = "höchste TAF-Klasse"), yaxis = list(title = "Personen", gridcolor = INK$grid),
                  legend = list(orientation = "h", y = -0.25))
    })
    output$both_table <- DT::renderDT({
      both_r() |> dplyr::arrange(dplyr::desc(dat_starts)) |>
        dplyr::transmute(Name = name, `TAF/IDO Jahre` = taf_years, `TAF Starts` = taf_starts, `TAF höchste Klasse` = taf_best,
                         `TAF Meistertitel` = taf_titles, `DAT Jahre` = paste0(dat_von, ifelse(dat_bis > dat_von, paste0("–", dat_bis), "")),
                         `DAT Starts` = dat_starts, `DAT höchste Startklasse` = dat_best, `DAT-Meistertitel` = dat_titles) |>
        dt_de(pageLength = 10)
    })
    output$champs <- DT::renderDT({
      d |> dplyr::filter(title_event | regional_title, win) |> dplyr::arrange(dplyr::desc(event_date)) |>
        dplyr::transmute(Jahr = year, Titel = ifelse(title_event, "Deutscher DAT-Meister", "Landesmeister (DAT)"), Meisterschaft = sub(" am .*$", "", event), Wettbewerb = comp_sub, Startklasse = level, Reihe = reihe,
                         Sieger = pair_label, Feld = field_size, `auch TAF/IDO` = ifelse(in_taf_1 | in_taf_2, "ja", "")) |>
        dt_de(pageLength = 10)
    })
    output$all <- DT::renderDT({
      d |> dplyr::arrange(dplyr::desc(event_date), comp, place) |>
        dplyr::transmute(Datum = event_date, Turnier = sub(" am .*$", "", event), Ort = city, Wettbewerb = comp_sub, Startklasse = level,
                         Reihe = reihe, AK = ak, Platz = place, Feld = field_size, Paar = pair_label, Institution = institution,
                         `auch TAF/IDO` = ifelse(in_taf_1 | in_taf_2, "ja", ""),
                         Quelle = sprintf('<a href="%s" target="_blank">Liste</a>', source_url)) |>
        dt_de(escape = FALSE, pageLength = 10)
    })
  })
}
