# =============================================================================
# mod_data.R – Übersicht, Daten & Quellen (Abdeckung, Quellen, Methodik)
# =============================================================================

mod_overview_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "df-hero",
      shiny::h2("Discofox Analytics"),
      shiny::p(class = "df-hero-sub", "Die Ergebnisdatenbank des Discofox-Turniersports – national (TAF) und international (IDO), von 1998 bis heute."),
      shiny::p("Grundlage sind die Ergebnisse des ", shiny::tags$b("TAF-Turniersystems"), " (Deutschland, seit 1998), ergänzt um die internationalen ",
               shiny::tags$b("IDO-Meisterschaften"), ". Jede Platzierung stammt aus einer veröffentlichten Ergebnisliste. Der ", shiny::tags$b("DAT"),
               " ist ein eigener Verband und wird nur im Reiter „DAT“ gezeigt.")),
    shiny::uiOutput(ns("kpis")),
    # Reihe 1 – was gerade passiert: Turniere, Aufstiege, Pausen
    bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, md = c(12, 6, 6), xl = c(5, 4, 3)),
      bslib::card(bslib::card_header(shiny::span(shiny::icon("calendar-days"), " Turniere – demnächst & zuletzt")), shiny::uiOutput(ns("recent")),
                  note("Blau = alle kommenden TAF-Discofox-Turniere laut TAF-Turnierkalender (kräftig = das nächste), darunter die 5 zuletzt erfassten Turniere.")),
      bslib::card(bslib::card_header(shiny::span(shiny::icon("arrow-up"), " Aufstiege – wer kommt als Nächstes?")), shiny::uiOutput(ns("aufstieg"))),
      bslib::card(bslib::card_header(shiny::span(shiny::icon("hourglass-half"), " Pause – wer fällt aus dem System?")), shiny::uiOutput(ns("sichtung")))),
    # Reihe 2 – die Besten: Meister und Elo
    bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, md = 6, xl = 4),
      bslib::card(bslib::card_header(shiny::span(shiny::icon("trophy", class = "df-gold"), " Deutsche Meisterschaft – Podest")), shiny::uiOutput(ns("champs"))),
      bslib::card(bslib::card_header(shiny::span(shiny::icon("medal", class = "df-gold"), " IDO-Weltmeisterschaft – Podest")), shiny::uiOutput(ns("wm"))),
      bslib::card(bslib::card_header(shiny::span(shiny::icon("chart-line"), " Elo-Rangliste: Top 10 aktive Paare")), shiny::uiOutput(ns("elo_top")),
                  shiny::div(class = "small text-muted mt-1", "Stärkezahl wie im Schach: Wer stärkere Paare hinter sich lässt, gewinnt viel, wer gegen schwächere verliert, verliert viel. ",
                             "Aktiv = Start in den letzten 24 Monaten, mind. 5 gewertete Turniere; ± = Veränderung gegenüber vor 12 Monaten."),
                  shiny::tags$details(class = "df-more", shiny::tags$summary("Mehr dazu: So funktioniert Elo"), elo_explainer())))
  )
}

mod_overview_server <- function(id, db, parent_session = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    s <- db$starts
    elo_top <- local({
      e <- db$elo
      ref <- max(e$event_date, na.rm = TRUE) - 365
      past <- e |> dplyr::filter(event_date <= ref) |> dplyr::arrange(event_date) |>
        dplyr::group_by(pair_id) |> dplyr::summarise(elo_ago = dplyr::last(elo_after), .groups = "drop")
      nn <- e |> dplyr::count(pair_id, name = "n_elo")
      db$pairs |> dplyr::filter(grepl("^PAIR_", pair_id), dplyr::coalesce(active, FALSE), !is.na(elo_current)) |>
        dplyr::left_join(nn, by = "pair_id") |> dplyr::filter(n_elo >= 5) |>
        dplyr::left_join(past, by = "pair_id") |>
        dplyr::arrange(dplyr::desc(elo_current)) |> utils::head(10) |>
        dplyr::mutate(rank = dplyr::row_number())
    })
    fmt <- function(x) format(x, big.mark = ".", decimal.mark = ",")
    sys_stats <- function(fed) {
      x <- s[s$federation %in% fed, ]
      pid <- unique(x$pair_id[grepl("^PAIR_", x$pair_id)])
      list(starts = nrow(x), turniere = dplyr::n_distinct(x$event_id), paare = length(pid),
           aktiv = sum(db$pairs$pair_id %in% pid & dplyr::coalesce(db$pairs$active, FALSE)),
           personen = dplyr::n_distinct(stats::na.omit(c(x$person_1_id, x$person_2_id))),
           jahre = paste0(min(x$year, na.rm = TRUE), "–", max(x$year, na.rm = TRUE)),
           nationen = dplyr::n_distinct(x$nation, na.rm = TRUE))
    }
    sys_tile <- function(titel, unter, farbe, werte) {
      shiny::div(class = "df-kpi df-sys", style = paste0("border-top: 4px solid ", farbe, ";"),
        shiny::div(class = "df-kpi-label", titel), shiny::div(class = "df-kpi-sub", unter),
        shiny::div(class = "df-sys-grid", lapply(names(werte), function(k)
          shiny::div(shiny::div(class = "df-sys-val", werte[[k]]), shiny::div(class = "df-sys-lab", k)))))
    }
    output$kpis <- shiny::renderUI({
      t <- sys_stats("TAF"); i <- sys_stats("IDO"); o <- sys_stats("offen/andere")
      bslib::layout_columns(fill = FALSE, col_widths = c(5, 4, 3),
        sys_tile("TAF – Deutschland", paste0("nationales Turniersystem · ", t$jahre), SYS_COL[["TAF"]],
                 list(Starts = fmt(t$starts), Turniere = fmt(t$turniere), Paare = fmt(t$paare), `aktive Paare` = fmt(t$aktiv), Personen = fmt(t$personen))),
        sys_tile("IDO – international", paste0("WM, EM, World Cups · ", i$jahre), SYS_COL[["IDO"]],
                 list(Starts = fmt(i$starts), Turniere = fmt(i$turniere), Paare = fmt(i$paare), Nationen = fmt(i$nationen))),
        sys_tile("Datenbank", paste0("Stand ", format(as.Date(db$built_at), "%d.%m.%Y"), " · App v", APP_VERSION), INK$axis,
                 list(`Personen gesamt` = fmt(nrow(db$persons)), `Spaßturniere ohne Verband` = fmt(o$turniere))))
    })
    output$recent <- shiny::renderUI({
      heute <- Sys.Date()
      kommend <- if (NROW(db$termine)) db$termine |> dplyr::filter(date >= heute) |> dplyr::arrange(date) |>
        dplyr::left_join(if (NROW(db$meldungen)) dplyr::count(db$meldungen, competitionId, name = "n_meld") else
                           tibble::tibble(competitionId = character(), n_meld = integer()), by = "competitionId") |>
        dplyr::transmute(Datum = format(date, "%d.%m.%Y"), Turnier = event_title, Ort = city,
                         Paare = paste0(ifelse(!is.na(n_meld), paste0(n_meld, " Meldungen · "), ""),
                                        ifelse(date == heute, "heute", paste0("in ", as.integer(date - heute), " Tagen")),
                                        ifelse(grepl("Reserv", status), " · reserviert", "")),
                         typ = c("next", rep("future", dplyr::n() - 1))[seq_len(dplyr::n())]) else NULL
      # Paare = alle Paare des Turniers (Startklassen, Kür, Sichtung …); Formationen und Jack & Jill gesondert
      teil <- db$starts |> dplyr::group_by(event_id) |>
        dplyr::summarise(paare = dplyr::n_distinct(pair_id[!start_type %in% c("Formation", "Jack & Jill")]),
                         form = sum(start_type == "Formation"), jj = sum(start_type == "Jack & Jill"), .groups = "drop")
      zuletzt <- db$events |> dplyr::arrange(dplyr::desc(date_from)) |> utils::head(if (is.null(kommend)) 12 else 5) |>
        dplyr::left_join(teil, by = "event_id") |>
        dplyr::transmute(Datum = format(date_from, "%d.%m.%Y"), Turnier = event_title, Ort = city,
                         Paare = paste0(dplyr::coalesce(paare, 0L), " Paare",
                                        ifelse(dplyr::coalesce(form, 0L) > 0, paste0(" · ", form, " Formationen"), ""),
                                        ifelse(dplyr::coalesce(jj, 0L) > 0, paste0(" · ", jj, " Jack & Jill"), "")),
                         typ = "past")
      x <- dplyr::bind_rows(if (!is.null(kommend)) kommend[rev(seq_len(nrow(kommend))), ] else NULL, zuletzt)   # Zeitstrahl: fernste oben, nächstes direkt über den letzten Ergebnissen
      if (!is.null(kommend) && nrow(kommend)) x$typ[nrow(kommend)] <- paste(x$typ[nrow(kommend)], "sep")
      # schlichte HTML-Tabelle statt DT: lädt sofort und läuft auch in Shinylive (Browser-Version)
      cls <- trimws(paste(ifelse(grepl("future", x$typ), "df-row-future", ""), ifelse(grepl("next", x$typ), "df-row-next", ""),
                          ifelse(grepl("sep", x$typ), "df-row-sep", "")))
      html_table(x[, c("Datum", "Turnier", "Ort", "Paare")], header = c("Datum", "Turnier", "Ort", "Teilnehmer"), row_class = cls, wrap = "Turnier", wrap_min = "12rem")
    })
    output$aufstieg <- shiny::renderUI({
      a <- db$aufstieg
      if (!NROW(a)) return(shiny::p(class = "df-muted", "Keine Ranglistendaten."))
      kurz <- function(ag, k) paste0(c("Adult 1" = "Erw.", "Adult 2" = "Erw. 2", "Adult 3" = "Erw. 3")[ag], " ", k)
      auf <- a |> dplyr::filter(status != "offen", aktiv %in% TRUE)
      offen <- a |> dplyr::filter(status == "offen", aktiv) |> dplyr::arrange(dplyr::desc(fortschritt))
      bald <- utils::head(offen, 10)
      stand <- format(max(a$stand, na.rm = TRUE), "%d.%m.%Y")
      tab <- data.frame(Paar = bald$paar, Klasse = paste0(kurz(bald$age_group, bald$klasse), " → ", bald$nach_klasse),
                        Stand = paste0(round(100 * bald$fortschritt), " %"), `Es fehlen` = sub(" \\(oder .*\\)$", "", bald$fehlt), check.names = FALSE)
      links <- lapply(seq_len(nrow(bald)), function(i) if (!is.na(bald$pair_id[i])) pair_link(bald$pair_id[i], bald$paar[i]) else bald$paar[i])
      shiny::tagList(
        if (nrow(auf)) shiny::tags$details(class = "df-more mt-0 mb-2",
          shiny::tags$summary(shiny::icon("circle-check", class = "text-success"), " ",
                              paste0(nrow(auf), " Aufstieg", if (nrow(auf) > 1) "e", " seit der letzten Rangliste")),
          shiny::tags$ul(class = "small mb-0", lapply(seq_len(nrow(auf)), function(i)
            shiny::tags$li(auf$paar[i], shiny::span(class = "text-muted", paste0(" · ", kurz(auf$age_group[i], auf$klasse[i]), " → ", auf$nach_klasse[i])))))),
        shiny::div(class = "small text-muted mb-1", paste0("Die 10 Paare, die dem Aufstieg am nächsten sind (von ", nrow(offen), " aktiven Paaren mit offenem Aufstieg):")),
        html_table(tab, cells = list(Paar = links), wrap = c("Paar", "Es fehlen")),
        shiny::tags$details(class = "df-more", shiny::tags$summary("Wie wird gerechnet?"),
          note("Regel (Reglement F.2.8.15): ", shiny::tags$b("5 Platzierungen + 150 Punkte"), " oder ", shiny::tags$b("400 Punkte"),
               ". Platzierung = Finalteilnahme mit mindestens der Hälfte des Feldes geschlagen. Punkte zählen ab Eintritt in die Klasse über die Jahre; ",
               "der DM-Sieg unterhalb S ist ein Direktaufstieg. Grundlage: offizielle TAF-Ranglisten (Stand ", stand, ") plus alle danach erfassten Ergebnisse – ",
               shiny::tags$b("eine Hochrechnung, nicht amtlich."))))
    })
    output$sichtung <- shiny::renderUI({
      z <- sichtung_liste(db)
      kurz <- function(ag, k) paste0(c("Adult 1" = "Erw.", "Adult 2" = "Erw. 2", "Adult 3" = "Erw. 3")[ag] %|na|% "", " ", k)
      liste <- function(d) {
        if (!nrow(d)) return(shiny::div(class = "small text-muted", "– keine –"))
        tab <- data.frame(Paar = d$pair_label, Klasse = trimws(kurz(d$age_group, d$perf_class)), `zuletzt` = format(d$last, "%m/%Y"), check.names = FALSE)
        links <- lapply(seq_len(nrow(d)), function(i) shiny::tagList(pair_link(d$pair_id[i], d$pair_label[i]),
                                                                       if (isTRUE(d$gemeldet[i])) shiny::span(class = "df-chip", title = "für ein kommendes Turnier gemeldet", "gemeldet")))
        html_table(tab, cells = list(Paar = links), wrap = "Paar")
      }
      shiny::tagList(
        shiny::div(class = "small text-muted mb-1", "Wer zwei volle Saisons (Kalenderjahre) kein TAF-Turnier tanzt, verliert Startklasse und Punkte und muss neu in die Sichtung (Reglement F.2.8.10)."),
        such_bereich(
          shiny::h6(class = "mt-2 mb-1", paste0("Müssen ", z$saison, " tanzen (zuletzt ", z$saison - 2, ") · ", nrow(z$gefahr), " Paare")),
          scroll_box(liste(z$gefahr)),
          shiny::h6(class = "mt-3 mb-1", paste0("Abschied von der Fläche – zuletzt ", z$saison - 3, " getanzt · ", nrow(z$raus), " Paare")),
          shiny::div(class = "small text-muted mb-1", paste0("Seit 1.1.", z$saison, " ohne Startklasse. Danke fürs Tanzen!")),
          scroll_box(liste(z$raus))),
        shiny::div(class = "small text-muted mt-1", "Nur Paare in Leistungsklassen, die nicht mit neuem Partner weitertanzen. Hochrechnung aus den Ergebnislisten, nicht amtlich."))
    })
    # Klickbarer Paarname -> Paaranalyse
    pair_link <- function(pid, label) {
      if (is.na(pid)) return(shiny::span(label))
      shiny::tags$a(href = "#", class = "df-pairlink", title = "Paaranalyse öffnen",
                    onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;", session$ns("goto_pair"), pid), label)
    }
    medal <- function(pl) shiny::icon("medal",
                                     class = c("df-gold", "df-silver", "df-bronze")[pmin(pl, 3)], title = paste0(pl, ". Platz"))
    output$champs <- shiny::renderUI({
      # je Titel (S-Klasse je Altersgruppe, Kür, Formation) die jeweils letzte DM, Plätze 1–3
      x <- s |> dplyr::filter(federation == "TAF", event_code == "DM", !grepl("team_membership", record_origin),
                              perf_class %in% c("S", "Kür", "Formation"), place_num <= 3) |>
        dplyr::group_by(perf_class) |> dplyr::filter(event_date == max(event_date)) |> dplyr::ungroup() |>
        dplyr::mutate(titel = ifelse(perf_class == "S", paste("S-Klasse", age_group), paste("DM", perf_class)),
                      ord = match(perf_class, c("S", "Kür", "Formation")),
                      label = ifelse(start_type == "Formation", sub("\\s*/\\s*\\d+$", "", pair_label), pair_label)) |>
        dplyr::arrange(ord, age_order, place_num) |> dplyr::distinct(titel, place_num, label, .keep_all = TRUE)
      if (!nrow(x)) return(shiny::p(class = "df-muted", "Keine DM-Ergebnisse."))
      grp <- split(x, factor(x$titel, levels = unique(x$titel)))
      shiny::tagList(
        shiny::div(class = "df-muted small mb-2", "Letzte Deutsche Meisterschaft je Titel · Paarname anklicken → Paaranalyse"),
        lapply(names(grp), function(g) { d <- grp[[g]]
          shiny::div(class = "df-honours-grp",
            shiny::div(class = "df-honours-cat", g, shiny::span(class = "df-honours-date", paste0(" · ", fmt_date(d$event_date[1]), if (!is.na(d$field_size[1])) paste0(", ", d$field_size[1], " ",
                                                                                                  if (d$start_type[1] == "Formation") "Teams" else "Paare") else ""))),
            shiny::tags$ul(class = "df-honours", lapply(seq_len(nrow(d)), function(i)
              shiny::tags$li(medal(d$place_num[i]),
                             if (grepl("^PAIR_", d$pair_id[i])) pair_link(d$pair_id[i], d$label[i]) else shiny::span(d$label[i])))))
        }))
    })
    output$elo_top <- shiny::renderUI({
      x <- elo_top |> dplyr::transmute(`#` = rank, Paar = pair_label, Elo = round(elo_current),
                                       `±` = ifelse(is.na(elo_ago), "neu", { d <- as.integer(round(elo_current - elo_ago)); ifelse(d == 0, "0", sprintf("%+d", d)) }))
      links <- lapply(seq_len(nrow(elo_top)), function(i) pair_link(elo_top$pair_id[i], elo_top$pair_label[i]))
      shiny::tagList(
        html_table(x, cells = list(Paar = links), align = c("right", "left", "right", "right")),
        shiny::div(class = "small text-muted", paste("Stand", fmt_date(max(db$elo$event_date, na.rm = TRUE)))))
    })
    output$wm <- shiny::renderUI({
      last <- max(s$event_date[s$event_code == "WM" & s$federation == "IDO"], na.rm = TRUE)
      x <- s |> dplyr::filter(federation == "IDO", event_code == "WM", event_date == last, place_num <= 3, start_type == "Paar") |>
        dplyr::arrange(age_order, place_num)
      ev <- x$event_label[1] %||% "WM"; ort <- x$city[1]
      grp <- split(x, factor(x$age_group_raw, levels = unique(x$age_group_raw)))
      shiny::tagList(
        shiny::div(class = "df-muted small mb-2", paste0("WM vom ", fmt_date(last), if (!is.na(ort)) paste0(" in ", ort), " · deutsche Paare fett")),
        lapply(names(grp), function(g) shiny::div(class = "df-honours-grp",
          shiny::div(class = "df-honours-cat", g),
          shiny::tags$ul(class = "df-honours", lapply(seq_len(nrow(grp[[g]])), function(i) { r <- grp[[g]][i, ]
            shiny::tags$li(medal(r$place_num),
              if (r$nation %in% c("Germany", "GER")) shiny::tags$b(pair_link(r$pair_id, r$pair_label)) else pair_link(r$pair_id, r$pair_label),
              shiny::span(class = "df-muted small", paste0(" · ", r$nation)))})))))
    })
    shiny::observeEvent(input$goto_pair, {
      if (!is.null(parent_session)) {
        shiny::updateSelectizeInput(parent_session, "pair-pair", choices = db$pair_choices, selected = input$goto_pair, server = TRUE)
        bslib::nav_select("nav", "Paare", session = parent_session)
      }
    })
  })
}

# ---- Daten & Quellen -------------------------------------------------------------
SOURCES <- tibble::tribble(
  ~Quelle, ~Zeitraum, ~Inhalt, ~Qualität, ~Link,
  "TAF-Ergebnisdatenbank (taf.k5v.de)", "2008–heute", "Offizielle Platzierungen je Wettbewerb inkl. Runde, Verein, Halle, Ausrichter", "A – offiziell",
    "https://taf.k5v.de/ceis/webShowCompetitionResultsListTaf.do?mandant=3&selYear=2025",
  "IDO Results Archive", "2007–heute", "WM/EM/World Cup Discofox (\"Disco Hustle/Fox/Swing\"): Platz, Paar, Nation, Altersgruppe", "A – offiziell",
    "https://www.ido-dance.com/calendar/results/archive/",
  "discofox.de Ergebnisarchiv", "1999–2006", "Historische Ergebnislisten (DM/NDM/WDM/SDM TAF, IDO EM 2001, WM 2005, offene Turniere)", "B – Archiv",
    "https://www.discofox.de/results/index.html",
  "TAF-Ergebnisdatenbank alt (jkbserv.de, Webarchiv)", "2003–2004", "Erste Online-Ergebnisdatenbank der TAF: DM, DC, NDM, SDM, WDM und Regionalturniere 2004 (Platz, Paar, Verein)", "A – offiziell",
    "https://web.archive.org/web/2007/http://jkbserv.de/taf/ergebnisse.taf",
  "discofox-turnierinfo.de (Webarchiv)", "2001–2017", "„Inoffizielle Ergebnislisten“ der Discofox-Infoseite: Meisterschaften, DC, GM, Regional- und Spaßturniere mit Punkten, Verein, Region, DM-Quali; Turnierpersonal", "B – Archiv",
    "https://web.archive.org/web/2019/http://www.discofox-turnierinfo.de/",
  "discofox-turnierinfo.de Jahreslisten (Webarchiv)", "1998–2000", "Je Jahr eine Tabelle aller Paare mit Platz bei NDM, SDM, WDM, DC und DM (Klassen Rising Star, Hauptklasse, Starklasse); Liste 2000 ohne DM 2000; Termine teils nur als Monat bekannt", "B – Archiv",
    "https://web.archive.org/web/2003/http://www.discofox-turnierinfo.de/Ergebnisse+Rangliste/Ergebnisse/DF-1999.pdf",
  "TAF-Ranglisten (Platz aus Punkten berechnet)", "2002–2015", "Offizielle Jahresranglisten nennen je Paar die Punkte jedes Turniers. Die Punkte folgen aus Platz und Zahl der Paare. Geht die Rechnung für eine Klasse auf, steht die Reihenfolge fest – sonst wird die Klasse nicht verwendet. Gegenprobe an bekannten Ergebnissen 2004–2019: 6.418 Plätze verglichen, 98 % gleich, 99,7 % höchstens einen Platz daneben. Die Listen nennen meist nur Nachnamen; übernommen werden Paare, die eindeutig zuzuordnen sind. So sind 43 Turniere dazugekommen, u. a. die DM 2005 und 2006 und fast alle Gebietsmeisterschaften 2005–2007.", "B – abgeleitet aus offiziellen Ranglisten",
    "https://web.archive.org/web/2019/http://www.discofox-turnierinfo.de/Ergebnisse+Rangliste/Rangliste/",
  "TAF Jahresranglisten (PDF)", "2022–2026", "Ranglistenpunkte je Turnier (Abgleich und Ergänzung)", "A – offiziell (Punkte)",
    "https://taf-germany.de/turniere/turnier-kalender/discofox-turnierinfo/",
  "TAF-Reglement 2026 / Altersklassen 2026", "2026", "Startklassen C/B/A/S + Kür, Altersklassen, Punkte- und Aufstiegsregeln (F.2)", "A – offiziell",
    "https://taf-germany.de/offizielles/taf-regeln/",
  "TAF-Wertungsrichterliste Discofox", "2026", "Vornamen, Rollen und Lizenzen der Wertungsrichter", "A – offiziell",
    "https://taf-germany.de/turniere/taf-wertungsrichter/taf-wertungsrichter-discofox/index.html",
  "Verbandszeitschriften und Turniervideos", "2008–2019", "Meisterschaften, deren Ergebnisseite fehlt: DM Formationen 2008, 2009 und 2011, DM Kür 2010, 2011 und 2019 (Tanz mit uns, swing & step, Videotitel von Malko Ling)", "B – Einzelbelege",
    "https://www.tanzsport.de/files/tanzsport/tanzspiegel/gebietsteile/2011/2011_09_west.pdf"
)

mod_data_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::navset_card_underline(
    bslib::nav_panel("Abdeckung",
      note("Fehlende Zeilen heißen ", shiny::tags$b("nicht beobachtet"), ", nicht „nicht gestartet“. Lücken sind hier dokumentiert."),
      bslib::card(full_screen = TRUE, class = "mb-2",
                  bslib::card_header(class = "d-flex justify-content-between align-items-center flex-wrap gap-2", "Erfasste Starts je Jahr",
                    shiny::radioButtons(ns("years_sys"), NULL, inline = TRUE, selected = "beide",
                                        choices = c("TAF & IDO nebeneinander" = "beide", "nur TAF (national)" = "TAF", "nur IDO (international)" = "IDO"))),
                  plotlyOutput(ns("years"), height = "330px"),
                  note(shiny::tags$b("Blau = nationales System (TAF)"), ", ", shiny::tags$b("Orange = internationales System (IDO)"),
                       "; die Helligkeit zeigt die Quelle (dunkel = offizielle Datenbank, heller = Archiv). Jeder Start ist nur einmal gezählt – ",
                       "die Quellen ergänzen sich, sie überschneiden sich nicht. ", shiny::tags$b("Grau schraffiert"), " = Spaßturniere ohne Verband: ",
                       "kein TAF-Turnier, zählen in keiner Kachel und keiner Rangliste mit und sind nur der Vollständigkeit halber auf dem TAF-Balken abgetragen."),
                  shiny::tags$details(class = "small df-muted", shiny::tags$summary("Welche Quelle deckt welche Jahre ab?"),
                    shiny::tags$b("TAF-Datenbank"), " = taf.k5v.de, ab 2007 · ", shiny::tags$b("alte TAF-Datenbank"), " = jkbserv.de, 2004 · ",
                    shiny::tags$b("discofox-turnierinfo.de"), " = Ergebnislisten 2001–2017 und Jahreslisten 1998–2000 (Webarchiv) · ",
                    shiny::tags$b("discofox.de"), " = Archiv von Walter Schmidt 2000–2006 · ", shiny::tags$b("aus Ranglisten berechnet"), " = Platz aus den Punkten der offiziellen TAF-Ranglisten 2002–2015 · ",
                    shiny::tags$b("IDO-Archiv"), " = ido-dance.com ab 2007 · ", shiny::tags$b("Turnierbüro"), " = come2dance.at, Seefeld 2005/2006. ",
                    "Vor 1998 (erste DM 1993 Limburg, erste IDO-WM 1992 Basel) sind nur die Ereignisse belegt – siehe Reiter „Geschichte“.")),
      bslib::layout_columns(col_widths = c(7, 5),
        bslib::card(full_screen = TRUE, bslib::card_header("Starts je Jahr × Quelle"), plotlyOutput(ns("heat"), height = "360px")),
        bslib::card(bslib::card_header("Bekannte Lücken"), shiny::uiOutput(ns("gaps_txt")), DTOutput(ns("gaps"))))),
    bslib::nav_panel("Quellen", DTOutput(ns("sources"))),
    bslib::nav_panel("Archiv: Wertungsgerichte 2000–2006",
      note(shiny::tags$b("Historisch / anekdotisch: "), "Wertungsgerichte, die das discofox.de-Archiv 2000–2006 mit vollem Namen veröffentlicht hat – ",
           "nicht identisch mit der heutigen TAF-Liste und nur für einzelne Turniere überliefert. Spalte „Verband“: TAF-Meisterschaften (NDM 2000, WDM 2001, DM 2002), ",
           "IDO (EM 2001, WM 2005) und offene Turniere (z. B. JUST FOR FUN, Bodensee Cup). Aktuelle TAF-Ergebnislisten (taf.k5v.de) nennen keine Wertungsrichter."),
      bslib::layout_columns(col_widths = c(5, 7),
        DTOutput(ns("hist_people")),
        DTOutput(ns("hist_table")))),
    bslib::nav_panel("Methodik",
      shiny::HTML(paste0(
        "<h5>Was ist ein „Start“?</h5><p>Ein Start ist ein Paar in einem Wettbewerb (Turnier × Altersgruppe × Startklasse bzw. Kür/Formation). ",
        "Tanzt ein Paar am selben Tag in zwei Altersgruppen (z. B. Erwachsene S und Erwachsene 2 S), sind das zwei Starts – so wie in den offiziellen Ergebnislisten. ",
        "Ebenso ein <b>Hochstart</b> in zwei verschiedenen Feldern. Steht dagegen <i>dasselbe</i> Feld in der TAF-Datenbank doppelt unter zwei Klassen ",
        "(gleiche Paare, gleiche Plätze, z. B. DM 2009), zählt es nur einmal – in der Klasse, in der die Paare tatsächlich tanzen. ",
        "Die DM-Kür (in der Quelle oft als „Paare · Frei“ geführt) ist ein Sonderwettbewerb ohne Startklasse und ohne Ranglistenpunkte.</p>",
        "<h5>Paare und Personen</h5><p>Ein Paar bleibt ein Paar, auch wenn jemand heiratet und den Namen ändert – die gemeinsame Geschichte wird zusammengeführt. ",
        "Im Reiter „Personen“ lässt sich zusätzlich die Karriere einer einzelnen Person über alle Partner hinweg verfolgen.</p>",
        "<h5>Aktiv</h5><p>Ein Paar oder eine Person gilt als <b>aktiv</b>, wenn es in den letzten 24 Monaten vor dem jüngsten erfassten Turnier mindestens einmal gestartet ist ",
        "(angelehnt an die Ranglisten; nach längerer Pause wird in der TAF neu gesichtet).</p>",
        "<h5>Titel</h5><p><b>Meistertitel</b> = Deutscher Meister (S-Klasse, Kür, Formation) sowie IDO-Welt- und Europameister. ",
        "<b>Gebietsmeistertitel</b> (Nord/Ost/West/Süd nach Reglement B.11) werden getrennt gezählt. Siege im Deutschland Cup oder bei den German Masters ",
        "sind normale Siege; Siege in C/B/A bei Meisterschaften heißen Klassensiege.</p>",
        "<h5>Leistungsindex</h5><p>Anteil der geschlagenen Paare: 100 % = Sieg, 0 % = letzter Platz. Macht Turniere unterschiedlicher Größe vergleichbar.</p>",
        "<h5>Elo-Zahl</h5><p>Stärkezahl wie im Schach: Start bei 1500, jedes Turnier verschiebt sie um höchstens 32 Punkte – abhängig davon, wen man geschlagen hat. ",
        "Ausführliche Erklärung im Reiter „Paare“.</p>",
        "<h5>Heimatgebiet</h5><p>Bundesland des Vereins (bzw. das Gebiet der am häufigsten besuchten Gebietsmeisterschaft), zugeordnet zu den TAF-Gebieten Nord, Ost, West, Süd (Reglement B.9.1).</p>",
        "<h5>Wettbewerbsebenen</h5><p>Leistungsklassen zählen überall; Hobby-/Breitensport und Jack & Jill (zugeloste Partner) fließen nicht in Elo, Titel und Rekorde ein.</p>",
        "<h5>Schreibweisen</h5><p>Discofox, Disco Fox, DiscoFox, Hustle, Discoswing, Swing-Fox, Rockfox sowie IDO „Disco Hustle/Fox/Swing“ werden als eine Disziplin behandelt (TAF-Reglement F.2). ",
        "Vereinsnamen werden vereinheitlicht (z. B. „Frankfurt Oder“ = „Frankfurt (Oder)“).</p>"))),
    bslib::nav_panel("Klassen & Reglement",
      shiny::HTML(paste0(
        "<h5>TAF Discofox (Reglement Stand 02.03.2026, Kap. F.2)</h5><ul>",
        "<li>Startklassen C, B, A, S sowie Kür; Formationen und Jack & Jill altersübergreifend</li>",
        "<li>Altersklassen 2026: Kinder ≤ 12 · Junioren 1 (13–14) · Junioren 2 (15–16) · Erwachsene 1 ab 17 · Erwachsene 2 ab 31 · Senioren ab 50</li>",
        "<li>Turnierformen: DM (Qualifikation) · Deutschland Cup · German Masters · Gebietsmeisterschaften · Regionale Turniere</li>",
        "<li>Aufstiegspunkte: Gebietsmeisterschaft/DC/GM/DM 2 Punkte je geschlagenem Paar (max. 50), regional 1 Punkt (max. 25); Mindestpunkte 20/18/…/2 bzw. 10/9/…/1</li>",
        "<li>Aufstieg: 5 Platzierungen + 150 Punkte oder 400 Punkte; DM-Sieger unterhalb S steigt direkt auf</li>",
        "<li>Doppelstart Erwachsene S + Erwachsene 2/3: nur in den jeweiligen S-Klassen</li></ul>",
        "<p>Historische Bezeichnungen: Hauptgruppe (HGR) = Erwachsene; HGR II = Erwachsene 2; „Senioren [DiscoFox]“ 2008–2013 = Vorläufer von Hauptgruppe 2.</p>")))
  )
}

mod_data_server <- function(id, db) {
  shiny::moduleServer(id, function(input, output, session) {
    s <- db$starts
    public <- judges_public(db$judges)
    output$hist_people <- renderDT({
      db$judges_hist |> dplyr::group_by(Name = name) |>
        dplyr::summarise(Einsätze = dplyr::n(), `davon TAF` = sum(verband == "TAF"), Jahre = paste(sort(unique(jahr)), collapse = ", "),
                         `heute TAF-WR` = ifelse(any(name %in% db$judges$voller_name), "ja", ""),
                         `selbst getanzt` = ifelse(any(!is.na(person_id)), "ja", ""), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(Einsätze)) |>
        (\(x) if (public) dplyr::select(x, -`heute TAF-WR`, -`selbst getanzt`) else x)() |>
        datatable(rownames = FALSE, options = list(dom = "ftp", pageLength = 10, scrollX = TRUE, language = DT_DE))
    })
    output$hist_table <- renderDT({
      db$judges_hist |> dplyr::group_by(Jahr = jahr, Turnier = turnier, Verband = verband, source = quelle_url) |>
        dplyr::summarise(Wertungsgericht = paste(name, collapse = ", "), .groups = "drop") |>
        dplyr::mutate(Quelle = sprintf('<a href="%s" target="_blank">Ergebnisliste</a>', source)) |>
        dplyr::select(Jahr, Turnier, Verband, Wertungsgericht, Quelle) |>
        datatable(rownames = FALSE, escape = FALSE, options = list(dom = "tp", pageLength = 10, scrollX = TRUE, language = DT_DE))
    })
    output$years <- renderPlotly({
      x <- s |> dplyr::mutate(sys = dplyr::case_when(federation == "IDO" ~ "IDO", TRUE ~ "TAF"),
                              quelle = src_short(source_system, federation)) |>
        dplyr::count(year, sys, quelle)
      wahl <- input$years_sys %||% "beide"
      offen <- "Spaßturniere ohne Verband"
      if (wahl != "beide") x <- x[x$sys == wahl & x$quelle != offen, ]
      shiny::validate(shiny::need(nrow(x) > 0, "Keine Daten."))
      ord <- intersect(names(SRC_COL), unique(x$quelle))
      x <- x |> dplyr::mutate(quelle = factor(quelle, levels = ord)) |> dplyr::arrange(year, sys, quelle) |>
        dplyr::group_by(year, sys) |> dplyr::mutate(base = cumsum(n) - n, gesamt = sum(n)) |> dplyr::ungroup()
      p <- plot_ly()
      for (q in ord) {
        xi <- x[x$quelle == q, ]
        grp <- if (q == offen) "offen" else xi$sys[1]
        mk <- list(color = SRC_COL[[q]], line = list(color = INK$surface, width = 1))
        if (q == offen) mk$pattern <- list(shape = "/", bgcolor = "#efeee8", fgcolor = "#8f8e86", size = 6, solidity = 0.35)
        p <- p |> add_bars(data = xi, x = ~year, y = ~n, base = ~base, name = q, offsetgroup = xi$sys[1],
                                   legendgroup = grp, legendgrouptitle = list(text = c(TAF = "National (TAF)", IDO = "International (IDO)", offen = "Außerhalb der Verbände")[[grp]]),
                                   marker = mk,
                                   customdata = ~gesamt,
                                   hovertemplate = paste0("%{x} · ", q, ": %{y} Starts<br>", xi$sys[1], " gesamt: %{customdata}<extra></extra>"))
      }
      plotly_base(p, barmode = "group", bargap = 0.18, xaxis = list(title = "", dtick = 2),
                  yaxis = list(title = "Starts", gridcolor = INK$grid),
                  legend = list(orientation = "h", y = -0.16, font = list(size = 10), groupclick = "toggleitem"))
    })
    output$heat <- renderPlotly({
      x <- db$coverage |> dplyr::group_by(year, source_system) |> dplyr::summarise(starts = sum(starts), .groups = "drop")
      z <- pivot_wide(x, "source_system", "year", "starts", fill = 0) |> dplyr::arrange(source_system)
      m <- as.matrix(z[, -1])
      p <- plot_ly(x = colnames(m), y = z$source_system, z = m, type = "heatmap",
                           colorscale = list(c(0, "#f0efec"), c(0.001, "#cde2fb"), c(1, "#104281")),
                           hovertemplate = "%{y}<br>%{x}: %{z} Starts<extra></extra>", showscale = FALSE)
      plotly_base(p, xaxis = list(title = "", dtick = 2), yaxis = list(title = ""), margin = list(l = 230))
    })
    # Lücken der TAF-Datenbank: Liegt das Turnier (gleicher Tag ± 1, gleiche Art) inzwischen aus einer anderen Quelle vor?
    gaps_x <- shiny::reactive({
      s <- db$starts[db$starts$federation == "TAF" & !is.na(db$starts$event_date), ]; sonder <- s$start_type %in% c("Kür", "Formation")
      db$taf_gaps |> dplyr::distinct(date_from, event_title) |> dplyr::arrange(date_from) |>
        dplyr::mutate(spass = grepl("Spaß", event_title), n = vapply(seq_along(date_from), function(i) if (spass[i]) 0L else
          sum(abs(as.numeric(s$event_date) - as.numeric(as.Date(date_from[i]))) <= 1 & sonder == grepl("Kür|Formationen", event_title[i])), 1L))
    })
    output$gaps_txt <- shiny::renderUI(shiny::tagList(
      shiny::tags$ul(
        shiny::tags$li(shiny::tags$b(nrow(gaps_x())), " Discofox-Turniere 2007–2016 sind bei der TAF nicht mehr abrufbar (Serverfehler). ",
                       shiny::tags$b(sum(gaps_x()$n > 0)), " davon liegen aus anderen Quellen vor. Ganz offen: ", shiny::tags$b(sum(gaps_x()$n == 0 & !gaps_x()$spass)),
                       " Turniere und ", sum(gaps_x()$spass), " Spaßturniere."),
        shiny::tags$li("IDO: 2020, 2021 und 2023 keine Discofox-WM/EM im IDO-Archiv (2020/21 Corona). EM 2019: Archiv nennt „Italy“ ohne Ort – tatsächlich Wałbrzych (Polen), 15.–17.03.2019, korrigiert."),
        shiny::tags$li("Deutsche Meisterschaft 2000: kein Ergebnis gefunden, auch die Jahresliste 2000 lässt die Spalte leer."),
        shiny::tags$li("2005–2007: die meisten Turniere sind aus Ranglisten berechnet; einzelne Klassen (vor allem D und Senioren) und Paare fehlen."),
        shiny::tags$li("Kürmeisterschaften 2010, 2011 und 2019: Plätze 1 bis 6 bzw. 1 bis 8 aus Zeitschriften und Videos, die übrigen Paare fehlen."),
        shiny::tags$li("Quellenkonflikte DM 2008 A, German Masters 2008 S, Regio Cup 2016 A: Archiv und TAF-Datenbank zeigen verschiedene Felder – beide sind erfasst, Klärung offen."),
        shiny::tags$li("Formationen: Mitglieder sind in den Ergebnislisten nicht genannt."))))
    output$gaps <- renderDT(gaps_x() |> dplyr::transmute(Datum = date_from, Turnier = event_title,
                                                         Stand = ifelse(n > 0, paste0("ergänzt (", n, " Starts)"), ifelse(spass, "offen (Spaßturnier)", "offen"))) |>
                                  datatable(rownames = FALSE, options = list(pageLength = 8, dom = "tip", scrollX = TRUE)))
    output$sources <- renderDT(SOURCES |> dplyr::mutate(Link = ifelse(is.na(Link), "lokal", sprintf('<a href="%s" target="_blank">öffnen</a>', Link))) |>
                                     datatable(rownames = FALSE, escape = FALSE, options = list(dom = "t", scrollX = TRUE)))
  })
}
