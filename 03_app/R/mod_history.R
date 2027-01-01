# =============================================================================
# mod_history.R – TAF-Geschichte (Verband, Ressortleiter, Klassen, Gebiete) + Gebietsanalyse
# Textliche Fakten mit Quelle; alles Zählbare wird live aus der Datenbank berechnet.
# =============================================================================

HISTORY_EVENTS <- tibble::tribble(
  ~Jahr, ~Thema, ~Ereignis, ~Beleg,
  "1978", "Verband", "Gründung als „Turnieramt für Freizeit Wettbewerbe“ (später Tanzen-Action-Fun, ab 2003 The Actiondance Federation, seit 2012 TAF Germany e.V., seit 2024 „The All Dance Federation of Germany“)", "https://taf-germany.de/infos/taf-history/",
  "1992", "IDO", "Erste IDO-Weltmeisterschaft „Disco Swing“ am 10.04.1992 in Basel (Ausrichter Gery Bucher) – belegt im offiziellen IDO-Veranstaltungsverzeichnis 1982–2006. Erster Weltmeister laut WM-Chronik discofox.it: Kenny Gonzales / Maria Torres (USA); bestes deutsches Paar Jürgen Haas / Brigitte Pressner (4.)", "https://web.archive.org/web/20210302141455/https://www.ido-dance.com/ceis/ido/media/add/IDO-History-1982-2006.pdf",
  "1993", "Meisterschaft", "Erste Deutsche Discofox-Meisterschaft in Limburg (Tanz-Centrum Josat-Dörr)", "https://taf-germany.de/infos/taf-history/",
  "1994", "Turniere", "JUST FOR FUN Braunschweig (Walter Schmidt, discofox.de) – erstes großes Discofox-Turnier, fast 40 Paare; Klassen Single, Newcomer, New Star, Star, Show", "https://discofox.de/history/index.html",
  "1996", "Ressortleitung", "Franz Jansen wird erster Discofox-Ressortleiter der TAF", "https://taf-germany.de/infos/taf-history/",
  "1997", "Meisterschaft", "DM TAF mit ca. 15 Paaren; TAF übernimmt Teile des Dance&Fun-Regelwerks", "https://discofox.de/results/index.html",
  "1998", "Meisterschaft", "NDM TAF beim JUST FOR FUN ’98: 58 Paare, Einteilung über Sichtungsrunden in drei Klassen", "https://discofox.de/results/index.html",
  "2000", "Startklassen", "Drei Klassen: Rising Star · Hauptklasse · Starklasse (NDM 5.2.2000 Hannover, Disco „La Vida Loca“)", "https://discofox.de/results/NDMTAF00.htm",
  "2001", "IDO", "Erste IDO-Discofox-Europameisterschaft in Olten (Schweiz), 2.6.2001", "https://discofox.de/results/r_em2001.htm",
  "2000", "IDO", "IDO-WM in Miami (September 2000, Weltmeister Roland Haller / Christine Schaller, CH) und 2002 in Sarasota (Billy Fajardo / Katie Marlow, USA); dazwischen WM Dez. 2001 in Velbert. Finalisten aus der WM-Chronik discofox.it, Termine laut IDO-Verzeichnis", "https://web.archive.org/web/20210302141455/https://www.ido-dance.com/ceis/ido/media/add/IDO-History-1982-2006.pdf",
  "2002", "Kurioses", "Stefan Raab tanzt bei der Discofox-EM in Velbert (Dez. 2002) für TV total mit Sarah Latton – per Wildcard des Ausrichters; Aus in der Vorrunde als Letzter, danach „Rücktritt vom Profitanzsport“ und Schautanz mit Standing Ovations", "https://www.tanzsport.de/files/tanzsport/tanzspiegel/gebietsteile/2003/2003_03_west.pdf",
  "2002", "Startklassen", "Umstellung auf Leistungsklassen D · C · B · A · S (SDM Juli 2002, DM 2.11.2002 Kassel)", "https://discofox.de/results/r_sdm2002.htm",
  "2002", "Ressortleitung", "Harry Hagen übernimmt die Leitung des Discofox", "https://taf-germany.de/infos/taf-history/",
  "2004", "Daten", "Erste Online-Ergebnisdatenbank der TAF (jkbserv.de) – Ergebnisse 2003/04 im Webarchiv erhalten", "https://web.archive.org/web/2007/http://jkbserv.de/taf/ergebnisse.taf",
  "2004", "IDO", "Discofox-EM in Velbert (11.12.2004); ab 2005 Discofox-Titel beim IDO World Latino Dance Festival in Seefeld (EM 2005, WM 2006, EM 2007) und 2008 in Nauders", "https://www.come2dance.at/",
  "2005", "IDO", "IDO-WM Disco Hustle/Fox/Swing am 19.11.2005 in Ludwigsburg, Forum am Schlosspark (Ausrichter Tanzschule Harry Hagen); Weltmeister Mario Spindler / Stefanie Langer", "https://discofox.de/results/r_wmido2005.htm",
  "2005", "Ehrung", "TAF AWARD für Harry Hagen", "https://taf-germany.de/infos/taf-history/",
  "2007", "Daten", "Älteste Saison der heutigen TAF-Ergebnisdatenbank taf.k5v.de (6 von 14 Discofox-Turnieren 2007 abrufbar, darunter die DM in Wesel)", "https://taf.k5v.de/ceis/webShowCompetitionResultsListTaf.do?mandant=3&selYear=2007",
  "2008", "Daten", "Erste vollständig erfasste Saison der Ergebnisdatenbank taf.k5v.de", "https://taf.k5v.de/ceis/webShowCompetitionResultsListTaf.do?mandant=3&selYear=2008",
  "2008", "Meisterschaft", "Erste Deutsche Meisterschaft der Discofox-Formationen: 27.09.2008 in Solingen mit vier Teams, Sieger Tanzclub Blau-Gold Solingen mit „Dracula“", "https://www.tanzsport.de/files/tanzsport/tanzspiegel/gebietsteile/2008/2008_12_sued.pdf",
  "2010", "Meisterschaft", "Erste Deutsche Kürmeisterschaft: 12.06.2010 in Heilbronn mit 13 Paaren, Sieger Stephan Guttenberger / Maike Sage", "https://tanzen-in-kiel.de/deutsche-kuermeisterschaft-discofox-in-heilbronn/",
  "2014", "Ressortleitung", "Frank Becker wird nach langjähriger Assistenztätigkeit Ressortleiter Discofox (als Tänzer mit Kerstin Becker 2000–2005, zuletzt S-Klasse)", "https://taf-germany.de/infos/taf-history/",
  "2019", "Ehrung", "TAF AWARD für Frank Becker und José-Fco. Esquinas-Gómez", "https://taf-germany.de/infos/taf-history/",
  "2021", "Ressortleitung", "Frank Becker und José-Fco. Esquinas-Gómez leiten das Ressort gemeinsam; nach der DM am 20.11.2021 kündigt Frank Becker seinen Abschied zum Jahresende an", "http://www.discofox-turnierinfo.de/aktuell.htm",
  "2022", "Ressortleitung", "José-Fco. Esquinas-Gómez führt das Ressort Discofox allein, einschließlich Aus- und Fortbildung der Wertungsrichter", "https://taf-germany.de/taf-team/beauftragte_ressortleitende/",
  "2026", "Reglement", "Startklassen C/B/A/S + Kür; Altersklassen Kinder ≤12, Junioren 1 (13–14), Junioren 2 (15–16), Erwachsene 1 ab 17, Erwachsene 2 ab 31, Senioren ab 50; Vierteilung N/O/W/S (B.9.1)", "https://taf-germany.de/offizielles/taf-regeln/"
)

# Porträts: nur Belegtes (TAF-Chronik, Ergebnislisten, discofox.de); Lücken sind benannt
RESSORT <- list(
  list(zeit = "1996–2002", name = "Franz Jansen", rolle = "Der erste Ressortleiter",
       text = c("Franz Jansen, Tanzlehrer mit Schulen in Mülheim, Erkrath und Duisburg, übernimmt 1996 als Erster das Ressort Discofox. Die erste Deutsche Meisterschaft liegt drei Jahre zurück, 1997 tanzen dort rund 15 Paare.",
                "In seine Amtszeit fällt der Aufbau: 1998 starten bei der Norddeutschen Meisterschaft 58 Paare, 2000 gibt es drei Klassen – Rising Star, Hauptklasse und Starklasse.",
                "Er richtet den Rhein-Ruhr-Cup und den Duisburger Ruhrpott-Cup aus, wertet national und international und moderiert noch 2014 die German Masters in Mülheim."),
       tanz = "Eigene Turnierstarts sind ab 1998 nicht erfasst. Nach eigenen Angaben trainierte er die Deutschen Meister der Jahre 1998 bis 2002."),
  list(zeit = "2002–2014", name = "Harry Hagen", rolle = "Leistungsklassen und eine Weltmeisterschaft im eigenen Land",
       text = c("Harry Hagen, Tanzschulinhaber in Bietigheim, leitet das Ressort zwölf Jahre lang. Gleich zu Beginn, 2002, lösen die Leistungsklassen D, C, B, A und S die alten Namen ab.",
                "2005 richtet seine Tanzschule die IDO-Weltmeisterschaft in Ludwigsburg aus. Weltmeister werden Mario Spindler und Stefanie Langer, Hagen erhält den TAF AWARD.",
                "Von 2012 bis 2019 gehört er zum Präsidium des neuen TAF Germany e.V."),
       tanz = "Eigene Turnierstarts sind ab 1998 nicht erfasst. Er selbst berichtet, mit 15 Jahren jüngster Deutscher Meister im Discofox gewesen zu sein – lange vor der ersten TAF-Meisterschaft."),
  list(zeit = "2014–2021", name = "Frank Becker", rolle = "Vom Rising Star in die S-Klasse und ins Amt",
       text = c("Frank Becker beginnt im November 1999 mit Discofox, ein halbes Jahr später steht er mit Kerstin auf der Turnierfläche. Im Januar 2003 vertritt er die Paare bei der Reglement-Tagung.",
                "Er betreibt discofox-turnierinfo.de. Fast ein Drittel aller Starts in dieser Datenbank, vor allem aus den Jahren 1998 bis 2015, ist nur dank der dort gesammelten Ergebnisse und Ranglisten bekannt.",
                "2014 übernimmt er die Ressortleitung, 2019 erhält er den TAF AWARD. Nach der Deutschen Meisterschaft 2021 kündigt er seinen Abschied zum Jahresende an, nach rund 20 Jahren im Ressort."),
       tanz = "Als Tänzer: 2000–2005 mit Kerstin Becker, erst Rising Star, 2002 zwei Siege in der A-Klasse, 2004 Dritte der S-Klasse bei der Westdeutschen Meisterschaft und beim Deutschland Cup, 2005 am Start der WM in Ludwigsburg."),
  list(zeit = "seit 2022", name = "José-Fco. Esquinas-Gómez", rolle = "Ressortleiter und Ausbilder der Wertungsrichter",
       text = c("José-Fco. Esquinas-Gómez trainiert Discofox in Heilbronn und ist seit den Neunzigern dabei. 2019 wird er zusammen mit Frank Becker mit dem TAF AWARD geehrt.",
                "2021 leiten beide das Ressort gemeinsam, seit 2022 steht er allein an der Spitze. Er verantwortet auch die Aus- und Fortbildung der Wertungsrichter."),
       tanz = "Als Tänzer: 1998–2004 mit Petra Esquinas-Gómez, 1999 Sieger der Süddeutschen Meisterschaft unter 31 Paaren und 2002 Dritte der A-Klasse bei der Deutschen Meisterschaft in Kassel."))

GEBIETE <- tibble::tribble(
  ~Gebiet, ~`Bundesländer (Reglement 2026, B.9.1)`, ~Meisterschaft,
  "Nord", "Bremen, Hamburg, Niedersachsen, Schleswig-Holstein", "Norddeutsche Meisterschaft (NDM)",
  "Ost", "Berlin, Brandenburg, Mecklenburg-Vorpommern, Sachsen, Sachsen-Anhalt, Thüringen", "Ostdeutsche Meisterschaft (ODM)",
  "West", "Hessen, Nordrhein-Westfalen", "Westdeutsche Meisterschaft (WDM)",
  "Süd", "Baden-Württemberg, Bayern, Rheinland-Pfalz, Saarland", "Süddeutsche Meisterschaft (SDM)"
)

mod_history_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::navset_card_underline(
    bslib::nav_panel("Zeitleiste",
      note("Fakten mit Quelle (Link). Nicht belegte Punkte sind als solche markiert. Ergänzungen und Korrekturen sind willkommen."),
      DTOutput(ns("timeline"))),
    bslib::nav_panel("Teilnehmerfelder",
      bslib::layout_sidebar(fillable = FALSE,
        sidebar = bslib::sidebar(width = 280,
          shiny::selectInput(ns("tf_metric"), "Kennzahl", c("Paare (verschieden)" = "pairs", "Starts (inkl. Doppelstarts)" = "starts")),
          shiny::selectInput(ns("tf_types"), "Turniere", multiple = TRUE,
            c("Deutsche Meisterschaft" = "DM", "Deutschland Cup" = "DC", "German Masters" = "GM",
              "Norddeutsche M." = "Nord", "Ostdeutsche M." = "Ost", "Westdeutsche M." = "West", "Süddeutsche M." = "Süd"),
            selected = c("DM", "DC", "GM")),
          shiny::selectInput(ns("tf_level"), "Klassen", c("Nur Leistungsklassen (D–S)" = "perf", "Nur S-Klassen" = "S", "Alle inkl. Nachwuchs/Kür" = "all")),
          note("Gezählt werden Paarstarts bei TAF-Turnieren. Kombinierte Turniere (z. B. DC + Ostdeutsche) zählen für beide Linien. ",
               "2020/21: Corona. Vor 2008 aus Archiven (alte TAF-Datenbank, discofox.de, discofox-turnierinfo.de); 2005–2007 lückenhaft. ",
               "Turniere, deren Ergebnisseite bei der TAF nicht mehr abrufbar ist (2009–2015), sind aus den Ranglisten berechnet; einzelne Klassen können dort fehlen (siehe Methodik → Abdeckung).")),
        bslib::card(full_screen = TRUE, bslib::card_header("Teilnehmer je Turnier und Jahr"), plotlyOutput(ns("tf_plot"), height = "420px")),
        bslib::card(bslib::card_header("Werte"), DTOutput(ns("tf_table"))))),
    bslib::nav_panel("Sichtung & Einstieg", sichtung_ui(ns)),
    bslib::nav_panel("Ressortleiter Discofox",
      note("Wer den Discofox in der TAF geprägt hat. Amtszeiten laut ", shiny::tags$a(href = "https://taf-germany.de/infos/taf-history/", target = "_blank", "TAF-Chronik"),
           ", Turnierlaufbahn aus den Ergebnislisten. Ergänzungen sind willkommen."),
      shiny::div(class = "df-portraits", lapply(RESSORT, function(r) shiny::div(class = "df-portrait",
        shiny::div(class = "df-portrait-zeit", r$zeit), shiny::h5(r$name), shiny::div(class = "df-portrait-rolle", r$rolle),
        lapply(r$text, shiny::p), shiny::p(class = "df-portrait-tanz", shiny::icon("shoe-prints"), " ", r$tanz))))),
    bslib::nav_panel("Klassen & Altersgruppen im Wandel",
      note("Live aus den Ergebnislisten: Welche Bezeichnungen tauchen in welchen Jahren auf? So wird sichtbar, wann Klassen- und Altersgruppensysteme wechselten."),
      bslib::layout_columns(col_widths = c(6, 6),
        bslib::card(bslib::card_header("Startklassen (Originalbezeichnung)"), plotlyOutput(ns("class_plot"), height = "640px")),
        bslib::card(bslib::card_header("Altersgruppen (Originalbezeichnung)"), plotlyOutput(ns("age_plot"), height = "640px")))),
    bslib::nav_panel("Wettbewerbsebenen",
      note("Jeder Start ist einer Wettbewerbsebene zugeordnet. Sie steuert, was in Elo, Hall of Fame und Karten zählt."),
      DTOutput(ns("levels")),
      shiny::tags$ul(class = "small mt-3",
        shiny::tags$li(shiny::tags$b("Leistungsklasse:"), " D/C/B/A/S, historisch Rising Star/Hauptklasse/Starklasse, alle IDO-Meisterschaften – zählt überall."),
        shiny::tags$li(shiny::tags$b("Nachwuchs (ohne Klasse):"), " Kinder/Schüler/Junioren in der TAF-Klasse „Frei“ – zählt für Elo und Paarstatistik, nicht für S-Klassen-Titel."),
        shiny::tags$li(shiny::tags$b("Hobby/Breitensport:"), " Hobbyklasse, Beginner, Newcomer, Public, „Disco“-Klassen offener Turniere (z. B. JUST FOR FUN), Novice/Pro-Am – ",
                       "bleibt in den Paar- und Personenansichten sichtbar, fließt aber NICHT in Elo, Titel und Rekorde ein; auf der Karte per Haken zuschaltbar."),
        shiny::tags$li(shiny::tags$b("Spaßturnier:"), " Fun-/Spaßturniere ohne TAF-Wertung (z. B. Intercitycup, Koblenz Cup, Kölsch-Cup) und Spaß-Wettbewerbe bei TAF-Turnieren – ",
                       "getrennt von Hobby geführt; sichtbar in Paar- und Personenansichten, aber ohne Elo, Titel, Ranglistenpunkte und Rekorde."),
        shiny::tags$li(shiny::tags$b("Jack & Jill:"), " Partner werden zugelost, gewertet wird jede Person einzeln (Solo Leader/Follower). Kein festes Paar ⇒ kein Elo, keine Paartitel; ",
                       "in der Hall of Fame (Reiter IDO) sowie in den Paar- und Personenansichten als eigene Serie."),
        shiny::tags$li(shiny::tags$b("Kür & Formation:"), " eigene Wertungen (Formation = Team; Mitglieder sind in den Ergebnislisten nicht genannt)."))))
}

mod_history_server <- function(id, db) {
  shiny::moduleServer(id, function(input, output, session) {
    link <- function(u) ifelse(is.na(u), "", sprintf('<a href="%s" target="_blank">Quelle</a>', u))

    # ---- Teilnehmerfelder DM / DC / GM (+ Gebietsmeisterschaften) ----
    TF_COL <- c(DM = PAL[["blue"]], DC = PAL[["orange"]], GM = PAL[["aqua"]], Nord = PAL[["violet"]], Ost = PAL[["red"]],
                West = PAL[["yellow"]], `Süd` = PAL[["green"]])
    TF_LAB <- c(DM = "Deutsche Meisterschaft", DC = "Deutschland Cup", GM = "German Masters", Nord = "Norddeutsche M.",
                Ost = "Ostdeutsche M.", West = "Westdeutsche M.", `Süd` = "Süddeutsche M.")
    tf_data <- shiny::reactive({
      x <- db$starts |> dplyr::filter(federation == "TAF", grepl("^PAIR_", pair_id), start_type == "Paar" | input$tf_level == "all")
      if (input$tf_level == "perf") x <- x |> dplyr::filter(level == "Leistungsklasse")
      if (input$tf_level == "S") x <- x |> dplyr::filter(perf_class %in% "S")
      main <- x |> dplyr::filter(event_code %in% c("DM", "DC", "GM")) |> dplyr::mutate(typ = event_code)
      reg <- x |> dplyr::filter(!is.na(title_regions))
      sp <- strsplit(reg$title_regions, "|", fixed = TRUE)
      reg <- reg[rep(seq_len(nrow(reg)), lengths(sp)), ]
      reg$title_regions <- trimws(unlist(sp))
      reg <- dplyr::mutate(reg, typ = title_regions)
      dplyr::bind_rows(main, reg) |> dplyr::filter(typ %in% input$tf_types) |>
        dplyr::group_by(year, typ) |>
        dplyr::summarise(value = if (input$tf_metric == "pairs") dplyr::n_distinct(pair_id) else dplyr::n(),
                         turnier = paste(unique(event_title), collapse = " | "), .groups = "drop")
    })
    output$tf_plot <- renderPlotly({
      d <- tf_data(); shiny::validate(shiny::need(nrow(d) > 0, "Keine Daten für diese Auswahl."))
      yrs <- seq(min(d$year), max(d$year))
      p <- plot_ly()
      for (t in intersect(names(TF_COL), unique(d$typ))) {
        dt <- d |> dplyr::filter(typ == t) |> dplyr::right_join(data.frame(year = yrs), by = "year") |> dplyr::arrange(year)   # Lücken als Unterbrechung
        p <- p |> add_trace(data = dt, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", name = TF_LAB[[t]],
                                    line = list(color = TF_COL[[t]], width = 2), marker = list(color = TF_COL[[t]], size = 8),
                                    connectgaps = FALSE, text = ~turnier,
                                    hovertemplate = paste0("<b>", TF_LAB[[t]], " %{x}</b><br>%{y} ",
                                                           if (input$tf_metric == "pairs") "Paare" else "Starts", "<extra></extra>"))
      }
      plotly_base(p, hovermode = "x unified", xaxis = list(title = "", dtick = 2),
                  yaxis = list(title = if (input$tf_metric == "pairs") "Paare" else "Starts", gridcolor = INK$grid, rangemode = "tozero"),
                  legend = list(orientation = "h", y = -0.15))
    })
    output$tf_table <- renderDT({
      d <- tf_data(); shiny::validate(shiny::need(nrow(d) > 0, ""))
      d |> dplyr::mutate(typ = factor(TF_LAB[typ], levels = unname(TF_LAB))) |> dplyr::arrange(typ) |> dplyr::select(year, typ, value) |>
        pivot_wide("year", "typ", "value") |> dplyr::arrange(dplyr::desc(year)) |> dplyr::rename(Jahr = year) |>
        datatable(rownames = FALSE, options = list(pageLength = 10, dom = "tip", scrollX = TRUE, language = DT_DE))
    })
    output$timeline <- renderDT(HISTORY_EVENTS |> dplyr::mutate(Beleg = link(Beleg)) |>
      datatable(rownames = FALSE, escape = FALSE, options = list(pageLength = 25, dom = "ft", scrollX = TRUE, language = DT_DE)))

    obs_plot <- function(col) {
      x <- db$starts |> dplyr::filter(federation %in% c("TAF", "offen/andere"), start_type == "Paar", !is.na(.data[[col]])) |>
        dplyr::filter(col == "class_raw" | is.na(class_raw) | age_group_raw != class_raw) |>
        dplyr::mutate(lab = substr(.data[[col]], 1, 28)) |>
        dplyr::count(lab, year) |> dplyr::group_by(lab) |> dplyr::filter(sum(n) >= 15) |> dplyr::ungroup()
      ord <- x |> dplyr::group_by(lab) |> dplyr::summarise(f = min(year), .groups = "drop") |> dplyr::arrange(dplyr::desc(f))
      x$lab <- factor(x$lab, levels = ord$lab)
      p <- plot_ly(x, x = ~year, y = ~lab, type = "scatter", mode = "markers",
                           marker = list(size = ~pmin(6 + sqrt(n) * 1.5, 22), color = PAL[["blue"]], opacity = 0.75),
                           text = ~paste0(lab, " · ", year, ": ", n, " Starts"), hoverinfo = "text")
      plotly_base(p, xaxis = list(title = "", dtick = 2, gridcolor = INK$grid), yaxis = list(title = "", gridcolor = INK$grid, type = "category", dtick = 1, tickfont = list(size = 10)),
                  margin = list(l = 190))
    }
    output$levels <- renderDT({
      db$starts |> dplyr::count(Ebene = level, federation) |>
        pivot_wide("Ebene", "federation", "n", fill = 0) |>
        dplyr::mutate(Gesamt = rowSums(dplyr::across(where(is.numeric)))) |> dplyr::arrange(dplyr::desc(Gesamt)) |>
        datatable(rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
    })
    sichtung_server(output, db)              # mod_sichtung.R
    output$class_plot <- renderPlotly(obs_plot("class_raw"))
    output$age_plot <- renderPlotly(obs_plot("age_group_raw"))

  })
}
