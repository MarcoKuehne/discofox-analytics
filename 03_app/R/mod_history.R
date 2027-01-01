# =============================================================================
# mod_history.R – Geschichte: Zeitleiste und Ressortleiter (Texte mit Quelle)
# Zählbares (Meisterschaften, Teilnehmerfelder, Klassen) steht im Reiter „TAF“ (mod_taf.R).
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
    bslib::nav_panel("Ressortleiter Discofox",
      note("Wer den Discofox in der TAF geprägt hat. Amtszeiten laut ", shiny::tags$a(href = "https://taf-germany.de/infos/taf-history/", target = "_blank", "TAF-Chronik"),
           ", Turnierlaufbahn aus den Ergebnislisten. Ergänzungen sind willkommen."),
      shiny::div(class = "df-portraits", lapply(RESSORT, function(r) shiny::div(class = "df-portrait",
        shiny::div(class = "df-portrait-zeit", r$zeit), shiny::h5(r$name), shiny::div(class = "df-portrait-rolle", r$rolle),
        lapply(r$text, shiny::p), shiny::p(class = "df-portrait-tanz", shiny::icon("shoe-prints"), " ", r$tanz))))))
}

mod_history_server <- function(id, db) {
  shiny::moduleServer(id, function(input, output, session) {
    link <- function(u) ifelse(is.na(u), "", sprintf('<a href="%s" target="_blank">Quelle</a>', u))

    output$timeline <- renderDT(HISTORY_EVENTS |> dplyr::mutate(Beleg = link(Beleg)) |>
      datatable(rownames = FALSE, escape = FALSE, options = list(pageLength = 25, dom = "ft", scrollX = TRUE, language = DT_DE)))
  })
}
