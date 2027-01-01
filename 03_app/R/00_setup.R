# =============================================================================
# 00_setup.R – Daten laden, Farben, gemeinsame Hilfsfunktionen
# =============================================================================

APP_VERSION <- "4.9.0"

# Aussehen und Reiter – gemeinsam für App und statische Startseite (04_skripte/51_startseite.R)
app_theme <- function() bslib::bs_theme(
  version = 5, bg = "#f9f9f7", fg = "#0b0b0b", primary = "#2a78d6", secondary = "#52514e",
  base_font = bslib::font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"),
  "navbar-bg" = "#16212e", "border-radius" = "0.6rem", "card-border-color" = "rgba(11,11,11,0.10)")
# bslib >= 0.9 erwartet navbar_options(); ältere Versionen bg/inverse (vermeidet Deprecation-Warnung)
app_navbar_args <- function() if (utils::packageVersion("bslib") >= "0.9.0") {
  list(navbar_options = bslib::navbar_options(bg = "#16212e", theme = "dark"))
} else list(bg = "#16212e", inverse = TRUE)
app_title <- function() shiny::span(shiny::icon("compact-disc"), " Discofox Analytics")
APP_TABS <- c("Übersicht" = "house", "Paare" = "user-group", "Personen" = "user", "Paar vs. Paar" = "scale-balanced",
              "Karte" = "map-location-dot", "Hall of Fame" = "trophy", "Wertungsrichter" = "gavel",
              "TAF" = "chart-column", "Geschichte" = "landmark", "DAT" = "circle-nodes", "Methodik" = "database")

# Suchmaschinen: FALSE = Seite trägt "noindex" (solange die Website im Test ist)
SUCHMASCHINEN_FREIGEBEN <- FALSE
NOINDEX <- if (SUCHMASCHINEN_FREIGEBEN) NULL else
  shiny::tags$meta(name = "robots", content = "noindex, nofollow, noarchive, nosnippet, noimageindex")
options(DT.fillContainer = FALSE)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

find_db <- function() {
  cand <- c(file.path("..", "02_datenbank", "discofox_db.rds"), file.path("02_datenbank", "discofox_db.rds"),
            file.path("data", "discofox_db.rds"))
  hit <- cand[file.exists(cand)]
  if (!length(hit)) stop("discofox_db.rds nicht gefunden. Bitte zuerst 04_skripte/10_build_datenbank.R ausführen.")
  hit[[1]]
}

load_db <- function() {
  db <- readRDS(find_db())
  db$starts <- db$starts |>
    dplyr::mutate(event_date = as.Date(event_date),
                  pair_label = dplyr::coalesce(pair_label, name_raw),
                  map_group = map_group(event_code, federation),
                  source_system = dplyr::recode(source_system,
                    "Altbestand v3: TAF Jahresendrangliste" = "TAF-Jahresranglisten (Ergänzung)",
                    "Altbestand v3: Bestandsdaten" = "Zeitschriften und Videos (Einzelbelege)"))
  if (!is.null(db$coverage$source_system)) db$coverage$source_system <- dplyr::recode(db$coverage$source_system,
    "Altbestand v3: TAF Jahresendrangliste" = "TAF-Jahresranglisten (Ergänzung)", "Altbestand v3: Bestandsdaten" = "Zeitschriften und Videos (Einzelbelege)")
  db$events <- db$events |> dplyr::mutate(map_group = map_group(main_code, federation))
  # Auswahl: nur echte Paare, sortiert nach Aktivität
  p <- db$pairs |> dplyr::filter(grepl("^PAIR_", pair_id)) |>
    dplyr::arrange(dplyr::desc(n_starts))
  db$pair_choices <- stats::setNames(p$pair_id, paste0(p$pair_label, "  (", p$first_year, "–", p$last_year, ", ", p$n_starts, " Starts)"))
  db
}

# ---- Farben (validierte Referenzpalette, feste Reihenfolge) --------------------
PAL <- c(blue = "#2a78d6", orange = "#eb6834", aqua = "#1baf7a", yellow = "#eda100",
         magenta = "#e87ba4", green = "#008300", violet = "#4a3aa7", red = "#e34948")
INK <- list(primary = "#0b0b0b", secondary = "#52514e", muted = "#898781",
            grid = "#e1e0d9", axis = "#c3c2b7", surface = "#fcfcfb")

# Zwei Systeme, zwei Grundfarben: TAF (national) = Blau, IDO (international) = Orange.
# Quellen sind Helligkeitsstufen derselben Farbe (dunkel = offizielle Datenbank, heller = Archiv); Grau = ohne Verband.
SYS_COL <- c(TAF = "#2a78d6", IDO = "#eb6834")
SRC_COL <- c("TAF-Datenbank" = "#1d5fb0", "alte TAF-Datenbank (2004)" = "#3f86dc", "discofox-turnierinfo.de (Archiv)" = "#74a9e8",
             "discofox.de (Archiv)" = "#a6c9f1", "aus TAF-Ranglisten berechnet" = "#6f86d6", "TAF sonstige" = "#cfe1f7", "Spaßturniere ohne Verband" = "#b9b8b0",
             "IDO-Archiv" = "#c24e1c", "Turnierbüro (2005/06)" = "#ee8556", "discofox.de (IDO-Archiv)" = "#f5b69c")
src_short <- function(source_system, federation) {
  dplyr::case_when(
    federation == "IDO" & grepl("ido-dance", source_system) ~ "IDO-Archiv",
    federation == "IDO" & grepl("come2dance", source_system) ~ "Turnierbüro (2005/06)",
    federation == "IDO" ~ "discofox.de (IDO-Archiv)",
    federation != "TAF" ~ "Spaßturniere ohne Verband",
    grepl("taf\\.k5v", source_system) ~ "TAF-Datenbank",
    grepl("Rangliste", source_system) ~ "aus TAF-Ranglisten berechnet",
    grepl("jkbserv", source_system) ~ "alte TAF-Datenbank (2004)",
    grepl("turnierinfo", source_system) ~ "discofox-turnierinfo.de (Archiv)",
    grepl("discofox\\.de", source_system) ~ "discofox.de (Archiv)",
    TRUE ~ "TAF sonstige")
}

# Serie = Altersgruppe bzw. Sonderwettbewerb (Farbe folgt der Entität, nie dem Rang)
SERIES_COL <- c("Adult 1" = PAL[["blue"]], "Adult 2" = PAL[["orange"]], "Adult 3" = PAL[["aqua"]],
                "Senioren" = PAL[["yellow"]], "Junioren" = PAL[["violet"]], "Kinder" = PAL[["green"]],
                "Sonder: Kür" = PAL[["magenta"]], "Sonder: Formation" = PAL[["red"]],
                "Sonder: Jack & Jill" = "#898781", "IDO international" = PAL[["red"]], "Altersübergreifend" = "#898781", "offen" = "#898781")
series_sorted <- function(s) s[order(match(s, names(SERIES_COL)), s)]
series_col <- function(s) { v <- unname(SERIES_COL[s]); v[is.na(v)] <- "#898781"; v }

# Vergleichspaare: Slot 1..4
PAIR_COL <- unname(PAL[c("blue", "orange", "aqua", "violet")])

# Symbol = Leistungsklasse
CLASS_SYMBOL <- c(D = "triangle-down", C = "diamond", B = "triangle-up", A = "square", S = "circle",
                  IDO = "star", "Kür" = "hexagram", Formation = "x", "Rising Star" = "pentagon",
                  "New Star" = "pentagon")
class_symbol <- function(cl) { v <- unname(CLASS_SYMBOL[cl]); v[is.na(v)] <- "circle-open"; v }

# Karten-Gruppen: 5 Stufen statt 12 Einzelfarben
map_group <- function(code, federation) {
  dplyr::case_when(
    code %in% c("WM", "EM", "WC", "IGP", "IDO") | federation == "IDO" ~ "IDO international",
    code == "DM" ~ "Deutsche Meisterschaft",
    code %in% c("DC", "GM") ~ "Deutschland Cup / German Masters",
    code %in% c("NDM", "ODM", "WDM", "SDM", "NDM/ODM") ~ "Gebietsmeisterschaft",
    TRUE ~ "Regional / offen")
}
MAP_COL <- c("IDO international" = PAL[["red"]], "Deutsche Meisterschaft" = PAL[["blue"]],
             "Deutschland Cup / German Masters" = PAL[["orange"]], "Gebietsmeisterschaft" = PAL[["aqua"]],
             "Regional / offen" = PAL[["violet"]])

EVENT_CHOICES <- c("Weltmeisterschaft (IDO)" = "WM", "Europameisterschaft (IDO)" = "EM",
                   "World Cup (IDO)" = "WC", "Deutsche Meisterschaft" = "DM", "Deutschland Cup" = "DC",
                   "German Masters" = "GM", "Norddeutsche M." = "NDM", "Ostdeutsche M." = "ODM",
                   "Westdeutsche M." = "WDM", "Süddeutsche M." = "SDM", "Regional/Pokal" = "REG",
                   "offen/sonstige" = "OPEN")

# ---- UI-Helfer -----------------------------------------------------------------
note <- function(...) shiny::div(class = "df-note", shiny::icon("circle-info"), " ", ...)
kpi <- function(label, value, sub = NULL) {
  shiny::div(class = "df-kpi", shiny::div(class = "df-kpi-label", label),
             shiny::div(class = "df-kpi-value", value),
             if (!is.null(sub)) shiny::div(class = "df-kpi-sub", sub))
}
fmt_date <- function(d) ifelse(is.na(d), "–", format(as.Date(d), "%d.%m.%Y"))
fmt_place <- function(p, n) ifelse(is.na(p), "–", ifelse(is.na(n), paste0(p, "."), paste0(p, ". von ", n)))

plotly_base <- function(p, ...) {
  p |> layout(
    font = list(family = "system-ui, -apple-system, 'Segoe UI', sans-serif", color = INK$secondary, size = 12),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = INK$surface,
    hoverlabel = list(bgcolor = "white", bordercolor = INK$axis, font = list(color = INK$primary)),
    ...) |>
    config(displaylogo = FALSE, locale = "de",
                   modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines"))
}

DT_DE <- list(search = "Suche:", lengthMenu = "_MENU_ Einträge", info = "_START_–_END_ von _TOTAL_",
              infoEmpty = "0 Einträge", infoFiltered = "(gefiltert aus _MAX_)", zeroRecords = "Keine Treffer",
              paginate = list(previous = "‹", `next` = "›", first = "«", last = "»"))
options(DT.options = list(language = DT_DE))   # deutsche Tabellenbeschriftung überall

# Schlichte HTML-Tabelle (ohne DT) für kleine, feste Listen – z. B. auf der Startseite.
#   cells: benannte Liste mit Tag-Listen, die einzelne Spalten ersetzen (z. B. Paar-Links)
#   row_class: CSS-Klasse je Zeile; align: Ausrichtung je Spalte; wrap: Spalten, die umbrechen dürfen
html_table <- function(df, header = names(df), cells = list(), row_class = NULL, align = NULL, wrap = NULL, wrap_min = "7rem") {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  al <- function(j) {
    s <- paste0(if (!is.null(align)) paste0("text-align:", align[j], ";") else "",
                if (names(df)[j] %in% wrap) paste0("white-space:normal;min-width:", wrap_min, ";") else "")
    if (nzchar(s)) s else NULL
  }
  rows <- lapply(seq_len(nrow(df)), function(i) {
    tds <- lapply(seq_along(df), function(j) {
      nm <- names(df)[j]
      v <- if (!is.null(cells[[nm]])) cells[[nm]][[i]] else { z <- df[[j]][i]; if (is.na(z)) "–" else as.character(z) }
      shiny::tags$td(style = al(j), v)
    })
    shiny::tags$tr(class = if (!is.null(row_class) && nzchar(row_class[i])) row_class[i], tds)
  })
  shiny::div(class = "df-htab-wrap",
    shiny::tags$table(class = "table table-sm df-htab",
      shiny::tags$thead(shiny::tags$tr(lapply(seq_along(header), function(j) shiny::tags$th(style = al(j), header[j])))),
      shiny::tags$tbody(rows)))
}

`%|na|%` <- function(a, b) ifelse(is.na(a), b, a)

# Zwei-Saisons-Regel (Reglement F.2.8.10): Wer zwei volle Kalenderjahre kein TAF-Turnier tanzt, muss neu sichten.
# Saison = laufendes Jahr; stehen dieses Jahr keine TAF-Turniere mehr an, zählt schon das nächste Jahr.
sichtung_liste <- function(db, heute = Sys.Date()) {
  jahr <- as.integer(format(heute, "%Y"))
  kommend <- if (NROW(db$termine)) as.Date(db$termine$date) else as.Date(character())
  saison <- if (any(kommend >= heute & as.integer(format(kommend, "%Y")) == jahr, na.rm = TRUE)) jahr else jahr + 1L
  s <- db$starts[db$starts$federation == "TAF" & db$starts$start_type == "Paar" & grepl("^PAIR_", db$starts$pair_id), ]
  lk <- s[s$perf_class %in% c("D", "C", "B", "A", "S"), ]
  p <- lk |> dplyr::arrange(dplyr::desc(event_date), dplyr::desc(class_order)) |>
    dplyr::group_by(pair_id) |>
    dplyr::summarise(pair_label = dplyr::first(pair_label), person_1_id = dplyr::first(person_1_id), person_2_id = dplyr::first(person_2_id),
                     last = max(event_date), perf_class = dplyr::first(perf_class), age_group = dplyr::first(age_group),
                     n = dplyr::n(), .groups = "drop")
  # tanzt eine der beiden Personen danach mit anderem Partner weiter, ist die alte Partnerschaft ohnehin beendet
  pers <- dplyr::bind_rows(dplyr::transmute(s, pid = person_1_id, d = event_date), dplyr::transmute(s, pid = person_2_id, d = event_date)) |>
    dplyr::group_by(pid) |> dplyr::summarise(dmax = max(d), .groups = "drop")
  d1 <- pers$dmax[match(p$person_1_id, pers$pid)]; d2 <- pers$dmax[match(p$person_2_id, pers$pid)]
  p <- p[!(pmax(d1, d2, na.rm = TRUE) > p$last), ]
  # nur Paare mit vollen Namen (reine Nachnamen-Einträge aus Archiv-Ranglisten sind oft Doppel eines bekannten Paares)
  teile <- strsplit(p$pair_label, " / ", fixed = TRUE)
  p <- p[vapply(teile, function(t) length(t) == 2 && all(grepl("\\S\\s+\\S", t)), TRUE), ]
  p$jahr <- as.integer(format(p$last, "%Y"))
  gemeldet <- if (NROW(db$meldungen)) unique(stats::na.omit(db$meldungen$pair_id)) else character()
  p$gemeldet <- p$pair_id %in% gemeldet
  ord <- function(d) d[order(-match(d$perf_class, c("D", "C", "B", "A", "S")), d$last, decreasing = FALSE), ]
  list(saison = saison,
       gefahr = ord(p[p$jahr == saison - 2L, ]) |> dplyr::arrange(dplyr::desc(match(perf_class, c("D", "C", "B", "A", "S"))), dplyr::desc(last)),
       raus = p[p$jahr == saison - 3L, ] |> dplyr::arrange(dplyr::desc(match(perf_class, c("D", "C", "B", "A", "S"))), dplyr::desc(last)))
}

# Lange Listen auf der Startseite (reines HTML, funktioniert auch auf der statischen Startseite):
#   such_bereich() = Suchfeld, das alle Tabellenzeilen darunter filtert; scroll_box() = Kasten mit eigenem Scrollbalken
such_bereich <- function(..., platzhalter = "Paar suchen …") {
  js <- paste0("var q=this.value.toLowerCase();this.closest('.df-such').querySelectorAll('tbody tr').forEach(",
               "function(r){r.style.display=r.textContent.toLowerCase().indexOf(q)>=0?'':'none'});")
  shiny::div(class = "df-such",
    shiny::tags$input(type = "search", class = "form-control form-control-sm df-such-feld", placeholder = platzhalter, oninput = js), ...)
}
scroll_box <- function(..., hoehe = "17.5rem") shiny::div(class = "df-scroll", style = paste0("max-height:", hoehe, ";"), ...)

# Lang → breit (Ersatz für tidyr::pivot_wider; Spalten in Reihenfolge des Auftretens bzw. der Faktorstufen)
pivot_wide <- function(df, id, names_from, values_from, fill = NA) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  keys <- unique(as.character(df[[names_from]]))
  if (is.factor(df[[names_from]])) keys <- intersect(levels(df[[names_from]]), keys)
  out <- unique(df[id])
  for (k in keys) {
    s <- df[as.character(df[[names_from]]) == k, c(id, values_from), drop = FALSE]
    names(s)[ncol(s)] <- k
    out <- merge(out, s, by = id, all.x = TRUE, sort = FALSE)
    if (!is.na(fill)) out[[k]][is.na(out[[k]])] <- fill
  }
  tibble::as_tibble(out)
}

# Date-Spalten deutsch anzeigen (TT.MM.JJJJ), aber nach dem echten Datum sortieren
dt_datum <- function(dt) dt   # Datumsspalten zeigt 02_tabellen.R ohnehin als TT.MM.JJJJ und sortiert nach Datum

dt_de <- function(df, ..., pageLength = 10) {
  datatable(df, rownames = FALSE, filter = getOption("df.dt_filter", "top"), ...,
                options = list(pageLength = pageLength, scrollX = TRUE, dom = "lftip",
                               language = DT_DE)) |> dt_datum()
}


# Vereinsstationen in zeitlicher Reihenfolge (aufeinanderfolgende Starts beim selben Verein = eine Station)
club_runs <- function(x) {
  x <- x[!is.na(x$club) & x$start_type != "Formation" & !is.na(x$event_date), ]
  if (!nrow(x)) return(x[0, ])
  x <- x[order(x$event_date), ]
  r <- cumsum(c(TRUE, x$club[-1] != x$club[-nrow(x)]))
  st <- dplyr::tibble(club = x$club, year = x$year, run = r) |> dplyr::group_by(run, club) |>
    dplyr::summarise(von = min(year), bis = max(year), n = dplyr::n(), .groups = "drop")
  # Einzelstarts für einen anderen Verein mitten in einer Station (Gaststart) nicht als Wechsel zählen
  st <- st[st$n >= 2 | st$run %in% c(1, max(st$run)), ]
  st$run2 <- cumsum(c(TRUE, st$club[-1] != st$club[-nrow(st)]))
  st |> dplyr::group_by(run2, club) |> dplyr::summarise(von = min(von), bis = max(bis), .groups = "drop") |>
    dplyr::arrange(run2) |> dplyr::select(club, von, bis)
}
status_badge <- function(active) {
  if (isTRUE(active)) shiny::span(class = "df-badge df-badge-on", shiny::icon("circle"), " aktiv")
  else shiny::span(class = "df-badge df-badge-off", "nicht mehr aktiv")
}

# Tabellen mit Paar-Spalte: aktive Paare (Start in den letzten 24 Monaten) grün hinterlegen
dt_active <- function(df, pairs, n = 10, dom = "tip") {
  if ("Paar" %in% names(df)) {
    al <- tapply(dplyr::coalesce(pairs$active, FALSE), pairs$pair_label, any)
    act <- unname(al[df$Paar])
    df$Status <- ifelse(dplyr::coalesce(act, FALSE), "aktiv", "")
  }
  col <- which(names(df) == "Status") - 1
  datatable(df, rownames = FALSE, options = list(pageLength = n, dom = dom, scrollX = TRUE, language = DT_DE,
    rowCallback = if (length(col)) JS(sprintf("function(r,d){ if(d[%d]==='aktiv'){ $(r).addClass('df-row-active'); } }", col)) else NULL))
}

# -----------------------------------------------------------------------------
# Titel – einheitliche Definition für die ganze App (Paare, Personen, Wertungsrichter)
#   Meistertitel      = Deutscher Meister (DM, S-Klasse) · Deutscher Meister Kür · Deutscher Meister Formation
#                       · IDO-Weltmeister · IDO-Europameister
#   Gebietsmeister    = N/O/W/S-Meister nach Reglement B.11 – EXTRA gezählt (in kleinen Gebietsfeldern häufiger)
#   Deutschland Cup / German Masters / Klassensiege C–A = normale Siege, keine Titel
# -----------------------------------------------------------------------------
S_LABEL <- c("Adult 1" = "S1", "Adult 2" = "S2", "Adult 3" = "S3", "Senioren" = "Sen.", "Junioren" = "Jun.", "Kinder" = "Kinder")
title_rows <- function(x) {
  x |> dplyr::filter(win | dplyr::coalesce(region_title, FALSE)) |>
    dplyr::mutate(ag = dplyr::coalesce(unname(S_LABEL[age_group]), age_group),
      typ = dplyr::case_when(
        federation == "IDO" & event_code == "WM" & start_type == "Paar" & win ~ "Weltmeister (IDO)",
        federation == "IDO" & event_code == "EM" & start_type == "Paar" & win ~ "Europameister (IDO)",
        event_code == "DM" & start_type == "Kür" & win ~ "Deutscher Meister Kür",
        event_code == "DM" & start_type == "Formation" & win ~ "Deutscher Meister Formation",
        event_code == "DM" & perf_class %in% "S" & start_type == "Paar" & win ~ "Deutscher Meister",
        dplyr::coalesce(region_title, FALSE) ~ paste0(dplyr::recode(title_region, Nord = "Norddeutscher", Ost = "Ostdeutscher", West = "Westdeutscher", "Süd" = "Süddeutscher"), " Meister"),
        TRUE ~ NA_character_),
      kind = ifelse(grepl("deutscher Meister$", typ) & !grepl("^Deutscher", typ), "gebiet", "meister"),
      label = ifelse(grepl("Kür|Formation|IDO", typ) | is.na(ag), typ, paste(typ, ag))) |>
    dplyr::filter(!is.na(typ))
}
.title_join <- function(t, max_items) {
  if (!nrow(t)) return(NA_character_)
  ord <- c("Weltmeister", "Europameister", "Deutscher Meister S", "Deutscher Meister Kür", "Deutscher Meister Formation", "Nord", "Ost", "West", "Süd")
  g <- t |> dplyr::group_by(label) |> dplyr::summarise(jahre = paste(sort(unique(year)), collapse = ", "), n = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(o = vapply(label, function(l) which(vapply(ord, function(k) grepl(k, l), TRUE))[1] %||% 99, 1)) |> dplyr::arrange(o, dplyr::desc(n))
  s <- paste0(g$label, " ", g$jahre)
  if (length(s) > max_items) s <- c(s[seq_len(max_items)], paste0("+", length(s) - max_items, " weitere"))
  paste(s, collapse = " · ")
}
# Meistertitel (DM/WM/EM) als Text: "Weltmeister (IDO) 2024 · Deutscher Meister S2 2022, 2023"
title_text <- function(x, max_items = 4) .title_join(title_rows(x) |> dplyr::filter(kind == "meister"), max_items)
# Gebietsmeistertitel als Text
region_text <- function(x, max_items = 3) .title_join(title_rows(x) |> dplyr::filter(kind == "gebiet"), max_items)
n_titles <- function(x) sum(title_rows(x)$kind == "meister")
n_region_titles <- function(x) sum(title_rows(x)$kind == "gebiet")
class_wins <- function(x) sum(x$win & x$is_title_event & x$perf_class %in% c("C", "B", "A", "D") & x$start_type == "Paar", na.rm = TRUE)

# Laufbahn-Zusammenfassung einer Startmenge (Person oder Paar)
career_summary <- function(x) {
  xp <- x[x$start_type == "Paar", ]
  if (!nrow(xp)) return(NULL)
  best <- suppressWarnings(max(xp$class_order, na.rm = TRUE))
  best_cls <- if (is.finite(best)) c("D", "C", "B", "A", "S")[best + 1] else NA_character_
  xs <- xp[xp$perf_class %in% "S" & xp$federation != "IDO", ]
  list(von = min(xp$year), bis = max(xp$year), starts = nrow(xp), best = best_cls,
       s_von = if (nrow(xs)) min(xs$year) else NA, s_bis = if (nrow(xs)) max(xs$year) else NA, s_starts = nrow(xs),
       s_groups = if (nrow(xs)) paste(stats::na.omit(unique(unname(S_LABEL[sort(unique(xs$age_group))]))), collapse = "/") else "",
       wins = sum(xp$win, na.rm = TRUE), podiums = sum(xp$podium, na.rm = TRUE),
       ido = sum(xp$federation == "IDO"), titles = n_titles(x), region_titles = n_region_titles(x), class_wins = class_wins(x),
       title_txt = title_text(x), region_txt = region_text(x))
}

# Freitextsuche über Paare (Namen beider Personen, Rohnamen, Vereine) – umlaut-/akzentunabhängig
pair_search_index <- function(db) {
  db$starts |> dplyr::filter(grepl("^PAIR_", pair_id)) |> dplyr::group_by(pair_id) |>
    dplyr::summarise(txt = fold(paste(unique(c(pair_label, person_1, person_2, name_raw, club)), collapse = " ")), .groups = "drop") |>
    dplyr::left_join(db$pairs |> dplyr::select(pair_id, pair_label, first_year, last_year, n_starts, active), by = "pair_id")
}
pair_search <- function(idx, q, n = 10) {
  q <- trimws(fold(q %||% ""))
  if (nchar(q) < 2) return(NULL)
  terms <- strsplit(q, "\\s+")[[1]]
  idx[Reduce(`&`, lapply(terms, function(t) grepl(t, idx$txt, fixed = TRUE))), ] |> dplyr::arrange(dplyr::desc(n_starts)) |> utils::head(n)
}

# ---- Elo-Erklärung (Startseite + Paare) ------------------------------------------
elo_explainer <- function(open = FALSE) {
  win100 <- round(100 / (1 + 10^(-100 / 400)))
  td <- function(...) shiny::tags$td(...); th <- function(...) shiny::tags$th(...)
  shiny::tagList(
    note(shiny::tags$b("Was ist die Elo-Zahl?"), " Eine Stärkezahl wie im Schach. Jedes Paar startet mit 1500. ",
         "Nach jedem Turnier gibt es Punkte für jedes Paar, das man ", shiny::tags$i("hinter sich"), " gelassen hat, und Abzug für jedes, das vor einem lag – ",
         shiny::tags$b("aber gewichtet nach der Erwartung"), ": Wer ein stärkeres Paar schlägt, gewinnt viel; wer ein schwächeres schlägt, gewinnt wenig. ",
         "Platz 3 bei einer DM mit starken Paaren ist so mehr wert als Platz 1 bei einem kleinen Turnier. ",
         shiny::tags$b(paste0("Faustregel: 100 Punkte Vorsprung ≈ ", win100, " % Chance, vor dem anderen Paar zu landen; 200 Punkte ≈ 76 %."))),
    shiny::tags$details(class = "small mt-2", open = if (open) NA else NULL,
      shiny::tags$summary(shiny::tags$b("Rechenbeispiel zum Nachrechnen (Bierdeckel-Version)")),
      shiny::tags$p(class = "mt-2", "Ein Turnier mit drei Paaren. Vorher: ", shiny::tags$b("Anna & Ben 1500"), ", ",
                    shiny::tags$b("Clara & David 1600"), ", ", shiny::tags$b("Eva & Frank 1400"), ". Ergebnis: Anna & Ben gewinnen, Clara & David werden Zweite, Eva & Frank Dritte."),
      shiny::tags$p(shiny::tags$b("Schritt 1 – jedes Paar gegen jedes: "), "3 Paare ergeben für jedes Paar 2 „Duelle“. Vor jemandem gelandet = 1, dahinter = 0 (gleicher Platz = ½)."),
      shiny::tags$p(shiny::tags$b("Schritt 2 – Erwartung aus dem Abstand ablesen"), " (statt Formel einfach diese Tabelle):"),
      shiny::tags$table(class = "table table-sm w-auto",
        shiny::tags$tr(th("Elo-Abstand"), td("0"), td("50"), td("100"), td("200"), td("300"), td("400")),
        shiny::tags$tr(th("Chance des Stärkeren"), td("50 %"), td("57 %"), td("64 %"), td("76 %"), td("85 %"), td("91 %"))),
      shiny::tags$p(shiny::tags$b("Schritt 3 – je Duell: Ergebnis minus Erwartung, dann zusammenzählen:")),
      shiny::tags$table(class = "table table-sm w-auto",
        shiny::tags$tr(th("Paar"), th("Duell 1"), th("Duell 2"), th("Summe"), th("× 16"), th("neu")),
        shiny::tags$tr(td("Anna & Ben (1500, Platz 1)"), td("vs. Clara: 1 − 0,36 = +0,64"), td("vs. Eva: 1 − 0,64 = +0,36"), td("+1,00"), td("+16"), td(shiny::tags$b("1516"))),
        shiny::tags$tr(td("Clara & David (1600, Platz 2)"), td("vs. Anna: 0 − 0,64 = −0,64"), td("vs. Eva: 1 − 0,76 = +0,24"), td("−0,40"), td("−6"), td(shiny::tags$b("1594"))),
        shiny::tags$tr(td("Eva & Frank (1400, Platz 3)"), td("vs. Anna: 0 − 0,36 = −0,36"), td("vs. Clara: 0 − 0,24 = −0,24"), td("−0,60"), td("−10"), td(shiny::tags$b("1390")))),
      shiny::tags$p(shiny::tags$b("Schritt 4 – der Faktor: "), "Die Summe wird mit 32 ÷ (Anzahl Paare − 1) multipliziert, hier 32 ÷ 2 = 16. ",
                    "So kann ein Turnier die Zahl um höchstens 32 Punkte bewegen – egal ob 3 oder 30 Paare starten. ",
                    "Was die einen gewinnen, verlieren die anderen (+16 − 6 − 10 = 0)."),
      shiny::tags$p(shiny::tags$b("Merke: "), "Clara & David haben als Favoriten nur Platz 2 erreicht und verlieren deshalb Punkte, obwohl sie Eva & Frank geschlagen haben. ",
                    "Anna & Ben haben das stärkere Paar geschlagen und gewinnen deutlich."),
      shiny::tags$p(class = "df-muted", "Für Mathe-Fans: Die Tabelle in Schritt 2 kommt aus ", shiny::tags$code("E = 1 / (1 + 10^((R_gegner − R_eigen) / 400))"),
                    ", neue Zahl = ", shiny::tags$code("R + 32/(n−1) × Σ (Ergebnis − E)"), ".")),
    shiny::tags$details(class = "small mt-2",
      shiny::tags$summary(shiny::tags$b("Was zählt mit – und was nicht?")),
      shiny::tags$ul(class = "mt-2",
        shiny::tags$li(shiny::tags$b("Mit: "), "alle Paarwettbewerbe mit genauer Platzierung – TAF-Turniere aller Klassen und Altersgruppen sowie IDO-WM/EM/World Cups. ",
                       "Ein Paar hat eine einzige Zahl, auch wenn es in mehreren Altersgruppen tanzt; jeder Wettbewerb ist ein eigenes Turnier im Sinne der Rechnung."),
        shiny::tags$li(shiny::tags$b("Nicht mit: "), "Kür und Formation, Jack & Jill (zugeloste Partner), Hobby-/Breitensport- und Spaßturniere, Starts ohne genaue Platzierung."),
        shiny::tags$li(shiny::tags$b("Zeitraum: "), "gerechnet wird chronologisch ab 2000. Seit 2008 sind die TAF-Ergebnisse (bis auf einzelne Serverlücken) vollständig; ",
                       "2001–2007 stammen aus Archiven und sind lückenhaft (vor allem 2005–2007). Paare, die nur damals tanzten, haben daher ungenauere Zahlen; ",
                       "für heutige Paare spielt das kaum eine Rolle, weil alte Ergebnisse durch viele neue Turniere „überschrieben“ werden."),
        shiny::tags$li(shiny::tags$b("Grenzen: "), "Paare mit wenigen Starts bleiben nahe 1500. Elo misst die Turnierstärke im Vergleich, keine Wertungsrichter-Punkte."),
        shiny::tags$li(shiny::tags$b("Wozu? "), "Paare über Jahre und Klassen vergleichen, Favoriten im Reiter „Paar vs. Paar“ vorhersagen, Gebiete vergleichen (Karte) und Bestenlisten (Hall of Fame → Rekorde)."))))
}
