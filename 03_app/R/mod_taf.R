# =============================================================================
# mod_taf.R – Reiter „TAF“: Deutsche Meisterschaften, Teilnehmerfelder, Klassen & Altersgruppen,
# Sichtung & Einstieg (mod_sichtung.R). Alles Zählbare kommt live aus der Datenbank.
# =============================================================================

# ---- Startklassen und Altersgruppen: eine Zeile je Wettbewerb, heutige Namen ------------------
# Die Datenbank führt alte und neue Namen zusammen (00_helpers_build.R, harmonize_age/harmonize_class).
TAF_ZEILEN <- tibble::tribble(
  ~zeile, ~gruppe,
  "Junioren", "Nachwuchs",
  "Erwachsene 1 · S", "Erwachsene 1", "Erwachsene 1 · A", "Erwachsene 1", "Erwachsene 1 · B", "Erwachsene 1",
  "Erwachsene 1 · C", "Erwachsene 1", "Erwachsene 1 · D", "Erwachsene 1",
  "Hauptklasse", "Erwachsene 1", "Rising Star", "Erwachsene 1",
  "Erwachsene 2 · S", "Erwachsene 2", "Erwachsene 2 · A", "Erwachsene 2", "Erwachsene 2 · B", "Erwachsene 2", "Erwachsene 2 · ohne Klasse", "Erwachsene 2",
  "Erwachsene 3 · S", "Erwachsene 3", "Erwachsene 3 · A", "Erwachsene 3",
  "Kür", "Sonder", "Formation (Teams)", "Sonder")
taf_zeile <- function(s) dplyr::case_when(
  s$start_type == "Formation" ~ "Formation (Teams)", s$start_type == "Kür" ~ "Kür",
  s$start_type != "Paar" | s$level %in% c("Hobby/Breitensport", "Spaßturnier") ~ NA_character_,
  s$age_group %in% c("Junioren", "Kinder") ~ "Junioren",
  s$perf_class %in% "Rising Star" ~ "Rising Star",
  s$year <= 2001 & is.na(s$perf_class) ~ "Hauptklasse",
  s$age_group %in% c("Adult 1", "Adult 2", "Adult 3") & s$perf_class %in% c("D", "C", "B", "A", "S") ~ paste0(sub("Adult", "Erwachsene", s$age_group), " · ", s$perf_class),
  s$age_group %in% "Adult 2" ~ "Erwachsene 2 · ohne Klasse", TRUE ~ NA_character_)
# Wie hieß die Gruppe damals?
taf_damals <- function(zeile, jahr) dplyr::case_when(
  grepl("^Erwachsene 1", zeile) ~ ifelse(jahr <= 2001, "Starklasse", ifelse(jahr <= 2019, "Hauptgruppe", "Erwachsene")),
  grepl("^Erwachsene 2", zeile) ~ ifelse(jahr <= 2011, "Senioren", ifelse(jahr <= 2013, "Senioren / Hauptgruppe II", ifelse(jahr <= 2019, "Hauptgruppe II", "Erwachsene 2"))),
  grepl("^Erwachsene 3", zeile) ~ ifelse(jahr <= 2016, "Senioren", ifelse(jahr <= 2019, "Hauptgruppe III", "Erwachsene 3")),
  zeile == "Junioren" ~ ifelse(jahr <= 2016, "Schüler / Junioren", "Junioren"), TRUE ~ zeile)

# Übersicht Jahr × Wettbewerb als Farbfläche mit Zahl (x: zeile, year, n)
taf_matrix <- function(x, einheit = "Starts", leer = NULL) {
  zl <- TAF_ZEILEN$zeile[TAF_ZEILEN$zeile %in% x$zeile]; yr <- seq(min(x$year), max(x$year))
  z <- outer(zl, yr, Vectorize(function(a, b) { v <- x$n[x$zeile == a & x$year == b]; if (length(v)) v[1] else NA_real_ }))
  g <- expand.grid(i = seq_along(zl), j = seq_along(yr)); g$n <- z[cbind(g$i, g$j)]; g <- g[!is.na(g$n), ]
  mx <- max(g$n); dunkel <- g$n > 0.5 * mx
  hover <- outer(zl, yr, function(a, b) { d <- taf_damals(a, b); paste0("<b>", b, " · ", a, "</b>", ifelse(d != a, paste0("<br>damals: ", d), "")) })
  p <- plot_ly(x = yr, y = zl, z = z, customdata = hover, type = "heatmap", xgap = 2, ygap = 2, showscale = FALSE, hoverongaps = FALSE,
               colorscale = list(c(0, "#dfebfb"), c(0.25, "#93bdf0"), c(0.6, "#2a78d6"), c(1, "#0d3d7a")), zmin = 0, zmax = mx,
               hovertemplate = paste0("%{customdata}<br>%{z} ", einheit, "<extra></extra>"))
  an <- lapply(seq_len(nrow(g)), function(k) list(x = yr[g$j[k]], y = zl[g$i[k]], text = as.character(g$n[k]), showarrow = FALSE,
    font = list(size = 10, color = if (dunkel[k]) "#ffffff" else INK$primary)))
  gr <- TAF_ZEILEN$gruppe[match(zl, TAF_ZEILEN$zeile)]; br <- which(gr[-1] != gr[-length(gr)])
  plotly_base(p, annotations = c(an, leer), xaxis = list(title = "", dtick = 2, side = "top", showgrid = FALSE, zeroline = FALSE, fixedrange = TRUE),
    yaxis = list(title = "", autorange = "reversed", automargin = TRUE, showgrid = FALSE, type = "category", tickfont = list(size = 11), fixedrange = TRUE),
    shapes = lapply(br, function(b) list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = b - 0.5, y1 = b - 0.5, line = list(color = INK$axis, width = 1))),
    margin = list(l = 10, r = 10, t = 30, b = 10))
}

REGLEMENT_PHASEN <- tibble::tribble(
  ~Zeit, ~Startklassen, ~Altersgruppen, ~`Was sich änderte`,
  "1998–2001", "Rising Star · Hauptklasse · Starklasse", "eine", "Einteilung über Sichtungsrunden.",
  "2002–2005", "D · C · B · A · S", "eine", "Leistungsklassen mit Aufstieg lösen die drei Namen ab.",
  "2006–2011", "Hauptgruppe D–S, Senioren B · A, ab 2011 auch S", "Schüler · Hauptgruppe · Senioren", "Zweite Altersgruppe: Senioren, laut Reglement 2011 ein Partner ab 39, der andere ab 35. Ab 2007 tanzt der Nachwuchs (bis 18) ohne Leistungsklassen.",
  "2012–2015", "Hauptgruppe D–S, Hauptgruppe II B · A · S", "Schüler · Hauptgruppe · Hauptgruppe II", "Aus Senioren wird Hauptgruppe II. 2015 wird die D-Klasse ausgesetzt und kommt nicht wieder.",
  "2016", "Hauptgruppe B · A · S, Hauptgruppe II A · S, Senioren A · S", "Schüler · Hauptgruppe · II · Senioren", "Dritte Altersgruppe unter dem alten Namen Senioren. C-Klasse und Hauptgruppe II B pausieren ein Jahr, dafür gibt es Rising Star für Einsteiger. Dreifachstarts sind möglich.",
  "2017–2019", "Hauptgruppe C–S, II B · A · S, III A · S", "Junioren · Hauptgruppe · II · III", "C und Hauptgruppe II B kehren zurück. Aus Senioren wird Hauptgruppe III, aus Schülern werden Junioren.",
  "seit 2020", "Erwachsene C–S, Erwachsene 2 B · A · S, Erwachsene 3 A · S", "Junioren · Erwachsene · 2 · 3", "Nur neue Namen, gleiche Klassen. Alter laut Reglement 2026 und 2027: Erwachsene ab 17, Erwachsene 2 ab 31, Erwachsene 3 ab 50.")
REGLEMENT_REGELN <- tibble::tribble(
  ~Regel, ~`2003`, ~`2005`, ~`2011`, ~`2015 / 2016`, ~`2026 / 2027`,
  "Aufstieg B → A", "3 Platzierungen + 90 Punkte", "3 + 150", "4 + 200 oder 600 Punkte", "4 + 125 oder 300", "5 + 150 oder 400 (alle Klassen gleich)",
  "Aufstieg A → S", "3 (Plätze 1–3) + 75", "3 (Plätze 1–3) + 180", "5 + 250 oder 800", "5 + 150 oder 400", "5 + 150 oder 400",
  "Direktaufstieg", "DM: Platz 1 und 2 in A und B", "DM: 1 und 2 in A und B, Deutschland Cup: 1 und 2 in C und D", "dazu German Masters und Senioren", "wie 2011", "nur noch der Sieger der DM",
  "Ranglistenpunkte", "1 je geschlagenem Paar, S mit Platzpunkten", "überregional 2 (max. 50), regional 1 (max. 25)", "dazu Mindestpunkte nach Platz", "regional weniger Mindestpunkte", "wie 2015",
  "DM-Qualifikation", "beste 6 je Region + 6 beim Deutschland Cup + 3 über die Liste", "wie 2003", "beste 4 je Region + 4 bei Deutschland Cup und German Masters + 1", "mindestens 3 Turniere, beste 3 je Region + 3 + 3", "mindestens 3 Turniere, beste 3 je Gebietsmeisterschaft + 3, Titelverteidiger gesetzt",
  "Doppelstart", "nicht geregelt", "nicht geregelt", "auch in der Hauptgruppe möglich, aber nur eine S-Klasse", "S in mehreren Altersgruppen erlaubt, 2016 bis zu drei Starts", "wie 2016, S-Doppelstarter brauchen zwei verschiedene Küren",
  "Sichtung", "nur auf Antrag", "Pflicht für neue Paare", "auch nach 1 Jahr Pause, getanzt wie C", "nach 2 Saisons Pause, getanzt wie B", "nach 2 Saisons Pause, Slow und Quick je 1 Minute")

# ---- Deutsche Meisterschaften ---------------------------------------------------------------------
DM_TITEL <- c("S1" = "Erwachsene 1 S", "S2" = "Erwachsene 2 S", "S3" = "Erwachsene 3 S", "Kür" = "Kür", "Formation" = "Formation", "Junioren" = "Junioren")
# Jahre ohne (vollständige) Ergebnisse
DM_LUECKEN <- tibble::tribble(
  ~jahr, ~ort, ~text,
  2020L, NA, "ausgefallen (Corona)",
  2000L, NA, "Ergebnis bisher nicht gefunden",
  1997L, NA, "rund 15 Paare, Ergebnis nicht überliefert",
  1993L, "Limburg", "1993 bis 1996: erste Meisterschaften, Ergebnisse nicht überliefert")

dm_daten <- function(db) {
  s <- db$starts |> dplyr::filter(federation == "TAF", event_code == "DM", start_type %in% c("Paar", "Kür", "Formation"), !grepl("team_membership", record_origin))
  s$zeile <- taf_zeile(s)
  s$titel <- dplyr::case_when(s$start_type != "Paar" ~ s$start_type, s$perf_class %in% "S" ~ unname(c("Adult 1" = "S1", "Adult 2" = "S2", "Adult 3" = "S3")[s$age_group]),
                              s$age_group %in% c("Junioren", "Kinder") ~ "Junioren", TRUE ~ NA_character_)
  s$team <- ifelse(s$start_type == "Formation", sub("\\s*/\\s*\\d+$", "", s$pair_label), s$pair_label)
  s
}
.dm_wort <- function(n, ein, viele) paste0(n, " ", if (n == 1) ein else viele)
.dm_kurz <- function(p) vapply(strsplit(p, " / ", fixed = TRUE), function(t) { n <- sub(".* ", "", t); paste(unique(n), collapse = " / ") }, "")

# Kennzahlen „Wie wird man Deutscher Meister?“ (nur Paartitel S1–S3 und Kür)
dm_wege <- function(db, dm) {
  w <- dm |> dplyr::filter(win, titel %in% c("S1", "S2", "S3", "Kür"))
  paar <- db$starts |> dplyr::filter(federation == "TAF", start_type %in% c("Paar", "Kür"))
  # Titelverteidigung: Vorjahressieger (letzte ausgetragene DM) wieder im selben Feld?
  tv <- do.call(rbind, lapply(split(w, w$titel), function(x) { x <- x[order(x$year), ]; if (nrow(x) < 2) return(NULL)
    do.call(rbind, lapply(2:nrow(x), function(i) { da <- x$pair_id[i - 1] %in% dm$pair_id[dm$titel %in% x$titel[i] & dm$year == x$year[i]]
      data.frame(titel = x$titel[i], year = x$year[i], da = if (x$year[i] == 2001) NA else da, ok = da && x$pair_id[i - 1] == x$pair_id[i]) })) }))
  # Favorit: höchste Elo-Zahl im Feld vor der DM
  e <- db$elo[order(db$elo$event_date), c("pair_id", "event_date", "elo_after")]; e <- split(e, e$pair_id)
  vor <- function(p, d) { z <- e[[p]]; z <- z$elo_after[z$event_date < d]; if (length(z)) z[length(z)] else NA_real_ }
  fav <- do.call(rbind, lapply(seq_len(nrow(w)), function(i) { if (w$titel[i] == "Kür") return(NULL); f <- dm[dm$titel %in% w$titel[i] & dm$year == w$year[i], ]
    if (nrow(f) < 3) return(NULL); v <- vapply(f$pair_id, vor, 1, d = w$event_date[i]); if (all(is.na(v))) return(NULL)
    r <- rank(-ifelse(is.na(v), 0, v), ties.method = "min")[match(w$pair_id[i], f$pair_id)]; data.frame(titel = w$titel[i], year = w$year[i], paar = w$pair_label[i], rang = r, feld = nrow(f)) }))
  # Weg zum ersten Titel
  erst <- w |> dplyr::filter(titel != "Kür") |> dplyr::arrange(year) |> dplyr::distinct(pair_id, .keep_all = TRUE)
  erst$start <- vapply(erst$pair_id, function(p) min(paar$year[paar$pair_id == p], na.rm = TRUE), 1)
  erst$dms <- mapply(function(p, y) length(unique(dm$year[dm$pair_id == p & dm$year < y])), erst$pair_id, erst$year)
  erst$unten <- mapply(function(p, y) any(dm$pair_id == p & dm$year < y & dm$win %in% TRUE & dm$perf_class %in% c("D", "C", "B", "A")), erst$pair_id, erst$year)
  # Saison: DM + Deutschland Cup + German Masters + Gebietsmeisterschaft in derselben S-Klasse gewonnen
  sai <- paar |> dplyr::filter(win, start_type == "Paar", perf_class %in% "S") |>
    dplyr::mutate(a = dplyr::case_when(event_code == "DM" ~ "DM", event_code == "DC" ~ "DC", event_code == "GM" ~ "GM", TRUE ~ NA_character_), g = !is.na(title_regions))
  sl <- sai |> dplyr::group_by(pair_id, pair_label, year, age_group) |> dplyr::summarise(DM = any(a %in% "DM"), DC = any(a %in% "DC"), GM = any(a %in% "GM"), GE = any(g), .groups = "drop") |> dplyr::filter(DM)
  doppel <- w |> dplyr::group_by(pair_id, pair_label, year) |> dplyr::summarise(n = dplyr::n(), t = paste(unname(DM_TITEL[titel]), collapse = " + "), .groups = "drop") |> dplyr::filter(n > 1) |> dplyr::arrange(year)
  list(tv = tv, fav = fav, erst = erst, saison = sl, doppel = doppel)
}

dm_ui <- function(ns) shiny::tagList(
  shiny::uiOutput(ns("dm_kpis")),
  bslib::card(full_screen = TRUE, bslib::card_header("Alle Deutschen Meister"),
    shiny::uiOutput(ns("dm_meister")),
    note("Deutscher Meister ist nur der Sieger der höchsten Klasse. Hochgestellt: der wievielte Titel in dieser Spalte. Formation gibt es seit 2008, Kür seit 2010, ",
         "Erwachsene 2 S seit 2011, Erwachsene 3 S seit 2016. Junioren gewinnen ihre Wertung bei der DM. 2012 waren Kür und Formation ausgeschrieben, ein Ergebnis gibt es nicht.")),
  bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, xl = c(6, 6)),
    bslib::card(full_screen = TRUE, bslib::card_header("Wie viele tanzen mit? Starts je DM"), plotlyOutput(ns("dm_starts"), height = "380px"),
      note("Starts zählen Doppelstarts mit, die Raute zeigt verschiedene Paare. Ohne Formationen. Für 2000 fehlt das Ergebnis, 2020 fiel die DM aus.")),
    bslib::card(full_screen = TRUE, bslib::card_header("Neu dabei oder wieder dabei?"), plotlyOutput(ns("dm_neu"), height = "380px"),
      note("Paare, die zum ersten Mal bei einer DM antreten. Die Ergebnisse beginnen 1998, deshalb startet der Vergleich 2003."))),
  bslib::card(full_screen = TRUE, bslib::card_header("Feldgrößen je Klasse"), shiny::div(class = "df-breit", plotlyOutput(ns("dm_matrix"), height = "470px"))),
  bslib::card(bslib::card_header("Wie wird man Deutscher Meister?"), shiny::uiOutput(ns("dm_wege"))),
  bslib::card(full_screen = TRUE, bslib::card_header("Ewige DM-Tabelle der Paare"), DTOutput(ns("dm_paare")),
    note("Titel = S-Klassen und Kür. Klassensieg = Sieg in A, B, C, D, Hauptklasse oder Rising Star bei einer DM.")),
  bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, xl = c(7, 5)),
    bslib::card(bslib::card_header("Vereine und Tanzschulen bei der DM"), DTOutput(ns("dm_vereine"))),
    bslib::card(bslib::card_header("Nach Bundesland des Vereins"), DTOutput(ns("dm_laender")),
      note("Nur Starts mit bekanntem Vereinsort. Die Quote erscheint ab 20 Starts."))))

dm_server <- function(output, db, pair_link) {
  dm <- shiny::reactive(dm_daten(db))
  p_dm <- shiny::reactive(dm() |> dplyr::filter(start_type %in% c("Paar", "Kür")))
  wege <- shiny::reactive(dm_wege(db, dm()))
  output$dm_kpis <- shiny::renderUI({
    d <- p_dm(); t <- d |> dplyr::filter(win, titel %in% c("S1", "S2", "S3", "Kür")) |> dplyr::count(pair_id, pair_label, sort = TRUE)
    j <- d |> dplyr::group_by(year) |> dplyr::summarise(p = dplyr::n_distinct(pair_id), .groups = "drop") |> dplyr::arrange(dplyr::desc(p))
    st <- d |> dplyr::group_by(pair_id, pair_label) |> dplyr::summarise(n = dplyr::n_distinct(year), .groups = "drop") |> dplyr::arrange(dplyr::desc(n))
    k <- st[st$n == st$n[1], ]
    bslib::layout_columns(fill = FALSE, col_widths = bslib::breakpoints(sm = 6, lg = c(3, 3, 3, 3)),
      kpi("Meisterschaften mit Ergebnis", dplyr::n_distinct(d$year), paste0("von 1998 bis ", max(d$year), ", erste DM 1993 in Limburg")),
      kpi("Meiste Paare", j$p[1], paste0(j$year[1], ", zuletzt ", j$p[j$year == max(j$year)], " (", max(j$year), ")")),
      kpi("Rekordmeister", paste0(t$n[1], " Titel"), paste0(.dm_kurz(t$pair_label[1]), ", S-Klasse und Kür")),
      kpi("Meiste Teilnahmen", paste0(st$n[1], " Jahre"), paste(.dm_kurz(utils::head(k$pair_label, 2)), collapse = " und ")))
  })
  output$dm_meister <- shiny::renderUI({
    w <- dm() |> dplyr::filter(win, !is.na(titel)) |> dplyr::arrange(year)
    w <- w |> dplyr::mutate(key = ifelse(start_type == "Formation", team, pair_id)) |> dplyr::group_by(titel, key) |> dplyr::mutate(nr = dplyr::row_number()) |> dplyr::ungroup()
    ort <- dm() |> dplyr::distinct(year, event_date, city, start_type) |> dplyr::filter(!is.na(city)) |> dplyr::mutate(haupt = start_type == "Paar")
    ja <- sort(unique(c(w$year, DM_LUECKEN$jahr)), decreasing = TRUE); tz <- names(DM_TITEL)
    zelle <- function(x) if (!nrow(x)) shiny::span(class = "text-muted", "–") else shiny::tagList(lapply(seq_len(nrow(x)), function(i)
      shiny::tagList(if (i > 1) shiny::tags$br(), if (grepl("^PAIR_", x$pair_id[i])) pair_link(x$pair_id[i], .dm_kurz(x$team[i])) else x$team[i],
                     if (x$nr[i] > 1) shiny::tags$sup(class = "text-muted", x$nr[i]))))
    shiny::div(class = "df-htab-wrap", shiny::tags$table(class = "table table-sm df-htab df-dm",
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Jahr"), shiny::tags$th("Ort"), lapply(DM_TITEL, shiny::tags$th))),
      shiny::tags$tbody(lapply(ja, function(y) {
        l <- DM_LUECKEN[DM_LUECKEN$jahr == y, ]
        if (nrow(l)) return(shiny::tags$tr(class = "df-dm-leer", shiny::tags$td(y), shiny::tags$td(dplyr::coalesce(l$ort, "–")), shiny::tags$td(colspan = length(tz), l$text)))
        o <- ort[ort$year == y, ]; h <- unique(o$city[o$haupt]); so <- setdiff(unique(o$city[!o$haupt]), h)
        shiny::tags$tr(shiny::tags$td(y), shiny::tags$td(if (length(h)) paste(h, collapse = ", ") else "nicht bekannt", if (length(so)) shiny::span(class = "text-muted", title = "Kür und/oder Formation", paste0(" · ", paste(so, collapse = ", ")))),
          lapply(tz, function(t) shiny::tags$td(zelle(w[w$year == y & w$titel == t, ])))) }))))
  })
  output$dm_starts <- renderPlotly({
    d <- p_dm() |> dplyr::mutate(g = dplyr::case_when(start_type == "Kür" ~ "Kür", age_group %in% c("Junioren", "Kinder") ~ "Junioren", TRUE ~ sub("Adult", "Erwachsene", age_group)))
    col <- c("Erwachsene 1" = SERIES_COL[["Adult 1"]], "Erwachsene 2" = SERIES_COL[["Adult 2"]], "Erwachsene 3" = SERIES_COL[["Adult 3"]], "Junioren" = SERIES_COL[["Junioren"]], "Kür" = SERIES_COL[["Sonder: Kür"]])
    x <- d |> dplyr::count(year, g); v <- d |> dplyr::group_by(year) |> dplyr::summarise(p = dplyr::n_distinct(pair_id), .groups = "drop")
    p <- plot_ly()
    for (k in intersect(names(col), unique(x$g))) p <- p |> add_bars(data = x[x$g == k, ], x = ~year, y = ~n, name = k, marker = list(color = col[[k]], line = list(color = INK$surface, width = 1.5)),
      hovertemplate = paste0("%{x} · ", k, ": %{y} Starts<extra></extra>"))
    p <- p |> add_markers(data = v, x = ~year, y = ~p, name = "verschiedene Paare", marker = list(symbol = "diamond", size = 9, color = INK$primary, line = list(color = INK$surface, width = 1.5)), hovertemplate = "%{x}: %{y} verschiedene Paare<extra></extra>")
    plotly_base(p, barmode = "stack", bargap = 0.2, xaxis = list(title = "", dtick = 2), yaxis = list(title = "Starts", gridcolor = INK$grid), legend = list(orientation = "h", y = -0.12, traceorder = "normal"), margin = list(t = 10))
  })
  output$dm_neu <- renderPlotly({
    d <- p_dm() |> dplyr::distinct(pair_id, year) |> dplyr::group_by(pair_id) |> dplyr::mutate(neu = year == min(year)) |> dplyr::ungroup() |> dplyr::filter(year >= 2003) |>
      dplyr::group_by(year) |> dplyr::summarise(neu = sum(neu), alt = dplyr::n() - neu, .groups = "drop") |> dplyr::mutate(q = round(100 * neu / (neu + alt)))
    p <- plot_ly() |> add_bars(data = d, x = ~year, y = ~neu, name = "zum ersten Mal", marker = list(color = PAL[["blue"]], line = list(color = INK$surface, width = 1.5)), customdata = ~q,
        hovertemplate = "%{x}: %{y} Paare zum ersten Mal (%{customdata} %)<extra></extra>") |>
      add_bars(data = d, x = ~year, y = ~alt, name = "schon einmal dabei", marker = list(color = "#c9dcf5", line = list(color = INK$surface, width = 1.5)), hovertemplate = "%{x}: %{y} Paare schon einmal dabei<extra></extra>")
    plotly_base(p, barmode = "stack", bargap = 0.2, xaxis = list(title = "", dtick = 2), yaxis = list(title = "Paare", gridcolor = INK$grid), legend = list(orientation = "h", y = -0.12, traceorder = "normal"), margin = list(t = 10))
  })
  output$dm_matrix <- renderPlotly({
    x <- dm() |> dplyr::filter(!is.na(zeile)) |> dplyr::group_by(zeile, year) |> dplyr::summarise(n = max(dplyr::n(), field_size, na.rm = TRUE), .groups = "drop")
    taf_matrix(x, "am Start")
  })
  output$dm_wege <- shiny::renderUI({
    z <- wege(); z$tv <- z$tv[!is.na(z$tv$da), ]; tv <- z$tv[z$tv$da, ]; f <- z$fav; e <- z$erst; s <- z$saison; slam <- s[s$DC & s$GM & s$GE, ]; drei <- s[(s$DC + s$GM + s$GE) >= 2, ]
    liste <- function(d) paste(vapply(split(d, factor(d$pair_label, unique(d$pair_label))), function(x) paste0(.dm_kurz(x$pair_label[1]), " (", paste(sort(unique(x$year)), collapse = ", "), ")"), ""), collapse = " · ")
    aussen <- f[order(-f$rang), ][1, ]; sofort <- e[e$dms == 0, ]; lang <- e[which.max(e$dms), ]
    pz <- function(a, b) paste0(round(100 * a / b), " %")
    e98 <- e[e$start > 1998, ]; nq <- p_dm() |> dplyr::distinct(pair_id, year) |> dplyr::group_by(pair_id) |> dplyr::mutate(neu = year == min(year)) |> dplyr::ungroup() |> dplyr::filter(year >= 2003)
    zeile <- function(t, w, ...) shiny::tags$li(shiny::tags$b(paste0(t, ":")), " ", w, shiny::span(class = "text-muted", " ", ...))
    shiny::tags$ul(class = "df-fakten",
      zeile("Titel verteidigen", paste0("In ", sum(tv$ok), " von ", nrow(tv), " Fällen (", pz(sum(tv$ok), nrow(tv)), ") gewinnt der Vorjahressieger wieder, wenn er antritt."),
            paste0("In ", sum(!z$tv$da), " Fällen trat er in dieser Klasse nicht mehr an.")),
      zeile("Favoriten", paste0("In ", sum(f$rang == 1), " von ", nrow(f), " S-Finals (", pz(sum(f$rang == 1), nrow(f)), ") gewinnt das Paar mit der höchsten Elo-Zahl im Feld."),
            paste0("Größte Überraschung: ", .dm_kurz(aussen$paar), " ", aussen$year, ", vorher nur Nummer ", aussen$rang, " von ", aussen$feld, ".")),
      zeile("Weg zum ersten S-Titel", paste0("Im Mittel ", format(stats::median(e98$year - e98$start), decimal.mark = ","), " Jahre nach dem ersten gemeinsamen Turnier, nach ", format(stats::median(e$dms), decimal.mark = ","), " früheren DM-Teilnahmen."),
            paste0(nrow(sofort), " von ", nrow(e), " Paaren gewannen gleich bei ihrer ersten DM. Am meisten Geduld: ", .dm_kurz(lang$pair_label), " mit ", lang$dms, " Anläufen.")),
      zeile("Von unten nach oben", paste0(sum(e$unten), " von ", nrow(e), " S-Meistern hatten vorher bei einer DM eine niedrigere Klasse gewonnen"), paste0("(", paste(.dm_kurz(e$pair_label[e$unten]), collapse = ", "), ").")),
      zeile("Nachwuchs", paste0("Im Schnitt sind ", pz(sum(nq$neu), nrow(nq)), " der Paare zum ersten Mal bei einer DM dabei."), paste0("Zuletzt ", max(nq$year), ": ", pz(sum(nq$neu[nq$year == max(nq$year)]), sum(nq$year == max(nq$year))), ".")),
      zeile("Perfekte Saison", if (nrow(slam)) paste0(liste(slam), ".") else "bisher niemand.", "DM, Deutschland Cup, German Masters und Gebietsmeisterschaft in einem Jahr in derselben S-Klasse gewonnen."),
      zeile("Zwei Titel bei einer DM", if (nrow(z$doppel)) paste0(paste0(.dm_kurz(z$doppel$pair_label), " ", z$doppel$year, " (", z$doppel$t, ")", collapse = " · "), ".") else "bisher niemand.", "Gleiches Jahr, gleiches Paar."))
  })
  output$dm_paare <- renderDT({
    d <- p_dm() |> dplyr::mutate(t = win %in% TRUE & titel %in% c("S1", "S2", "S3", "Kür"), kl = win %in% TRUE & !t & !titel %in% "Junioren")
    x <- d |> dplyr::group_by(pair_id) |> dplyr::summarise(Paar = dplyr::first(pair_label), Titel = sum(t), Podien = sum(podium, na.rm = TRUE), Klassensiege = sum(kl), Jahre = dplyr::n_distinct(year), Starts = dplyr::n(),
      von = min(year), bis = max(year), Titeljahre = paste(unlist(lapply(split(year[t], factor(titel[t], names(DM_TITEL))), function(y) if (length(y)) paste(sort(y), collapse = ", "))), collapse = " · "),
      w = paste(unique(titel[t][order(match(titel[t], names(DM_TITEL)))]), collapse = " · "), .groups = "drop") |>
      dplyr::filter(Jahre >= 2 | Titel > 0 | Klassensiege > 0) |> dplyr::arrange(dplyr::desc(Titel), dplyr::desc(Podien), dplyr::desc(Jahre), dplyr::desc(Starts)) |>
      dplyr::transmute(Paar, Titel, Podien, Klassensiege, `DM-Jahre` = Jahre, Starts, Zeitraum = ifelse(von == bis, von, paste0(von, "–", bis)), `Titel in` = w, Titeljahre)
    datatable(x, rownames = FALSE, options = list(dom = "ftip", pageLength = 15, scrollX = TRUE, language = DT_DE))
  })
  output$dm_vereine <- renderDT({
    d <- dm() |> dplyr::filter(!is.na(club)) |> dplyr::mutate(t = win %in% TRUE & titel %in% c("S1", "S2", "S3", "Kür", "Formation"))
    d |> dplyr::group_by(Verein = club) |> dplyr::summarise(Titel = sum(t), Podien = sum(podium, na.rm = TRUE), Paare = dplyr::n_distinct(pair_id[start_type != "Formation"]), Starts = dplyr::n(), `DM-Jahre` = dplyr::n_distinct(year), .groups = "drop") |>
      dplyr::arrange(dplyr::desc(Titel), dplyr::desc(Podien), dplyr::desc(Starts)) |> datatable(rownames = FALSE, options = list(dom = "ftip", pageLength = 12, scrollX = TRUE, language = DT_DE))
  })
  output$dm_laender <- renderDT({
    d <- p_dm() |> dplyr::filter(!is.na(home_bundesland)) |> dplyr::mutate(t = win %in% TRUE & titel %in% c("S1", "S2", "S3", "Kür"))
    d |> dplyr::group_by(Bundesland = home_bundesland) |> dplyr::summarise(Titel = sum(t), Podien = sum(podium, na.rm = TRUE), Starts = dplyr::n(), `Podien je 100 Starts` = if (dplyr::n() >= 20) round(100 * sum(podium, na.rm = TRUE) / dplyr::n()) else NA_real_, .groups = "drop") |>
      dplyr::arrange(dplyr::desc(Titel), dplyr::desc(Podien)) |> datatable(rownames = FALSE, options = list(dom = "t", pageLength = 20, scrollX = TRUE, language = DT_DE))
  })
}

# ---- Reiter ------------------------------------------------------------------------------------------
mod_taf_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::navset_card_underline(
    bslib::nav_panel("Deutsche Meisterschaften", dm_ui(ns)),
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
               "2020/21: Corona. Vor 2008 aus Archiven, 2005–2007 lückenhaft. Turniere, deren Ergebnisseite bei der TAF nicht mehr abrufbar ist (2009–2015), ",
               "sind aus den Ranglisten berechnet; einzelne Klassen können dort fehlen.")),
        bslib::card(full_screen = TRUE, bslib::card_header("Teilnehmer je Turnier und Jahr"), plotlyOutput(ns("tf_plot"), height = "420px")),
        bslib::card(bslib::card_header("Werte"), DTOutput(ns("tf_table"))))),
    bslib::nav_panel("Klassen & Altersgruppen",
      bslib::card(full_screen = TRUE, bslib::card_header("Starts je Klasse und Jahr bei TAF-Turnieren"), shiny::div(class = "df-breit", plotlyOutput(ns("kl_matrix"), height = "560px")),
        note("Alte und neue Namen stehen in einer Zeile: Hauptgruppe = Erwachsene 1, Senioren bis 2013 und Hauptgruppe II = Erwachsene 2, Senioren 2016 und Hauptgruppe III = Erwachsene 3, ",
             "Starklasse = S, Schüler = Junioren. Der damalige Name erscheint beim Antippen. Ohne Hobby- und Spaßwertungen.")),
      bslib::card(bslib::card_header("Das System in sieben Schritten"), shiny::uiOutput(ns("kl_phasen")),
        note("Aus den Reglements 2003, 2005, 2011, 2015, 2016, 2026 und 2027, die Jahre dazwischen aus den Ergebnislisten.")),
      bslib::card(bslib::card_header("Wichtige Regeln im Vergleich"), shiny::uiOutput(ns("kl_regeln")),
        note("Platzierung = Finale mit mindestens der Hälfte des Feldes hinter sich. Für 2004, 2006–2010, 2012–2014 und 2017–2025 liegt kein Reglement vor."))),
    bslib::nav_panel("Sichtung & Einstieg", sichtung_ui(ns)))
}

mod_taf_server <- function(id, db, parent_session = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    pair_link <- function(pid, label) shiny::tags$a(href = "#", class = "df-pairlink", title = "Paaranalyse öffnen",
      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;", session$ns("goto_pair"), pid), label)
    shiny::observeEvent(input$goto_pair, if (!is.null(parent_session)) {
      shiny::updateSelectizeInput(parent_session, "pair-pair", choices = db$pair_choices, selected = input$goto_pair, server = TRUE)
      bslib::nav_select("nav", "Paare", session = parent_session) })
    dm_server(output, db, pair_link)
    sichtung_server(output, db)              # mod_sichtung.R

    # ---- Klassen & Altersgruppen ----
    output$kl_matrix <- renderPlotly({
      s <- db$starts |> dplyr::filter(federation == "TAF", !grepl("team_membership", record_origin)); s$zeile <- taf_zeile(s)
      taf_matrix(s |> dplyr::filter(!is.na(zeile)) |> dplyr::count(zeile, year))
    })
    output$kl_phasen <- shiny::renderUI(html_table(REGLEMENT_PHASEN, wrap = names(REGLEMENT_PHASEN)[-1], wrap_min = "13rem"))
    output$kl_regeln <- shiny::renderUI(html_table(REGLEMENT_REGELN, wrap = names(REGLEMENT_REGELN)[-1], wrap_min = "10.5rem"))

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
  })
}
