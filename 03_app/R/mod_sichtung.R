# =============================================================================
# mod_sichtung.R – Sichtung & Einstieg: In welcher Klasse fangen Paare an?
# Die TAF veröffentlicht Sichtungsrunden fast nie. Gezeigt wird deshalb die erste erfasste Startklasse eines
# Paares – sie ist das Ergebnis der Sichtung. Gilt für neue Paare, Partnerwechsel und Rückkehr nach Pause.
# Wird im Reiter „Geschichte“ eingebunden (gleicher Namensraum).
# =============================================================================
SI_AB <- 2017                                    # seitdem durchgehend die heutigen Klassen C/B/A/S (D endet 2014, 2016 ohne C); frühere Starts zählen nur als Vorgeschichte
SI_KL <- c("D", "C", "B", "A", "S")               # D nur für „Klasse vorher“
SI_COL <- c(D = "#c9dcf5", C = "#93bdf0", B = "#5b9be6", A = "#2a78d6", S = "#0d3d7a")
SI_AG <- c("Adult 1" = "Erwachsene 1", "Adult 2" = "Erwachsene 2", "Adult 3" = "Erwachsene 3 / Senioren")
SI_ART <- c("Zwei Neulinge", "Partnerwechsel", "Rückkehr nach Pause")

# Gleiches Paar, verschieden geschrieben (Suchmuster → führendes Paar). Entfällt, sobald die Datenbank sie zusammenführt.
SI_GLEICH <- list(c("^PAIR_lukas[cz]_mikolaje(bs|ws)k", "Lukasz Mikolajewski", "Magdalena Mikolajewska"), c("ecki_|eckhard_may|may_eck", "Petra Lahnstein", "Eckhard May"),
  c("ganser.*wulfho|wulfho.*ganser", "Lorenz Ganser", "Elisa Wulfhorst"), c("beck.*kowolik|kowolik.*beck", "Albert Kowolik", "Bärbel Beck"),
  c("herzog_(heidi|heidrun|frank).*herzog|(heidi|heidrun|frank)_herzog", "Frank Herzog", "Heidrun Herzog"), c("alfred_stefani.*luise|luise.*alfred_stefani", "Alfred Stefani", "Marie-Luise Stefani"))
.si_gleich <- function(s) {
  for (g in SI_GLEICH) {
    i <- which(grepl(g[1], s$pair_id) & (grepl(sub(" .*", "", g[2]), s$person_1) | grepl(sub(" .*", "", g[2]), s$person_2) | grepl("^Lukas", g[2])))
    if (!length(i)) next
    h <- i[s$person_1[i] == g[2] & s$person_2[i] == g[3] | s$person_1[i] == g[3] & s$person_2[i] == g[2]][1]
    if (is.na(h)) next
    for (sp in c("pair_id", "pair_label", "person_1_id", "person_1", "person_2_id", "person_2")) s[[sp]][i] <- s[[sp]][h]
  }
  s
}

sichtung_daten <- function(db) {
  alt <- db$starts$pair_id; db$starts <- .si_gleich(db$starts)
  neu_id <- db$starts$pair_id[match(db$ranglisten$pair_id, alt)]; db$ranglisten$pair_id <- dplyr::coalesce(neu_id, db$ranglisten$pair_id)
  taf <- db$starts |> dplyr::filter(federation == "TAF", grepl("^PAIR_", pair_id), !is.na(event_date))
  x <- taf |> dplyr::filter(start_type == "Paar", perf_class %in% SI_KL, age_group %in% names(SI_AG)) |>
    dplyr::mutate(k = match(perf_class, SI_KL)) |>
    # ohne Vornamen lässt sich nicht sagen, ob jemand neu ist
    dplyr::filter(grepl("\\S\\s+\\S", person_1), grepl("\\S\\s+\\S", person_2))
  # ein Eintrag je Paar und Turnier: höchste Klasse des Tages
  t <- x |> dplyr::arrange(pair_id, event_date, dplyr::desc(k), age_order) |> dplyr::distinct(pair_id, event_date, .keep_all = TRUE)
  # aktive Saisons: TAF- und IDO-Starts jeder Art und Ranglisteneinträge (schließt Lücken nicht abrufbarer Turniere)
  akt <- dplyr::bind_rows(db$starts |> dplyr::filter(federation %in% c("TAF", "IDO")) |> dplyr::distinct(pair_id, year), db$ranglisten |> dplyr::distinct(pair_id, year)) |> dplyr::distinct()
  aj <- split(akt$year, akt$pair_id)
  taf_j <- split(taf$year, taf$pair_id); erste_saison <- vapply(taf_j, min, 1)
  # erster Start jeder Person (jede Wertung, auch Archiv und IDO)
  alle <- db$starts |> dplyr::filter(start_type %in% c("Paar", "Kür"), !is.na(event_date))
  pe <- dplyr::bind_rows(alle |> dplyr::transmute(pid = person_1_id, event_date, k = match(perf_class, SI_KL)),
                         alle |> dplyr::transmute(pid = person_2_id, event_date, k = match(perf_class, SI_KL))) |> dplyr::filter(!is.na(pid))
  pe <- split(pe[c("event_date", "k")], pe$pid)
  frueher <- function(pid, d) { z <- pe[[as.character(pid)]]; if (is.null(z)) return(c(0, NA)); z <- z[z$event_date < d, ]
    c(nrow(z), if (any(!is.na(z$k))) max(z$k, na.rm = TRUE) else NA) }
  neu <- t |> dplyr::group_by(pair_id) |> dplyr::slice(1) |> dplyr::ungroup() |>
    dplyr::filter(year >= SI_AB, erste_saison[pair_id] >= year)
  v <- lapply(seq_len(nrow(neu)), function(i) rbind(frueher(neu$person_1_id[i], neu$event_date[i]), frueher(neu$person_2_id[i], neu$event_date[i])))
  neu$art <- vapply(v, function(m) if (sum(m[, 1]) == 0) SI_ART[1] else SI_ART[2], "")
  neu$vorher <- vapply(v, function(m) if (all(is.na(m[, 2]))) NA_real_ else max(m[, 2], na.rm = TRUE), 1)
  neu$pause <- NA_real_
  # Rückkehr desselben Paares nach mindestens zwei ausgelassenen Saisons
  rk <- t |> dplyr::group_by(pair_id) |> dplyr::mutate(vorher = dplyr::lag(k), letzte = dplyr::lag(year)) |> dplyr::ungroup() |>
    dplyr::filter(!is.na(letzte), year - letzte > 2, year >= SI_AB)
  rk$pause <- mapply(function(p, a, b) { j <- aj[[p]]; b - max(j[j < b]) - 1 }, rk$pair_id, rk$letzte, rk$year)
  rk <- rk |> dplyr::filter(pause >= 2) |> dplyr::mutate(art = SI_ART[3], corona = pause == 2 & year == 2022)
  neu$corona <- FALSE
  hoch <- x |> dplyr::group_by(pair_id) |> dplyr::summarise(hoch = max(k), n = dplyr::n_distinct(event_date), .groups = "drop")
  s1 <- x |> dplyr::filter(k == 5) |> dplyr::group_by(pair_id) |> dplyr::summarise(s_datum = min(event_date), .groups = "drop")
  dplyr::bind_rows(neu, rk) |> dplyr::left_join(hoch, by = "pair_id") |> dplyr::left_join(s1, by = "pair_id") |>
    dplyr::select(pair_id, pair_label, person_1_id, person_1, person_2_id, person_2, event_date, year, event_title, age_group, perf_class, k,
                  place_num, field_size, art, vorher, pause, corona, hoch, n, s_datum) |> dplyr::arrange(event_date)
}

sichtung_ui <- function(ns) shiny::tagList(
  note("Wo fangen Paare an? Neue Paare, Paare nach einem Partnerwechsel und Rückkehrer nach zwei Saisons Pause werden gesichtet. ",
       "Die TAF veröffentlicht diese Runden fast nie, deshalb zählt hier die ", shiny::tags$b("erste erfasste Startklasse"), paste0(" ab ", SI_AB, ", "), "seit es durchgehend die heutigen Klassen C, B, A und S gibt. Einzelne Turniere fehlen in der Datenbank, der wahre Einstieg kann also etwas früher liegen."),
  shiny::uiOutput(ns("si_kpis")),
  bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
    bslib::card(full_screen = TRUE, bslib::card_header("In welche Klasse? Einstieg nach Altersgruppe und Vorgeschichte"), plotlyOutput(ns("si_klassen"), height = "420px"),
      note("Anteil der Paare je Klasse, in Klammern die Zahl der Paare. neu = beide ohne früheren Start · Wechsel = mindestens einer hat vorher schon mit anderem Partner getanzt · Pause = gleiches Paar nach mindestens zwei Saisons ohne TAF- und IDO-Start. Erw. 3 schließt Senioren ein.")),
    bslib::card(full_screen = TRUE, bslib::card_header("Einstieg im Wandel: neue Paare bei den Erwachsenen 1"), plotlyOutput(ns("si_jahre"), height = "420px"),
      note("Neulinge und Partnerwechsel zusammen. 2020 und 2021 fielen wegen Corona viele Turniere aus."))),
  bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
    bslib::card(bslib::card_header("Was wurde daraus? Zwei Neulinge nach Einstiegsklasse"), DTOutput(ns("si_weg")),
      note("Nur Einstiege bis 2021, damit alle mindestens fünf Jahre Zeit hatten.")),
    bslib::card(bslib::card_header("Wer wurde am häufigsten gesichtet?"), DTOutput(ns("si_wer")),
      note("Jeder neue Partner und jede Rückkehr nach Pause zählt einmal."))),
  bslib::card(bslib::card_header("Rückkehrer: gleiches Paar nach mindestens zwei Saisons Pause"), DTOutput(ns("si_rueck")),
    note("„Corona“ = nur 2020 und 2021 ausgelassen. Diese Paare zählen oben nicht als gesichtet. „höher“ kann auch am System liegen: D gibt es seit 2015 nicht mehr, Erwachsene 2 beginnen in B, Erwachsene 3 in A.")),
  bslib::card(bslib::card_header("Alle Einstiege"), DTOutput(ns("si_alle"))))

sichtung_server <- function(output, db) {
  si <- shiny::reactive(sichtung_daten(db))
  g <- shiny::reactive(si() |> dplyr::filter(!corona))
  pz <- function(a, b) if (b) paste0(round(100 * a / b), " %") else "–"
  output$si_kpis <- shiny::renderUI({
    d <- g(); n <- d |> dplyr::filter(art == SI_ART[1]); n1 <- n |> dplyr::filter(age_group == "Adult 1")
    h <- names(sort(table(n1$perf_class), decreasing = TRUE))[1]; s1 <- n1[n1$perf_class == "S", ]
    rs <- d |> dplyr::filter(art == SI_ART[3], vorher == 5); rz <- rs[rs$perf_class == "S", ]; rm <- rz[which.max(rz$pause), ]
    bslib::layout_columns(fill = FALSE, col_widths = bslib::breakpoints(sm = 6, lg = 3),
      kpi(paste("Einstiege seit", SI_AB), nrow(d), paste0(sum(d$art == SI_ART[1]), " neu · ", sum(d$art == SI_ART[2]), " Wechsel · ", sum(d$art == SI_ART[3]), " Pause")),
      kpi("Neulinge, Erwachsene 1", paste0("meist ", h), paste0(pz(sum(n1$perf_class == h), nrow(n1)), " von ", nrow(n1), " Paaren")),
      kpi("Neulinge direkt in S", nrow(s1), paste0("Erwachsene 1 · in A: ", sum(n1$perf_class == "A"))),
      kpi("Frühere S-Paare zurück in S", paste0(nrow(rz), " von ", nrow(rs)), if (nrow(rm)) paste0("längste Pause: ", rm$pause, " Saisons (", sub(".* ", "", rm$pair_label), ")")))
  })
  output$si_klassen <- renderPlotly({
    d <- g() |> dplyr::mutate(z = paste0(sub("Adult ", "Erw. ", age_group), " · ", c("neu", "Wechsel", "Pause")[match(art, SI_ART)])) |> dplyr::count(age_group, art, z, perf_class) |>
      dplyr::group_by(z) |> dplyr::mutate(ges = sum(n), p = 100 * n / ges) |> dplyr::ungroup() |> dplyr::mutate(lab = paste0(z, " (", ges, ")"))
    lv <- d |> dplyr::distinct(lab, age_group, art) |> dplyr::arrange(dplyr::desc(age_group), dplyr::desc(match(art, SI_ART))) |> dplyr::pull(lab)
    p <- plot_ly()
    for (c in intersect(SI_KL, unique(d$perf_class))) { dc <- d[d$perf_class == c, ]
      p <- p |> add_bars(data = dc, y = ~factor(lab, levels = lv), x = ~p, orientation = "h", name = c, marker = list(color = SI_COL[[c]], line = list(color = INK$surface, width = 1.5)),
        customdata = ~n, text = ~ifelse(p >= 8, paste0(round(p), " %"), ""), textposition = "inside", insidetextanchor = "middle", textangle = 0,
        hovertemplate = paste0("%{y}<br>", c, "-Klasse: %{customdata} Paare (%{x:.0f} %)<extra></extra>")) }
    plotly_base(p, barmode = "stack", bargap = 0.3, xaxis = list(title = "", ticksuffix = " %", range = c(0, 100), gridcolor = INK$grid),
      yaxis = list(title = "", automargin = TRUE, categoryorder = "array", categoryarray = lv, tickfont = list(size = 11)), legend = list(orientation = "h", y = -0.16, traceorder = "normal"), margin = list(l = 10, r = 10, t = 10, b = 40))
  })
  output$si_jahre <- renderPlotly({
    d <- g() |> dplyr::filter(age_group == "Adult 1", art != SI_ART[3]) |> dplyr::count(year, perf_class)
    p <- plot_ly()
    for (c in intersect(SI_KL, unique(d$perf_class))) p <- p |> add_bars(data = d[d$perf_class == c, ], x = ~year, y = ~n, name = c,
      marker = list(color = SI_COL[[c]], line = list(color = INK$surface, width = 1.5)), hovertemplate = paste0("%{x}: %{y} Paare in ", c, "<extra></extra>"))
    plotly_base(p, barmode = "stack", bargap = 0.2, xaxis = list(title = "", dtick = 1), yaxis = list(title = "neue Paare", gridcolor = INK$grid), legend = list(orientation = "h", y = -0.16, traceorder = "normal"), margin = list(t = 10))
  })
  output$si_weg <- renderDT({
    g() |> dplyr::filter(art == SI_ART[1], year <= 2021) |> dplyr::mutate(j = as.numeric(as.Date(s_datum) - as.Date(event_date)) / 365.25) |>
      dplyr::arrange(age_group, k) |> dplyr::group_by(Altersgruppe = unname(SI_AG[age_group]), Einstieg = perf_class) |>
      dplyr::summarise(Paare = dplyr::n(), `nur ein Turnier` = pz(sum(n == 1), dplyr::n()), `erreichen S` = pz(sum(hoch == 5), dplyr::n()),
        `Jahre bis S (Median)` = if (any(j > 0, na.rm = TRUE)) format(round(stats::median(j[which(j > 0)]), 1), decimal.mark = ",") else "–", .groups = "drop") |>
      dplyr::arrange(Altersgruppe, match(Einstieg, SI_KL)) |> datatable(rownames = FALSE, options = list(dom = "t", pageLength = 20, scrollX = TRUE, language = DT_DE))
  })
  output$si_wer <- renderDT({
    d <- g(); dplyr::bind_rows(d |> dplyr::mutate(pid = person_1_id), d |> dplyr::mutate(pid = person_2_id)) |> dplyr::filter(!is.na(pid)) |>
      dplyr::arrange(event_date) |> dplyr::group_by(pid) |>
      dplyr::summarise(Sichtungen = dplyr::n(), Partner = dplyr::n_distinct(pair_id), Verlauf = paste0(year, " ", perf_class, collapse = " · "), .groups = "drop") |>
      dplyr::filter(Sichtungen >= 2) |> dplyr::left_join(db$persons |> dplyr::select(person_id, Person = name), by = c("pid" = "person_id")) |>
      dplyr::arrange(dplyr::desc(Sichtungen), Person) |> dplyr::select(Person, Sichtungen, Partner, Verlauf) |>
      datatable(rownames = FALSE, options = list(dom = "ftip", pageLength = 10, scrollX = TRUE, language = DT_DE))
  })
  output$si_rueck <- renderDT({
    si() |> dplyr::filter(art == SI_ART[3]) |> dplyr::arrange(dplyr::desc(pause), dplyr::desc(event_date)) |>
      dplyr::transmute(Paar = pair_label, `Pause (Saisons)` = pause, Rückkehr = as.Date(event_date), Altersgruppe = unname(SI_AG[age_group]), `Klasse vorher` = SI_KL[vorher], `Klasse danach` = perf_class,
        Ergebnis = dplyr::case_when(k > vorher ~ "höher", k == vorher ~ "gleich", TRUE ~ "tiefer"), Hinweis = ifelse(corona, "Corona", "")) |>
      datatable(rownames = FALSE, options = list(dom = "ftip", pageLength = 10, scrollX = TRUE, language = DT_DE))
  })
  output$si_alle <- renderDT({
    g() |> dplyr::arrange(dplyr::desc(event_date)) |>
      dplyr::transmute(Datum = as.Date(event_date), Paar = pair_label, Art = art, Altersgruppe = unname(SI_AG[age_group]), Einstieg = perf_class,
        `höchste Klasse vorher` = dplyr::coalesce(SI_KL[vorher], "–"), `höchste Klasse insgesamt` = SI_KL[hoch], Turnier = event_title, Platz = place_num, Feld = field_size) |> dt_de(pageLength = 10)
  })
}
