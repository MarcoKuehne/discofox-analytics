# =============================================================================
# 51_startseite.R – schnelle, fertig gerenderte Startseite für die Website
#
# Die interaktive App (Shinylive) muss beim ersten Besuch R im Browser laden (~30 s).
# Deshalb erzeugt dieses Skript beim Bauen fertige Inhalte, die ohne R sofort da sind:
#   _site/index.html          Übersicht + Gerüst aller Reiter (dieselben Funktionen wie in der App)
#   _site/daten/<reiter>.json  Karte, Hall of Fame, Wertungsrichter, TAF, Geschichte, DAT, Methodik (Standardauswahl)
#   _site/daten/paar/<id>.json eine fertige Seite je Paar, dazu daten/paare.json für die Suche
# R (Shinylive, unter app/) wird nur noch für Personen, Paar vs. Paar und freie Filter gebraucht.
# Verhalten im Browser: 03_app/start/start.js, Aussehen: 03_app/start/start.css
#
# Aufruf: aus 50_shinylive_export.R  →  startseite_bauen(SITE, BUILD)
# =============================================================================

R_REITER <- c("Personen", "Paar vs. Paar")       # brauchen immer R

# ---- Module ohne Browser rechnen -------------------------------------------------
# Startwerte der Eingaben aus der fertigen Oberfläche lesen (wie der Browser es täte)
.eingaben <- function(html, ns) {
  auf <- function(m, x) { r <- regmatches(x, regexec(m, x, perl = TRUE))[[1]]; if (length(r) > 1) r[2] else NA_character_ }
  ent <- function(x) { for (k in list(c("&#39;", "'"), c("&quot;", '"'), c("&lt;", "<"), c("&gt;", ">"), c("&amp;", "&"))) x <- gsub(k[1], k[2], x, fixed = TRUE); x }
  alle <- function(m, x) { t <- regmatches(x, gregexpr(m, x, perl = TRUE))[[1]]; ent(vapply(t, function(z) auf('value="([^"]*)"', z), "", USE.NAMES = FALSE)) }
  teile <- strsplit(html, '(?=<div [^>]*shiny-input-container)', perl = TRUE)[[1]]
  out <- list()
  for (t in teile[grepl("shiny-input-container", teile)]) {
    nm <- function(id) sub(paste0("^", ns, "-"), "", id)
    if (grepl("js-range-slider", t)) {
      out[[nm(auf('<input class="js-range-slider" id="([^"]+)"', t))]] <- stats::na.omit(as.numeric(c(auf('data-from="([^"]+)"', t), auf('data-to="([^"]+)"', t))))
    } else if (grepl("<select", t)) {
      v <- alle("<option [^>]*selected[^>]*>", t); if (!length(v)) v <- if (grepl("<select[^>]*multiple", t)) NULL else ""
      out[nm(auf('<select [^>]*?id="([^"]+)"', t))] <- list(v)
    } else if (grepl('type="radio"', t)) { out[[nm(auf('<input type="radio" name="([^"]+)"', t))]] <- alle("<input [^>]*checked[^>]*>", t)
    } else if (grepl("shiny-input-checkboxgroup", t)) { out[nm(auf('<input type="checkbox" name="([^"]+)"', t))] <- list(alle("<input [^>]*checked[^>]*>", t))
    } else if (grepl('type="checkbox"', t)) out[[nm(auf('<input id="([^"]+)"', t))]] <- grepl("checked", t)
  }
  out
}
.ausgaben <- function(html, ns) {
  t <- regmatches(html, gregexpr('<[a-z]+[^>]*class="[^"]*(df-plotly|df-dt|shiny-html-output|shiny-text-output)[^"]*"[^>]*>', html, perl = TRUE))[[1]]
  id <- sub('.*[ <]id="([^"]+)".*', "\\1", t); unique(sub(paste0("^", ns, "-"), "", id[startsWith(id, paste0(ns, "-"))]))
}
# Klick auf einen Paarnamen: ohne Shiny die fertige Paarseite öffnen
.paar_links <- function(h) {
  h <- gsub("&#39;", "'", h, fixed = TRUE)
  gsub("Shiny\\.setInputValue\\('[^']*goto_pair', '([^']+)'[^)]*\\);?", "dfOpenPair('\\1');", h)
}
.lies <- function(output, namen, ns) {
  stats::setNames(lapply(namen, function(n) {
    v <- tryCatch(output[[n]], error = function(e) structure(list(m = conditionMessage(e)), class = "df_fehler"))
    if (inherits(v, "df_fehler")) return(list(fehler = v$m))
    if (is.list(v) && !is.null(v$html)) v <- v$html
    if (is.null(v)) return(list(v = NULL))
    list(v = .paar_links(paste(as.character(v), collapse = "")))
  }), paste0(ns, "-", namen))
}
.schreibe <- function(x, datei) {
  con <- file(datei, open = "wb"); on.exit(close(con))
  writeBin(charToRaw(enc2utf8(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA)))), con)
}
.slug <- function(t) { t <- tolower(t); for (k in list(c("ä", "ae"), c("ö", "oe"), c("ü", "ue"), c("ß", "ss"))) t <- gsub(k[1], k[2], t, fixed = TRUE)
  gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", t)) }

# (z_…-Namen: testServer sucht Variablen zuerst im Modul, dort gibt es z. B. schon „ids“)
# einen Reiter rechnen: Standardauswahl, dazu fertige Varianten (kleine Auswahlfelder ohne R)
.reiter <- function(ns, ui, server, args, extra = list(), varianten = NULL, nach = identity) {
  html <- as.character(htmltools::renderTags(ui)$html)
  ein <- utils::modifyList(.eingaben(html, ns), extra); namen <- .ausgaben(html, ns); res <- NULL; var <- list()
  suppressWarnings(shiny::testServer(server, args = args, {
    do.call(session$setInputs, ein); res <<- nach(.lies(output, namen, ns))
    if (!is.null(varianten)) {
      z_g <- expand.grid(varianten, stringsAsFactors = FALSE)
      for (z_i in seq_len(nrow(z_g))) {
        do.call(session$setInputs, as.list(z_g[z_i, , drop = FALSE])); z_v <- nach(.lies(output, namen, ns))
        var[[paste(unlist(z_g[z_i, ]), collapse = "|")]] <<- z_v[!mapply(identical, z_v, res)]
      }
      # Rückkehr zur Standardauswahl braucht die dort gültigen Werte
      z_neu <- unique(unlist(lapply(var, names))); z_std <- paste(unlist(ein[names(varianten)]), collapse = "|")
      var[[z_std]] <<- res[z_neu]
    }
  }))
  fehl <- names(res)[vapply(res, function(z) !is.null(z$fehler) && nzchar(z$fehler) && !grepl("^Kein|^Noch", z$fehler), TRUE)]
  if (length(fehl)) message("  Hinweis ", ns, ": ", paste(fehl, vapply(res[fehl], `[[`, "", "fehler"), collapse = "; "))
  list(html = html, daten = c(list(ns = ns, aus = res), if (length(var)) list(varianten = list(eingaben = I(names(varianten)), werte = var))))
}

# Dateien, die der Browser für R lädt: Übertragungsgröße (gzip wie bei GitHub Pages) und entpackte Größe → ehrlicher Ladebalken
.lade_liste <- function(site) {
  w <- file.path(site, "shinylive", "webr"); if (!dir.exists(w)) return(list())
  f <- file.path(w, c("R.wasm", "library.data.gz", "libRlapack.so", "libRblas.so", "vfs/usr/lib/R/library/translations.data.gz",
                      "vfs/usr/lib/R/library/parallel.data.gz", "vfs/usr/lib/R/library/tcltk.data.gz"))
  p <- list.files(file.path(w, "packages"), pattern = "\\.(gz|tgz|data)$", recursive = TRUE, full.names = TRUE)
  f <- c(f, p); f <- f[file.exists(f)]
  lapply(f, function(x) { n <- file.size(x); g <- if (grepl("\\.wasm$", x)) length(memCompress(readBin(x, "raw", n), "gzip")) else n
    list(sub("^.*/shinylive/", "", x), round(g / 1e6, 3), n) })
}

# Shinylive-Dateien nach dem Export ergänzen (nur Text am Anfang bzw. eine Wartezeit; fehlt die Stelle, bleibt alles wie es ist)
.nachbearbeiten <- function(site) {
  wk <- file.path(site, "shinylive", "webr", "webr-worker.js")
  if (file.exists(wk)) { alt <- readBin(wk, "raw", file.size(wk)); writeBin(c(charToRaw(LADEZAEHLER), alt), wk) }
  sw <- file.path(site, "shinylive-sw.js")
  if (file.exists(sw)) {
    x <- paste(readLines(sw, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    # Schläft der Service Worker (Handy), wartet er nur 250 ms auf die Seite und meldet sonst 404 → 20 s
    y <- sub("pollCount ?= ?5\\b", "pollCount = 400", x, perl = TRUE)
    if (identical(x, y)) message("Hinweis: Wartezeit im Service Worker nicht gefunden (neue Shinylive-Version?) – Start lädt bei 404 trotzdem neu.")
    else writeLines(enc2utf8(y), sw, useBytes = TRUE)
  }
}
LADEZAEHLER <- paste0('(function(){try{var c=new BroadcastChannel("df-laden"),of=self.fetch,re=/\\.(wasm|gz|tgz|so|data)$/;',
  'self.fetch=function(){return of.apply(this,arguments).then(function(r){try{var p=new URL(r.url).pathname;if(!r.ok||!r.body||!re.test(p))return r;var n=0,t=0;',
  'var s=r.body.pipeThrough(new TransformStream({transform:function(k,e){n+=k.byteLength;var j=Date.now();if(j-t>150){t=j;c.postMessage({f:p,n:n})}e.enqueue(k)},flush:function(){c.postMessage({f:p,n:n,e:1})}}));',
  'return new Response(s,{status:r.status,statusText:r.statusText,headers:r.headers})}catch(x){return r}})};',
  'var oo=XMLHttpRequest.prototype.open;XMLHttpRequest.prototype.open=function(m,u){try{var p=new URL(u,self.location.href).pathname;if(re.test(p)){this.addEventListener("progress",function(e){c.postMessage({f:p,n:e.loaded})});',
  'this.addEventListener("load",function(){c.postMessage({f:p,n:0,e:1})})}}catch(x){}return oo.apply(this,arguments)}}catch(x){}})();\n')

startseite_bauen <- function(site, app_dir, app_url = "app/") {
  env <- new.env()
  alt <- setwd(app_dir); on.exit(setwd(alt), add = TRUE)
  for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) sys.source(f, envir = env, keep.source = FALSE)
  db <- env$load_db()
  # Bausteine mit dem Design der App erzeugen (sonst fehlen z. B. die Klassen der Unterreiter)
  shiny::shinyOptions(bootstrapTheme = env$app_theme()); on.exit(shiny::shinyOptions(bootstrapTheme = NULL), add = TRUE)

  # Übersicht der App serverseitig rendern und das fertige HTML übernehmen
  res <- NULL
  shiny::testServer(env$mod_overview_server, args = list(db = db), {
    res <<- list(kpis = output$kpis, recent = output$recent, champs = output$champs, wm = output$wm, elo = output$elo_top,
                 aufstieg = output$aufstieg, sichtung = output$sichtung)
  })
  html <- function(x) shiny::HTML(.paar_links(x$html %||% ""))
  stand <- format(as.Date(db$built_at), "%d.%m.%Y")
  card <- function(titel, inhalt, ...) bslib::card(bslib::card_header(titel), inhalt, ...)
  note <- env$note
  ic <- function(x, ...) shiny::icon(x, ...)

  # Kurzbeschreibung der Reiter (Kacheln unten) – Klick öffnet die App dort
  REITER_TEXT <- c(
    "Paare" = "Karriere eines Paares: Platzierungen, Klassen, Titel, Elo-Verlauf, Vereine und Reisewege.",
    "Personen" = "Eine Tänzerin oder ein Tänzer über alle Partner hinweg.",
    "Paar vs. Paar" = "Direkter Vergleich zweier Paare: wer lag wann vorne?",
    "Karte" = "Turnierorte, TAF-Gebiete, Reisewege der Paare und IDO-Nationen.",
    "Hall of Fame" = "Ranglisten aller Zeiten: Titel, Siege, Ranglistenpunkte, Rekorde.",
    "Wertungsrichter" = "Die TAF-Wertungsrichter Discofox mit Rolle und Lizenz.",
    "TAF" = "Alle Deutschen Meister, Teilnehmerzahlen, Klassen und Altersgruppen im Wandel, Einstieg neuer Paare.",
    "Geschichte" = "Discofox seit den 1970ern: Zeitleiste mit Quellen und die Ressortleiter.",
    "DAT" = "Der zweite Verband: Turniere und Meister des Deutschen Amateur Turnieramts.",
    "Methodik" = "Abdeckung je Jahr, Quellen, Zählregeln und bekannte Lücken.")
  kacheln <- shiny::div(class = "df-tiles", lapply(names(REITER_TEXT), function(t)
    shiny::tags$a(href = paste0("#", .slug(t)), class = "df-tile", onclick = sprintf("dfOpen({tab: '%s'}); return false;", t),
      shiny::div(class = "df-tile-head", ic(env$APP_TABS[[t]]), " ", t), shiny::div(class = "df-tile-text", REITER_TEXT[[t]]))))

  start <- shiny::tagList(
    shiny::div(class = "df-hero",
      shiny::h2("Discofox Analytics"),
      shiny::p(class = "df-hero-sub", "Die Ergebnisdatenbank des Discofox-Turniersports – national (TAF) und international (IDO), von 1998 bis heute."),
      shiny::p("Grundlage sind die Ergebnisse des ", shiny::tags$b("TAF-Turniersystems"), " (Deutschland, seit 1998), ergänzt um die internationalen ",
               shiny::tags$b("IDO-Meisterschaften"), ". Jede Platzierung stammt aus einer veröffentlichten Ergebnisliste. Der ", shiny::tags$b("DAT"),
               " ist ein eigener Verband und wird nur im Reiter „DAT“ gezeigt.")),
    shiny::div(class = "df-launch",
      shiny::div(class = "df-launch-text",
        shiny::tags$b("Datenstand ", stand, "."), " Alle Paare, Karten, Ranglisten und die Geschichte sind sofort da. ",
        "Nur Personen, Paar vs. Paar und eigene Filter rechnen live in deinem Browser und laden dafür einmal rund 35 MB.",
        shiny::span(class = "df-launch-state", id = "df-launch-state", "")),
      shiny::tags$a(class = "btn btn-primary", href = "#paare", shiny::icon("magnifying-glass"), " Paar suchen")),
    html(res$kpis),
    bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, md = c(12, 6, 6), xl = c(5, 4, 3)),
      card(shiny::span(ic("calendar-days"), " Turniere – demnächst & zuletzt"), shiny::tagList(html(res$recent),
           note("Blau = alle kommenden TAF-Discofox-Turniere laut TAF-Turnierkalender (kräftig = das nächste), darunter die 5 zuletzt erfassten Turniere."))),
      card(shiny::span(ic("arrow-up"), " Aufstiege – wer kommt als Nächstes?"), html(res$aufstieg)),
      card(shiny::span(ic("hourglass-half"), " Pause – wer fällt aus dem System?"), html(res$sichtung))),
    bslib::layout_columns(col_widths = bslib::breakpoints(sm = 12, md = 6, xl = 4),
      card(shiny::span(ic("trophy", class = "df-gold"), " Deutsche Meisterschaft – Podest"), html(res$champs)),
      card(shiny::span(ic("medal", class = "df-gold"), " IDO-Weltmeisterschaft – Podest"), html(res$wm)),
      card(shiny::span(ic("chart-line"), " Elo-Rangliste: Top 10 aktive Paare"), shiny::tagList(html(res$elo),
           shiny::div(class = "small text-muted mt-1", "Stärkezahl wie im Schach: Wer stärkere Paare hinter sich lässt, gewinnt viel, wer gegen schwächere verliert, verliert viel. ",
                      "Aktiv = Start in den letzten 24 Monaten, mind. 5 gewertete Turniere; ± = Veränderung gegenüber vor 12 Monaten."),
           shiny::tags$details(class = "df-more", shiny::tags$summary("Mehr dazu: So funktioniert Elo"), env$elo_explainer())))),
    shiny::h5(class = "mt-3 mb-2", "Was findest du wo?"),
    kacheln,
    shiny::div(class = "df-footer",
      if (impressum_ok()) shiny::tagList(shiny::tags$a(href = "impressum.html", "Impressum & Datenschutz"), " · "),
      shiny::tags$a(href = "https://github.com/MarcoKuehne/discofox-analytics", target = "_blank", "Quellcode auf GitHub"), " · ",
      "Fehler oder Ergänzungen: ", shiny::tags$a(href = "https://github.com/MarcoKuehne/discofox-analytics/issues", target = "_blank", "GitHub-Issues")))

  # ---- fertige Reiter ----
  jahre <- range(db$starts$year, na.rm = TRUE); srv <- list(db = db)
  knopf <- function(t, text = "Eigene Filter") shiny::tags$button(class = "btn btn-outline-primary btn-sm", type = "button", `data-df-filter` = t, ic("sliders"), " ", text)
  leiste <- function(...) shiny::div(class = "df-leiste", ...)
  wahl <- function(id, label, werte) shiny::tags$label(label, shiny::tags$select(class = "form-select form-select-sm", `data-df-var` = id,
    lapply(names(werte), function(n) shiny::tags$option(value = werte[[n]], n))))
  gebiete <- c("Norddeutsche M.", "Ostdeutsche M.", "Westdeutsche M.", "Süddeutsche M.")
  R <- list(
    "Karte" = c(.reiter("map", env$mod_map_ui("map", jahre), env$mod_map_server, srv, extra = list(view = "orte", preset = "all")),
      list(kopf = leiste("Alle Jahre, Leistungsklassen, alle Altersgruppen.", knopf("Karte")))),
    "Hall of Fame" = c(.reiter("hof", env$mod_hof_ui("hof", jahre), env$mod_hof_server, srv),
      list(kopf = leiste("Alle Jahre in der Standardauswahl. Spalten lassen sich per Klick sortieren.", knopf("Hall of Fame")))),
    "Wertungsrichter" = if (!is.null(db$judges)) .reiter("judges", env$mod_judges_ui("judges", env$judges_public(db$judges)), env$mod_judges_server, srv,
      varianten = list(filter = c("all", "active", "sup", "dancer"), sort = c("az", "erfolg"))),
    "TAF" = c(.reiter("taf", env$mod_taf_ui("taf"), env$mod_taf_server, srv,
      extra = list(tf_types = c("DM", "DC", "GM", "Nord", "Ost", "West", "Süd")),
      varianten = list(tf_metric = c("pairs", "starts"), tf_level = c("perf", "S", "all")),
      nach = function(r) {                       # Gebietsmeisterschaften erst per Klick in die Legende zeigen
        k <- "taf-tf_plot"; if (is.null(r[[k]]$v)) return(r)
        f <- jsonlite::fromJSON(r[[k]]$v, simplifyVector = FALSE)
        f$data <- lapply(f$data, function(t) { if (isTRUE(t$name %in% gebiete)) t$visible <- "legendonly"; t })
        r[[k]]$v <- as.character(jsonlite::toJSON(f, auto_unbox = TRUE, null = "null", digits = NA)); r }),
      list(feld = leiste(wahl("tf_metric", "Kennzahl", c("Paare (verschieden)" = "pairs", "Starts (inkl. Doppelstarts)" = "starts")),
                         wahl("tf_level", "Klassen", c("Nur Leistungsklassen (D–S)" = "perf", "Nur S-Klassen" = "S", "Alle inkl. Nachwuchs/Kür" = "all")),
                         "Gebietsmeisterschaften: in der Legende anklicken. 2020/21: Corona. 2005–2007 lückenhaft."))),
    "Geschichte" = .reiter("hist", env$mod_history_ui("hist"), env$mod_history_server, srv),
    "DAT" = .reiter("dat", env$mod_dat_ui("dat"), env$mod_dat_server, srv),
    "Methodik" = .reiter("data", env$mod_data_ui("data"), env$mod_data_server, srv, varianten = list(years_sys = c("beide", "TAF", "IDO"))))
  R <- Filter(Negate(is.null), R)
  ordner <- file.path(alt, site, "daten"); dir.create(file.path(ordner, "paar"), recursive = TRUE, showWarnings = FALSE)
  for (t in names(R)) .schreibe(R[[t]]$daten, file.path(ordner, paste0(.slug(t), ".json")))

  # ---- fertige Paarseiten ----
  start_paar <- if ("PAIR_kuehne_lisa__kuehne_marco" %in% db$pairs$pair_id) "PAIR_kuehne_lisa__kuehne_marco" else db$pair_choices[[1]]
  p <- db$pairs[grepl("^PAIR_[A-Za-z0-9_-]+$", db$pairs$pair_id), ]; p <- p[order(-p$n_starts), ]
  txt <- env$fold(paste(p$pair_label, vapply(split(db$starts, factor(db$starts$pair_id, p$pair_id)), function(x)
    paste(unique(stats::na.omit(c(x$person_1, x$person_2, x$name_raw, x$club))), collapse = " "), "")))
  .schreibe(lapply(seq_len(nrow(p)), function(i) list(sub("^PAIR_", "", p$pair_id[i]), p$pair_label[i],
    if (p$first_year[i] == p$last_year[i]) as.character(p$first_year[i]) else paste0(p$first_year[i], "–", p$last_year[i]), p$n_starts[i], isTRUE(p$active[i]), txt[i])),
    file.path(ordner, "paare.json"))
  pui <- as.character(htmltools::renderTags(env$mod_pair_ui("pair", jahre))$html)
  pein <- .eingaben(pui, "pair"); pein[c("q", "pair", "compare")] <- NULL; paus <- setdiff(.ausgaben(pui, "pair"), "hits")
  rechne <- function(z_ids) { suppressWarnings(shiny::testServer(env$mod_pair_server, args = list(db = db, default_pair = start_paar), {
    do.call(session$setInputs, pein)
    for (z_id in z_ids) { session$setInputs(pair = z_id); .schreibe(list(ns = "pair", aus = .lies(output, paus, "pair")), file.path(ordner, "paar", paste0(sub("^PAIR_", "", z_id), ".json"))) }
  })); length(z_ids) }
  # Auf GitHub alle Paare (parallel); lokal zum Testen nur die häufigsten – der Rest öffnet dort in der R-App
  ci <- identical(Sys.getenv("CI"), "true"); kerne <- if (.Platform$OS.type == "unix") max(1L, parallel::detectCores(), na.rm = TRUE) else 1L
  ids <- if (ci) p$pair_id else unique(c(start_paar, utils::head(p$pair_id, 40)))
  t1 <- Sys.time(); teile <- split(ids, seq_along(ids) %% kerne)
  erg <- if (kerne > 1) parallel::mclapply(teile, rechne, mc.cores = kerne) else lapply(teile, rechne)
  n_da <- length(list.files(file.path(ordner, "paar")))
  if (n_da < length(ids)) stop("Nur ", n_da, " von ", length(ids), " Paarseiten erzeugt: ", paste(unlist(Filter(function(e) inherits(e, "try-error"), erg)), collapse = " "))
  message(sprintf("  %d Paarseiten in %.0f s", n_da, as.numeric(difftime(Sys.time(), t1, units = "secs"))))

  paar_kopf <- shiny::tagList(
    shiny::div(class = "df-suche", shiny::tags$input(type = "search", id = "df-paar-q", class = "form-control", placeholder = "Paar, Nachname oder Verein suchen …", autocomplete = "off", `aria-label` = "Paar suchen"),
               shiny::div(id = "df-paar-treffer", class = "df-hits")),
    leiste(paste0(format(nrow(p), big.mark = ".", decimal.mark = ","), " Paare."), knopf("Paare", "Vergleichen & filtern")))
  inhalt <- function(t) {
    if (t == "Übersicht") return(start)
    if (t == "Paare") return(shiny::div(class = "df-statisch", paar_kopf, shiny::HTML(pui)))
    if (is.null(R[[t]])) return(shiny::div())
    h <- R[[t]]$html
    if (!is.null(R[[t]]$feld)) h <- sub('(<div [^>]*bslib-sidebar-layout)', paste0(as.character(R[[t]]$feld), "\\1"), h, perl = TRUE)
    shiny::div(class = "df-statisch", R[[t]]$kopf, shiny::HTML(h))
  }
  reiter <- setdiff(names(env$APP_TABS), if (is.null(db$judges)) "Wertungsrichter")
  konfig <- list(version = format(Sys.time(), "%Y%m%d%H%M"), app = app_url, reiter = I(reiter), r_reiter = I(R_REITER), statisch = I(names(R)),
                 paar = sub("^PAIR_", "", start_paar), laden = .lade_liste(file.path(alt, site)))
  if (!length(konfig$laden)) konfig$laden <- list(list("webr/R.wasm", 12.3, 18062845), list("webr/library.data.gz", 15.4, 15379090))
  lies <- function(f) shiny::HTML(paste(readLines(file.path("start", f), warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
  tabs <- lapply(reiter, function(t) bslib::nav_panel(t, icon = shiny::icon(env$APP_TABS[[t]]), inhalt(t)))
  seite <- do.call(bslib::page_navbar, c(env$app_navbar_args(), list(
    title = env$app_title(), id = "nav", theme = env$app_theme(), fillable = FALSE,
    window_title = "Discofox Analytics",
    header = shiny::tags$head(
      env$NOINDEX,
      shiny::tags$meta(name = "description", content = "Discofox Analytics – Ergebnisse, Paare, Titel und Ranglisten im Discofox-Turniersport (TAF und IDO)."),
      shiny::tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
      shiny::includeCSS(file.path("www", "styles.css")), shiny::includeCSS(file.path("www", "tabellen", "tabellen.css")),
      shiny::tags$style(lies("start.css")),
      shiny::tags$script(shiny::HTML(paste0("window.DF_KONFIG = ", jsonlite::toJSON(konfig, auto_unbox = TRUE, digits = NA), ";"))),
      shiny::includeScript(file.path("www", "tabellen", "tabellen.js")),
      shiny::tags$script(lies("start.js")))),
    tabs, list(bslib::nav_spacer())))
  dir.create(file.path(alt, site, "plotly"), showWarnings = FALSE)
  file.copy(file.path("www", "plotly", c("plotly.min.js", "plotly-locale-de.js")), file.path(alt, site, "plotly"), overwrite = TRUE)
  setwd(alt)
  htmltools::save_html(seite, file = file.path(site, "index.html"), libdir = "lib")
  file.copy(file.path(app_dir, "www", "favicon.svg"), file.path(site, "favicon.svg"), overwrite = TRUE)
  writeLines(enc2utf8(SEITE_404), file.path(site, "404.html"), useBytes = TRUE)
  .nachbearbeiten(site)
  # Impressum/Datenschutz: nur veröffentlichen, wenn die Vorlage vollständig ausgefüllt ist
  imp <- file.path("web", "impressum.html")
  if (file.exists(imp) && !any(grepl("[[", readLines(imp, warn = FALSE, encoding = "UTF-8"), fixed = TRUE))) {
    file.copy(imp, file.path(site, "impressum.html"), overwrite = TRUE)
  } else message("Hinweis: web/impressum.html fehlt oder enthält noch [[Platzhalter]] – Impressum wird nicht veröffentlicht.")
  invisible(file.path(site, "index.html"))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
impressum_ok <- function(imp = file.path(PROJEKT_DIR, "web", "impressum.html"))
  file.exists(imp) && !any(grepl("[[", readLines(imp, warn = FALSE, encoding = "UTF-8"), fixed = TRUE))
PROJEKT_DIR <- getwd()

# Unbekannte Adresse (z. B. /geschichte statt /#geschichte): zur passenden Stelle der Startseite
SEITE_404 <- '<!doctype html><html lang="de"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><meta name="robots" content="noindex"><title>Discofox Analytics</title>
<script>if (window.top === window) location.replace("/#" + location.pathname.replace(/^\\/+|\\/+$/g, "").replace(/\\.html$/, ""));</script></head>
<body id="df-404" style="font-family:sans-serif;padding:2rem"><p>Diese Seite gibt es nicht. <a href="/">Zur Startseite von Discofox Analytics</a></p></body></html>'
