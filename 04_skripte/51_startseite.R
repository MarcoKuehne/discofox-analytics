# =============================================================================
# 51_startseite.R – schnelle, fertig gerenderte Startseite für die Website
#
# Die interaktive App (Shinylive) muss beim ersten Besuch R im Browser laden (~30 s).
# Damit Besucher sofort etwas sehen, erzeugt dieses Skript beim Bauen eine statische Startseite
# (_site/index.html): Kennzahlen, Turniere demnächst & zuletzt, Meister-Podeste, Elo-Top-10 –
# gerendert mit DENSELBEN Funktionen wie die Übersicht der App (mod_overview_server), also identisch.
#
# Die Reiter oben sehen aus wie in der App. Ein Klick darauf öffnet die echte App (liegt unter app/)
# direkt im gewünschten Reiter; Paarnamen öffnen die Paaranalyse. Die App lädt schon im Hintergrund,
# sobald die Startseite da ist (außer bei Datensparmodus/langsamer Verbindung).
#
# Aufruf: aus 50_shinylive_export.R  →  startseite_bauen(SITE, BUILD)
# =============================================================================

startseite_bauen <- function(site, app_dir, app_url = "app/") {
  env <- new.env()
  alt <- setwd(app_dir); on.exit(setwd(alt), add = TRUE)
  for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) sys.source(f, envir = env, keep.source = FALSE)
  db <- env$load_db()

  # Übersicht der App serverseitig rendern und das fertige HTML übernehmen
  res <- NULL
  shiny::testServer(env$mod_overview_server, args = list(db = db), {
    res <<- list(kpis = output$kpis, recent = output$recent, champs = output$champs, wm = output$wm, elo = output$elo_top,
                 aufstieg = output$aufstieg, sichtung = output$sichtung)
  })
  html <- function(x) {
    h <- x$html %||% ""
    # Paar-Links: statt Shiny-Eingabe die App öffnen (Startseite hat kein Shiny)
    h <- gsub("&#39;", "'", h, fixed = TRUE)
    h <- gsub("Shiny\\.setInputValue\\('[^']*goto_pair', '([^']+)'[^)]*\\);", "dfOpenPair('\\1');", h)
    shiny::HTML(h)
  }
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
    "Geschichte" = "Discofox seit den 1970ern: Meilensteine, Klassen und Altersgruppen im Wandel.",
    "DAT" = "Der zweite Verband: Turniere und Meister des Deutschen Amateur Turnieramts.",
    "Methodik" = "Datenquellen, Abdeckung je Jahr, Zählregeln und bekannte Lücken.")
  kacheln <- shiny::div(class = "df-tiles", lapply(names(REITER_TEXT), function(t)
    shiny::tags$a(href = "#", class = "df-tile", onclick = sprintf("dfOpen({tab: '%s'}); return false;", t),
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
        shiny::tags$b("Schnellansicht"), " – Datenstand ", stand, ". Die interaktiven Analysen in den Reitern oben ",
        "laufen komplett in deinem Browser. Beim ersten Öffnen wird dafür R geladen – das dauert etwa 30 Sekunden, danach geht es schnell.",
        shiny::span(class = "df-launch-state", id = "df-launch-state", "")),
      shiny::tags$button(class = "btn btn-primary df-launch-btn", type = "button", onclick = "dfOpen({tab: 'Paare'})",
                         ic("chart-line"), " Interaktive Analysen öffnen")),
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

  tabs <- lapply(names(env$APP_TABS), function(t) bslib::nav_panel(t, icon = shiny::icon(env$APP_TABS[[t]]),
    if (t == "Übersicht") start else shiny::div(class = "df-tab-wait", "Analyse wird geöffnet …")))
  seite <- do.call(bslib::page_navbar, c(env$app_navbar_args(), list(
    title = env$app_title(), id = "nav", theme = env$app_theme(), fillable = FALSE,
    window_title = "Discofox Analytics",
    header = shiny::tags$head(
      env$NOINDEX,
      shiny::tags$meta(name = "description", content = "Discofox Analytics – Ergebnisse, Paare, Titel und Ranglisten im Discofox-Turniersport (TAF und IDO)."),
      shiny::tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
      shiny::includeCSS(file.path("www", "styles.css")),
      shiny::tags$style(shiny::HTML(STARTSEITE_CSS)),
      shiny::tags$script(shiny::HTML(sprintf("window.DF_APP_URL = %s;", jsonlite::toJSON(app_url, auto_unbox = TRUE)))),
      shiny::tags$script(shiny::HTML(STARTSEITE_JS)))),
    tabs, list(bslib::nav_spacer())))
  setwd(alt)
  htmltools::save_html(seite, file = file.path(site, "index.html"), libdir = "lib")
  file.copy(file.path(app_dir, "www", "favicon.svg"), file.path(site, "favicon.svg"), overwrite = TRUE)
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

STARTSEITE_CSS <- "
.df-launch { display:flex; gap:1rem; align-items:center; justify-content:space-between; flex-wrap:wrap;
  background:#eef4fc; border:1px solid #cfe0f6; border-left:4px solid #2a78d6; border-radius:.6rem; padding:.8rem 1rem; margin:.5rem 0 1rem; }
.df-launch-text { flex:1 1 420px; font-size:.95rem; color:#33322f; }
.df-launch-state { display:block; margin-top:.25rem; font-size:.85rem; color:#52514e; }
.df-launch-btn { white-space:nowrap; }
.df-tab-wait { padding:3rem; text-align:center; color:#52514e; }
.df-tiles { display:grid; grid-template-columns:repeat(auto-fill, minmax(230px, 1fr)); gap:.6rem; margin-bottom:1rem; }
.df-tile { display:block; text-decoration:none; color:inherit; background:#fcfcfb; border:1px solid rgba(11,11,11,.10); border-radius:.6rem; padding:.7rem .85rem; transition:border-color .15s, box-shadow .15s; }
.df-tile:hover { border-color:#2a78d6; box-shadow:0 2px 10px rgba(42,120,214,.15); color:inherit; }
.df-tile-head { font-weight:600; color:#16212e; margin-bottom:.2rem; }
.df-tile-text { font-size:.85rem; color:#52514e; }
.df-footer { border-top:1px solid #e1e0d9; margin-top:1rem; padding:.8rem 0 1.5rem; font-size:.85rem; color:#52514e; }
#df-app-frame { position:fixed; left:0; top:0; width:100%; height:100%; border:0; z-index:2000; background:#f9f9f7;
  visibility:hidden; }
body.df-app-open #df-app-frame { visibility:visible; }
#df-app-banner { display:none; position:fixed; left:50%; transform:translateX(-50%); bottom:1.2rem; z-index:2001;
  background:#16212e; color:#fff; padding:.7rem 1.1rem; border-radius:.6rem; box-shadow:0 4px 18px rgba(0,0,0,.25);
  font-size:.92rem; max-width:92vw; }
body.df-app-open:not(.df-app-ready) #df-app-banner { display:block; }
body.df-app-open { overflow:hidden; }
"

STARTSEITE_JS <- "
(function () {
  var frame = null, appWin = null, pending = null, t0 = null;
  function findApp(w) {                       // Shinylive legt die App in ein inneres iframe
    try {
      var d = w.document;
      if (d && d.querySelector('.navbar a[data-value]') && w.Shiny && w.Shiny.shinyapp &&
          w.Shiny.shinyapp.isConnected && w.Shiny.shinyapp.isConnected()) return w;
      for (var i = 0; i < w.frames.length; i++) { var r = findApp(w.frames[i]); if (r) return r; }
    } catch (e) {}
    return null;
  }
  function state(txt) { var s = document.getElementById('df-launch-state'); if (s) s.textContent = txt; }
  function ensureFrame() {
    if (frame) return;
    t0 = Date.now();
    frame = document.createElement('iframe');
    frame.id = 'df-app-frame'; frame.title = 'Discofox Analytics – interaktive Analysen';
    frame.src = window.DF_APP_URL || 'app/';
    document.body.appendChild(frame);
    var b = document.createElement('div'); b.id = 'df-app-banner';
    b.innerHTML = 'Die interaktive Analyse wird im Browser gestartet – beim ersten Besuch etwa 30 Sekunden …';
    document.body.appendChild(b);
    state('Interaktive Analysen werden im Hintergrund geladen …');
    var iv = setInterval(function () {
      var w = findApp(frame.contentWindow);
      if (w) {
        clearInterval(iv); appWin = w; document.body.classList.add('df-app-ready');
        state('Interaktive Analysen sind bereit (' + Math.round((Date.now() - t0) / 1000) + ' s).');
        setTimeout(run, 300);
      }
    }, 400);
  }
  function run() {
    if (!appWin || !pending) return;
    var p = pending; pending = null;
    if (p.pair) appWin.Shiny.setInputValue('ov-goto_pair', p.pair, { priority: 'event' });
    else if (p.tab) {
      var a = appWin.document.querySelector('.navbar a[data-value=\"' + p.tab + '\"]');
      if (a) a.click();
    }
  }
  window.dfOpen = function (p) {
    pending = p || { tab: 'Übersicht' }; ensureFrame();
    document.body.classList.add('df-app-open');
    if (history.pushState && location.hash !== '#analyse') history.pushState({ app: true }, '', '#analyse');
    run();
  };
  window.dfOpenPair = function (pid) { window.dfOpen({ pair: pid }); };
  // Zurück-Taste: App wieder ausblenden, Startseite zeigen (App bleibt geladen)
  window.addEventListener('popstate', function () { if (location.hash !== '#analyse') document.body.classList.remove('df-app-open'); });
  // Reiter oben: statt Platzhalter die echte App im passenden Reiter öffnen
  document.addEventListener('click', function (e) {
    var a = e.target.closest && e.target.closest('.navbar a[data-value]');
    if (!a) return;
    var v = a.getAttribute('data-value');
    if (v === 'Übersicht') return;
    e.preventDefault(); e.stopPropagation();
    window.dfOpen({ tab: v });
    setTimeout(showStart, 0);               // Startseite selbst bleibt auf „Übersicht“
  }, true);
  function showStart() {
    var s = document.querySelector('.navbar a[data-value=\"Übersicht\"]');
    if (!s || s.classList.contains('active')) return;
    if (window.bootstrap && bootstrap.Tab) bootstrap.Tab.getOrCreateInstance(s).show();
    else if (window.jQuery) jQuery(s).tab('show');
  }
  document.addEventListener('shown.bs.tab', function () {
    if (document.body.classList.contains('df-app-open')) showStart();
  }, true);
  // Vorladen, sobald die Startseite steht (nicht bei Datensparmodus oder sehr langsamer Verbindung)
  window.addEventListener('load', function () {
    var c = navigator.connection || {};
    if (c.saveData || /(^|-)2g$/.test(c.effectiveType || '')) { state('Die Analysen laden erst, wenn du einen Reiter öffnest (Datensparmodus).'); return; }
    setTimeout(ensureFrame, 1200);
  });
})();
"
