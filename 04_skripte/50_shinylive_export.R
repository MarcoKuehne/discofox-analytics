# =============================================================================
# 50_shinylive_export.R – öffentliche Website (Shinylive) aus der lokalen Datenbank
#
# Lokal (RStudio, Projekt DiscofoxAnalytics.Rproj geöffnet):
#   source("04_skripte/50_shinylive_export.R")
#     1. erzeugt die ÖFFENTLICHE Datenbank web/discofox_db.rds aus 02_datenbank/discofox_db.rds
#        (nur Tabellen/Spalten, die die App braucht; ohne interne Zuordnungen) – kommt ins Repository
#     2. baut eine App-Kopie in _build/shinylive_app/ und exportiert sie nach _site/app/
#     3. erzeugt Startseite, fertige Reiter und Paarseiten (51_startseite.R; lokal nur 40 Paare) und startet einen lokalen Testserver
# Auf GitHub (Actions, nach jedem Push): nur Schritt 2 – mit der eingecheckten web/discofox_db.rds.
#
# Die lokale Datenbank bleibt vollständig; nur web/discofox_db.rds ist öffentlich herunterladbar.
# =============================================================================
stopifnot("Bitte im Hauptordner DiscofoxAnalytics ausführen" = file.exists(file.path("03_app", "app.R")))
CI <- identical(Sys.getenv("CI"), "true")          # TRUE auf GitHub Actions
for (p in c("shinylive", "httpuv"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")

WEB_DB <- file.path("web", "discofox_db.rds")
BUILD  <- file.path("_build", "shinylive_app")
SITE   <- "_site"
WASM_PAKETE <- CI      # GitHub: Pakete mitliefern; lokal aus dem webR-Repository laden (zuverlässiger)

# ---- Was öffentlich wird ---------------------------------------------------------
# Tabellen, die die App nicht braucht oder die intern bleiben
WEG_TABELLEN <- c("competitions", "dat_comps", "raw_files")
# Spalten, die die App nicht nutzt (Prüf-/Rohfelder, Zwischenwerte)
WEG_SPALTEN <- list(
  starts       = c("start_id", "date_precision", "discipline_raw", "category_raw", "place_raw", "beaten", "team_name", "music",
                   "club_raw", "same_day_age_groups", "source_quality", "home_region_source", "rl_tier", "rl_points"),
  events       = c("n_nations"),
  pairs        = c("first_date", "last_date", "n_events", "best_place", "mean_rel_place", "titles_major", "ido_starts"),
  persons      = c("nations", "federations", "last_date"),
  termine      = c("hall", "categories", "url", "abgerufen"),
  meldungen    = c("groupId", "abgerufen"),
  aufstieg     = c("datei", "liste", "regel", "name_1", "name_2", "verein", "dm_quali", "vorjahre", "punkte_turniere", "punkte_jahr",
                   "punkte_gesamt", "n_platzierungen", "vermerk", "punkte_basis", "pl_basis", "schon_auf", "neu_starts", "neu_hoeher",
                   "neu_punkte", "neu_pl", "dm_sieg", "last_start"),
  coverage     = c("competitions", "with_place"),
  taf_gaps     = c("url"),
  elo          = c("elo_before"),
  ranglisten   = c("ueberregional", "siege"),
  dat_starts   = c("comp_title", "prefix", "place_raw", "startnr"),
  reisen       = c("heimat_geschaetzt"),
  reisen_paare = c("heimturniere", "weitestes", "weitestes_ort", "weitestes_km", "km_schnitt"))

judges_oeffentlich <- function(db) {
  # TAF-Wertungsrichter: Angaben der TAF-Liste plus fertig gerechnete Tanzlaufbahn unter dem Kürzel
  # (Jahre, Klasse, Starts, Anzahl Titel). Volle Namen und Personen-Schlüssel bleiben lokal.
  # Nur belegte Zuordnungen; unsichere erscheinen ohne Laufbahn.
  if (is.data.frame(db$judges)) {
    db$judges$person_id[!db$judges$sicherheit %in% "belegt"] <- NA
    env <- new.env(); for (f in list.files(file.path("03_app", "R"), pattern = "\\.R$", full.names = TRUE)) sys.source(f, envir = env)
    j <- as.data.frame(env$judges_laufbahn(db))
    db$judges <- j[, intersect(c("kurzname", "rolle", "lizenz", "aktiv", env$LAUFBAHN_SPALTEN), names(j))]
    db$judges[c("voller_name", "alias", "sicherheit", "person_id")] <- NA_character_
  }
  db
}

oeffentlich <- function(db) {
  db <- judges_oeffentlich(db)          # zuerst: braucht noch die volle Datenbank
  db[intersect(WEG_TABELLEN, names(db))] <- NULL
  for (t in names(WEG_SPALTEN)) if (is.data.frame(db[[t]])) db[[t]] <- db[[t]][, setdiff(names(db[[t]]), WEG_SPALTEN[[t]]), drop = FALSE]
  # Archiv-Wertungsgerichte 2000–2006: Namen wie im discofox.de-Archiv veröffentlicht, ohne Verknüpfung zu Tänzern
  if (is.data.frame(db$judges_hist)) db$judges_hist$person_id <- NA_character_
  db
}

t0 <- Sys.time()
say <- function(...) message(format(Sys.time(), "%H:%M:%S"), "  ", ...)

# ---- 1. Öffentliche Datenbank (nur lokal – auf GitHub gibt es 02_datenbank nicht) ----
voll <- file.path("02_datenbank", "discofox_db.rds")
if (!CI && file.exists(voll)) {
  dir.create("web", showWarnings = FALSE)
  saveRDS(oeffentlich(readRDS(voll)), WEB_DB, compress = "xz")
  say("Öffentliche Datenbank: ", WEB_DB, " (", round(file.size(WEB_DB) / 1e6, 2), " MB)")
}
if (!file.exists(WEB_DB)) stop(WEB_DB, " fehlt – bitte lokal dieses Skript einmal ausführen und die Datei committen.")

# ---- 2. App-Kopie und Export -------------------------------------------------------
if (dir.exists(BUILD)) unlink(BUILD, recursive = TRUE)    # nur unser eigener Build-Ordner
dir.create(BUILD, recursive = TRUE)
file.copy(setdiff(list.files("03_app", full.names = TRUE), "03_app/start"), BUILD, recursive = TRUE)   # start/ gehört nur zur Startseite
dir.create(file.path(BUILD, "data"))
file.copy(WEB_DB, file.path(BUILD, "data", "discofox_db.rds"))

if (dir.exists(SITE)) unlink(SITE, recursive = TRUE)     # nur unser eigener Ausgabeordner
# App nach _site/app/, davor eine fertig gerenderte Startseite _site/index.html (51_startseite.R)
ok <- tryCatch({ shinylive::export(BUILD, SITE, subdir = "app", wasm_packages = WASM_PAKETE); TRUE },
               error = function(e) { if (CI) stop(e); message("Export lokal fehlgeschlagen: ", conditionMessage(e),
                 "\n→ Die öffentliche Datenbank ist trotzdem aktuell; GitHub baut die Website nach dem Push selbst."); FALSE })
if (ok) {
  source(file.path("04_skripte", "51_startseite.R"), encoding = "UTF-8", local = TRUE)
  file.copy("03_app/start", BUILD, recursive = TRUE)
  startseite_bauen(SITE, BUILD, app_url = "app/")
  say("Startseite: ", file.path(SITE, "index.html"))
  writeLines("", file.path(SITE, ".nojekyll"))             # GitHub Pages: Dateien unverändert ausliefern
  f <- list.files(SITE, recursive = TRUE, full.names = TRUE)
  say(sprintf("Fertig in %.0f s: %d Dateien, %.1f MB in %s/", as.numeric(difftime(Sys.time(), t0, units = "secs")),
              length(f), sum(file.size(f)) / 1e6, SITE))
  if (interactive() && !CI) {
    say("Testserver startet – Adresse unten im Browser öffnen. Stoppen: httpuv::stopAllServers()")
    httpuv::runStaticServer(SITE)
  }
}
