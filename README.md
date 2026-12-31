# Discofox Analytics

Interaktive Auswertung der Ergebnisse im Discofox-Turniersport – national (TAF) und international (IDO), ab 1998:
Paar- und Personenkarrieren, Titel und Rekorde, Elo-Rangliste, Ranglistenpunkte, Aufstiegs-Prognose, Turnierorte und Reisewege.

Die App ist eine [Shiny](https://shiny.posit.co/)-Anwendung, die per [Shinylive](https://posit-dev.github.io/r-shinylive/)
vollständig im Browser läuft (kein Server). Eine fertig gerenderte Startseite erscheint sofort, die interaktiven Analysen laden im Hintergrund.
Keine Cookies, kein Tracking. Grundlage sind öffentlich zugängliche Ergebnislisten (TAF-Ergebnisdatenbank,
IDO-Archiv, Turnierbüros, archivierte Ergebnisseiten). Einzelwertungen von Wertungsrichtern sind nicht enthalten.

**Website:** https://discofox-analytics.com

## Inhalt dieses Repositorys

| Pfad | Inhalt |
|---|---|
| `03_app/` | Quellcode der App |
| `web/discofox_db.rds` | Datenbank-Auszug, den die App anzeigt |
| `04_skripte/50_shinylive_export.R` | baut die Website (wird von GitHub Actions ausgeführt) |
| `04_skripte/51_startseite.R` | erzeugt die schnelle, fertig gerenderte Startseite |
| `web/impressum.html` | Impressum und Datenschutzhinweis |
| `.github/workflows/deploy.yml` | Bau und Veröffentlichung auf GitHub Pages bei jedem Push |

Lokal starten: `shiny::runApp("03_app")` (Pakete: shiny, bslib, dplyr, jsonlite). Diagramme laufen über plotly.js, Tabellen über eine eigene schlanke Komponente – beides liegt in `03_app/www/`.

Fehler oder Ergänzungen zu Ergebnissen bitte als [Issue](https://github.com/MarcoKuehne/discofox-analytics/issues) melden.
