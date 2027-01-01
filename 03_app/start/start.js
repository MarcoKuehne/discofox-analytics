// start.js – Startseite der Website: fertige Inhalte sofort zeigen, R nur laden, wenn es wirklich gebraucht wird.
//  * statische Reiter (daten/<reiter>.json) und Paarseiten (daten/paar/<id>.json) kommen ohne R aus
//  * die R-App (app/, Shinylive) läuft in einem iframe – für Personen, Paar vs. Paar und freie Filter
//  * jeder Reiter hat eine eigene Adresse: #geschichte, #hall-of-fame, #paare/<paar>, #personen …
(function () {
  "use strict";
  var K = window.DF_KONFIG, daten = {}, skripte = {}, aktuell = null, still = false;
  var $1 = function (s, r) { return (r || document).querySelector(s); }, $a = function (s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); };
  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html !== undefined) e.innerHTML = html; return e; }
  function esc(s) { return String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;"); }
  function slug(t) { return t.toLowerCase().replace(/ä/g, "ae").replace(/ö/g, "oe").replace(/ü/g, "ue").replace(/ß/g, "ss").replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, ""); }
  function pane(tab) { var a = $1('.navbar a[data-value="' + tab + '"]'); return a && $1(a.getAttribute("href") || a.getAttribute("data-bs-target")); }
  function json(u) { return fetch(u + "?v=" + K.version).then(function (r) { if (!r.ok) throw new Error("HTTP " + r.status); return r.json(); }); }
  function skript(u) { return skripte[u] || (skripte[u] = new Promise(function (ok, no) { var s = document.createElement("script"); s.src = u + "?v=" + K.version; s.onload = ok; s.onerror = function () { delete skripte[u]; no(new Error("Skript nicht geladen")); }; document.head.appendChild(s); })); }
  function plotly() { return skript("plotly/plotly.min.js").then(function () { return skript("plotly/plotly-locale-de.js"); }); }

  // ---- fertige Ausgaben einsetzen -------------------------------------------------
  function sichtbar(e) { return e.offsetParent !== null; }
  function zeichne(root) {
    $a(".df-plotly", root).forEach(function (e) {
      if (!e._df || !sichtbar(e)) return;
      var f = e._df; e._df = null;
      if (matchMedia("(pointer: coarse)").matches) {        // Handy: keine Werkzeugleiste über den Balken, Wischen scrollt die Seite (außer auf Karten)
        f.config = Object.assign({}, f.config, { displayModeBar: false });
        if (!f.data.some(function (d) { return /map|geo/.test(d.type || ""); })) f.layout = Object.assign({}, f.layout, { dragmode: false });
      }
      plotly().then(function () { return Plotly.react(e, f.data, f.layout || {}, f.config || {}); })
        .then(function () { setTimeout(function () { if (sichtbar(e)) Plotly.Plots.resize(e); }, 100); })
        .catch(function () { e._df = f; e.textContent = "Diagramm konnte nicht geladen werden."; });
    });
  }
  function setze(root, out) {
    Object.keys(out).forEach(function (id) {
      var e = document.getElementById(id), o = out[id]; if (!e || !root.contains(e)) return;
      if (e.classList.contains("df-plotly")) {
        if (window.Plotly && e._fullLayout) Plotly.purge(e);
        e.textContent = ""; e._df = null;
        if (o.v) e._df = JSON.parse(o.v); else e.appendChild(el("div", "df-leer", esc(o.fehler || "Keine Daten.")));
      } else if (e.classList.contains("df-dt")) { if (o.v) window.dfTabelle(e, JSON.parse(o.v)); else e.innerHTML = '<div class="df-leer">' + esc(o.fehler || "Keine Daten.") + "</div>"; }
      else if (e.classList.contains("shiny-text-output")) e.textContent = o.v || "";
      else e.innerHTML = o.v || "";
    });
    zeichne(root);
  }
  function fehler(p, nochmal) {
    var b = el("div", "df-lade-karte", "<b>Der Inhalt konnte nicht geladen werden.</b><p>Bitte prüfe die Internetverbindung.</p>");
    var k = el("button", "btn btn-primary btn-sm", "Noch einmal versuchen"); k.onclick = function () { b.remove(); nochmal(); }; b.appendChild(k); p.prepend(b);
  }
  function statisch(tab) {
    var p = pane(tab); if (daten[tab]) { zeichne(p); return; }
    daten[tab] = 1; p.classList.add("df-laedt");
    json("daten/" + slug(tab) + ".json").then(function (d) {
      p.classList.remove("df-laedt"); setze(p, d.aus);
      if (!d.varianten) return;
      var ein = d.varianten.eingaben;
      var steuer = ein.map(function (n) { return $a('[data-df-var="' + n + '"], input[type=radio][name="' + d.ns + "-" + n + '"]', p); });
      function wert(l) { if (l[0].type === "radio") { var c = l.filter(function (x) { return x.checked; })[0]; return c && c.value; } return l[0].value; }
      steuer.forEach(function (l) { l.forEach(function (x) { var c = x.closest(".shiny-input-container"); if (c) c.classList.add("df-an");
        x.addEventListener("change", function () { setze(p, d.varianten.werte[steuer.map(wert).join("|")] || {}); }); }); });
    }).catch(function () { delete daten[tab]; p.classList.remove("df-laedt"); fehler(p, function () { statisch(tab); }); });
  }
  document.addEventListener("shown.bs.tab", function (e) {
    var a = e.target, s = $1($1("html") && (a.getAttribute("href") || a.getAttribute("data-bs-target"))); if (!s) return;
    zeichne(s);
    if (window.Plotly) $a(".df-plotly", s).forEach(function (x) { if (x._fullLayout && sichtbar(x)) Plotly.Plots.resize(x); });
  });
  document.addEventListener("bslib.card", function () { setTimeout(function () { if (window.Plotly) $a(".df-plotly").forEach(function (x) { if (x._fullLayout && sichtbar(x)) Plotly.Plots.resize(x); }); }, 50); });

  // ---- Paare: Suche und fertige Paarseiten ------------------------------------------
  var paare = null, paarOffen = null;
  function fold(s) { s = s.toLowerCase().replace(/ä/g, "ae").replace(/ö/g, "oe").replace(/ü/g, "ue").replace(/ß/g, "ss").normalize("NFD").replace(/[\u0300-\u036f]/g, ""); return s.replace(/ae/g, "a").replace(/oe/g, "o").replace(/ue/g, "u"); }
  function treffer() {
    var q = fold($1("#df-paar-q").value.trim()).split(/\s+/).filter(Boolean), box = $1("#df-paar-treffer"); box.innerHTML = "";
    if (!paare || q.join("").length < 2) return;
    var h = paare.filter(function (x) { return q.every(function (t) { return x[5].indexOf(t) >= 0; }); });
    h.slice(0, 12).forEach(function (x) { var a = el("a", "", "<b>" + esc(x[1]) + "</b> <span>" + x[2] + " · " + x[3] + (x[3] === 1 ? " Start" : " Starts") + (x[4] ? ' · <span class="df-active">aktiv</span>' : "") + "</span>"); a.href = "#paare/" + x[0]; box.appendChild(a); });
    if (!h.length) box.innerHTML = '<div class="df-kpi-sub">Keine Treffer.</div>';
    else if (h.length > 12) box.appendChild(el("div", "df-kpi-sub", (h.length - 12) + " weitere – bitte genauer suchen."));
  }
  function ladeListe() { if (paare) return; paare = undefined; json("daten/paare.json").then(function (d) { paare = d; treffer(); }).catch(function () { paare = null; }); }
  function zeigePaar(id) {
    var p = pane("Paare"); ladeListe(); id = id || K.paar; if (paarOffen === id) { zeichne(p); return; }
    if (!/^[A-Za-z0-9_-]+$/.test(id)) id = K.paar;
    paarOffen = id; p.classList.add("df-laedt"); $1("#df-paar-q").value = ""; treffer();
    json("daten/paar/" + id + ".json").then(function (d) { if (paarOffen !== id) return; p.classList.remove("df-laedt"); setze(p, d.aus); })
      .catch(function (e) { if (paarOffen !== id) return; paarOffen = null; p.classList.remove("df-laedt");
        if (/404/.test(e.message) && id !== K.paar) go("Paare", { filter: true, paar: id }); else fehler(p, function () { zeigePaar(id); }); });
  }

  // ---- Adressen und Reiterwechsel ----------------------------------------------------
  function hash(tab, o) { o = o || {}; return tab === "Übersicht" ? "" : "#" + slug(tab) + (o.filter ? "/filter" : "") + (o.paar ? "/" + o.paar.replace(/^PAIR_/, "") : ""); }
  function go(tab, o, ersetzen) {
    o = o || {}; var h = hash(tab, o);
    if (location.hash !== h) history[ersetzen ? "replaceState" : "pushState"](null, "", h || location.pathname);
    zeige(tab, o);
  }
  function zeige(tab, o) {
    o = o || {}; aktuell = { tab: tab, o: o };
    var a = $1('.navbar a[data-value="' + tab + '"]');
    if (a && !a.classList.contains("active")) { still = true; bootstrap.Tab.getOrCreateInstance(a).show(); still = false; }
    var m = $1(".navbar-collapse.show"); if (m) bootstrap.Collapse.getOrCreateInstance(m).hide();
    var r = o.filter || K.r_reiter.indexOf(tab) >= 0;
    if (r) { pending = { tab: tab, sub: o.sub, paar: o.paar && ("PAIR_" + o.paar.replace(/^PAIR_/, "")) }; startApp(); }
    else document.body.classList.remove("df-app-offen");
    karte();
    if (!r) { if (tab === "Paare") zeigePaar(o.paar && o.paar.replace(/^PAIR_/, "")); else if (K.statisch.indexOf(tab) >= 0) statisch(tab); }
  }
  function route() {
    var t = decodeURIComponent(location.hash.slice(1)).split("/"), tab = K.reiter.filter(function (x) { return slug(x) === t[0]; })[0];
    if (t[0] === "analyse") tab = "Paare";
    if (!tab) { zeige("Übersicht"); return; }
    var f = t[1] === "filter", rest = f ? t[2] : t[1];
    zeige(tab, { filter: f, paar: tab === "Paare" ? rest : undefined });
  }
  window.addEventListener("popstate", route);
  document.addEventListener("click", function (e) {
    var a = e.target.closest && e.target.closest(".navbar a[data-value]");
    if (a) { e.preventDefault(); e.stopPropagation(); go(a.getAttribute("data-value")); window.scrollTo(0, 0); return; }
    var f = e.target.closest && e.target.closest("[data-df-filter]");
    if (f) { e.preventDefault(); var p = f.closest(".tab-pane"), s = $1(".nav-underline .nav-link.active", p);
      go(f.getAttribute("data-df-filter"), { filter: true, sub: s && s.textContent.trim(), paar: aktuell.tab === "Paare" ? paarOffen : undefined }); }
  }, true);
  window.dfOpen = function (o) { go(o.tab); window.scrollTo(0, 0); };
  window.dfOpenPair = function (id) { go("Paare", { paar: id }); window.scrollTo(0, 0); };

  // ---- R-App im Hintergrund ------------------------------------------------------------
  var frame = null, app = null, pending = null, t0 = 0, phase = "aus", grund = "", neu = 0, uhr = null, geladen = {}, intern = false;
  var SUMME = K.laden.reduce(function (s, x) { return s + x[1]; }, 0);
  function mb() { return K.laden.reduce(function (s, x) { var g = geladen[x[0]]; return s + (g ? (g.e ? 1 : Math.min(1, g.n / x[2])) * x[1] : 0); }, 0); }
  try { new BroadcastChannel("df-laden").onmessage = function (e) { var k = e.data.f.replace(/^.*\/shinylive\//, ""), g = geladen[k]; if (!g || !g.e) geladen[k] = e.data; karte(); }; } catch (e) {}
  function finde(w) {                                   // Shinylive legt die App in ein inneres iframe
    try {
      var d = w.document, tx = d && d.body && !d.querySelector(".navbar") ? d.body.textContent.slice(0, 400) : "";
      if (/Couldn't find parent page/.test(tx) || d.getElementById("df-404") || /File not found|There isn't a GitHub Pages site/.test(tx)) return "404";
      if (d.querySelector(".navbar a[data-value]") && w.Shiny && w.Shiny.shinyapp && w.Shiny.shinyapp.isConnected && w.Shiny.shinyapp.isConnected()) return w;
      for (var i = 0; i < w.frames.length; i++) { var r = finde(w.frames[i]); if (r) return r; }
    } catch (e) {}
    return null;
  }
  // Der Service Worker leitet die Anfragen der App an R weiter. Ohne ihn (viele In-App-Browser, private Fenster) kann sie nicht laufen.
  function dienst() {
    if (!("serviceWorker" in navigator)) return Promise.reject(new Error("sw"));
    var warte = function (ms) { return new Promise(function (_, no) { setTimeout(function () { no(new Error("sw")); }, ms); }); };
    // vor dem iframe anmelden: sonst lädt Shinylive sich beim ersten Besuch selbst neu und R startet doppelt
    return Promise.race([warte(15000), navigator.serviceWorker.register("shinylive-sw.js", { type: "module" }).then(function () { return navigator.serviceWorker.ready; })
      .then(function () { if (navigator.serviceWorker.controller) return; return Promise.race([new Promise(function (ok) { navigator.serviceWorker.addEventListener("controllerchange", ok, { once: true }); }), new Promise(function (ok) { setTimeout(ok, 3000); })]); })]);
  }
  function startApp() {
    if (app) { ausfuehren(); return; }
    if (phase === "laedt" || (phase === "fehler" && grund === "sw")) return;
    phase = "laedt"; t0 = Date.now(); geladen = {}; karte();
    if (!uhr) uhr = setInterval(takt, 400);
    dienst().then(rahmen, function () { stopp("sw"); });
  }
  function rahmen() {
    if (frame) frame.remove();
    frame = el("iframe"); frame.id = "df-app-frame"; frame.title = "Discofox Analytics – interaktive Analyse"; frame.src = K.app; document.body.appendChild(frame);
  }
  function stopp(g) { phase = "fehler"; grund = g; clearInterval(uhr); uhr = null; if (frame) { frame.remove(); frame = null; } karte(); }
  function takt() {
    if (phase !== "laedt") return;
    karte(); if (!frame) return;
    var w = finde(frame.contentWindow);
    if (w === "404") { if (neu++ < 2) { geladen = {}; rahmen(); } else stopp("404"); return; }
    if (w) { app = w; phase = "bereit"; clearInterval(uhr); uhr = null; K.dauer = Math.round((Date.now() - t0) / 1000); verbinde(); karte(); setTimeout(ausfuehren, 200); }
    else if (Date.now() - t0 > 240000) stopp("zeit");
  }
  function verbinde() {                                 // Reiterleiste der App: fertige Reiter öffnen wieder die schnelle Seite
    app.document.addEventListener("click", function (e) {
      var a = e.target.closest && e.target.closest(".navbar a[data-value]"); if (!a || intern) return;
      e.preventDefault(); e.stopPropagation(); go(a.getAttribute("data-value"));
    }, true);
    setInterval(wache, 3000);
  }
  function wache() { try { if (app && finde(frame.contentWindow) !== "404") return; } catch (e) {} app = null; phase = "aus"; if (document.body.classList.contains("df-app-offen")) { document.body.classList.remove("df-app-offen"); startApp(); } }
  function ausfuehren() {
    if (!app || !pending) return; var p = pending; pending = null;
    if (!aktuell || !(aktuell.o.filter || K.r_reiter.indexOf(aktuell.tab) >= 0)) return;
    intern = true;
    var a = app.document.querySelector('.navbar a[data-value="' + p.tab + '"]'); if (a) a.click();
    if (p.paar) app.Shiny.setInputValue("ov-goto_pair", p.paar, { priority: "event" });
    if (p.sub) Array.prototype.forEach.call(app.document.querySelectorAll(".tab-pane.active .nav-underline .nav-link"), function (x) { if (x.textContent.trim() === p.sub) x.click(); });
    intern = false; document.body.classList.add("df-app-offen");
  }

  // ---- Ladeanzeige ------------------------------------------------------------------------
  var K1 = null;
  function balken(z) { var m = mb(), v = Math.min(100, Math.round(100 * m / SUMME)), fertig = v >= 99;
    return '<div class="df-balken"><div class="df-balken-voll' + (fertig ? " df-balken-lauf" : "") + '" style="width:' + Math.max(2, v) + '%"></div></div><div class="df-balken-text">' +
      (fertig ? "Alles geladen – R startet und richtet die Analyse ein …" : m.toFixed(1).replace(".", ",") + " von " + (SUMME).toFixed(0) + " MB geladen (" + v + " %)") + (z ? " · " + Math.round((Date.now() - t0) / 1000) + " s" : "") + "</div>"; }
  function karte() {
    var s = $1("#df-launch-state");
    if (s) s.innerHTML = phase === "laedt" ? "Freie Analysen laden im Hintergrund – du kannst weiterlesen." + balken(false) : phase === "bereit" ? "Freie Analysen sind bereit (geladen in " + K.dauer + " s)." :
      phase === "fehler" ? (grund === "sw" ? "Dieser Browser kann die freien Analysen nicht ausführen – alle anderen Inhalte funktionieren." : "Die freien Analysen konnten nicht geladen werden.") : "";
    if (!K1) { K1 = el("div", "df-lade-karte"); K1.id = "df-lade"; }
    var r = aktuell && (aktuell.o.filter || K.r_reiter.indexOf(aktuell.tab) >= 0) && phase !== "bereit";
    if (!r) { K1.remove(); $a(".df-verdeckt").forEach(function (x) { x.classList.remove("df-verdeckt"); }); return; }
    var p = pane(aktuell.tab); if (K1.parentNode !== p) { $a(".df-verdeckt").forEach(function (x) { x.classList.remove("df-verdeckt"); }); p.classList.add("df-verdeckt"); p.prepend(K1); }
    var h;
    if (phase === "fehler" && grund === "sw") h = "<b>In diesem Browser läuft die freie Analyse leider nicht.</b><p>Das passiert meist in den eingebauten Browsern von Apps (z. B. Instagram oder Facebook) und in privaten Fenstern. " +
      "Öffne die Seite in <b>Chrome</b>, <b>Safari</b>, <b>Edge</b> oder <b>Firefox</b> – dort funktioniert sie.</p>" + '<button class="btn btn-primary btn-sm" data-df-kopie>Adresse kopieren</button>';
    else if (phase === "fehler") h = "<b>Die freie Analyse konnte nicht gestartet werden.</b><p>Vielleicht war die Verbindung kurz weg.</p>" + '<button class="btn btn-primary btn-sm" data-df-neu>Noch einmal versuchen</button>';
    else h = "<b>„" + esc(aktuell.tab) + "“ rechnet live in deinem Browser.</b><p>Dafür wird einmal die Statistiksprache R geladen. Danach reagiert alles direkt, solange die Seite offen bleibt.</p>" + balken(true);
    h += '<p class="df-lade-fuss">Sofort da, ohne Laden: ' + ["Paare"].concat(K.statisch).filter(function (t) { return t !== aktuell.tab || aktuell.o.filter; }).map(function (t) { return '<a href="' + hash(t) + '">' + esc(t) + "</a>"; }).join(" · ") + "</p>";
    if (K1._h !== h) { K1.innerHTML = h; K1._h = h; }
  }
  document.addEventListener("click", function (e) {
    if (e.target.closest("[data-df-neu]")) { neu = 0; phase = "aus"; zeige(aktuell.tab, aktuell.o); }
    var k = e.target.closest("[data-df-kopie]"); if (k && navigator.clipboard) navigator.clipboard.writeText(location.href).then(function () { k.textContent = "Kopiert"; });
  });

  document.addEventListener("DOMContentLoaded", function () { var q = $1("#df-paar-q"); if (q) q.addEventListener("input", treffer); route(); });
  // Am Computer lädt R schon vorab im Hintergrund. Am Handy nicht: rund 35 MB nur, wenn jemand sie wirklich braucht.
  window.addEventListener("load", function () {
    var c = navigator.connection || {}, handy = matchMedia("(pointer: coarse)").matches && Math.min(screen.width, screen.height) < 820;
    if (handy || c.saveData || /(^|-)[23]g$/.test(c.effectiveType || "")) return;
    setTimeout(function () { if (phase === "aus") startApp(); }, 2500);
  });
})();
