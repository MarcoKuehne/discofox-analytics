// plotly-lite.js – Shiny-Ausgabe für Diagramme aus 01_diagramme.R (plotly.js ohne R-Paket plotly)
(function () {
  var binding = new Shiny.OutputBinding();
  $.extend(binding, {
    find: function (scope) { return $(scope).find(".df-plotly"); },
    renderValue: function (el, value) {
      if (!value) { if (el._fullLayout) Plotly.purge(el); return; }
      var fig = typeof value === "string" ? JSON.parse(value) : value;
      Plotly.react(el, fig.data, fig.layout || {}, fig.config || {}).then(function () {
        // nach dem Einblenden stimmt die Breite oft erst einen Moment später: einmal nachmessen
        setTimeout(function () { if (el.offsetParent !== null) Plotly.Plots.resize(el); }, 100);
      });
    },
    renderError: function (el, err) {
      if (el._fullLayout) Plotly.purge(el);
      Shiny.OutputBinding.prototype.renderError.call(this, el, err);
    }
  });
  Shiny.outputBindings.register(binding, "discofox.plotly");
  // Diagramme in vorher verborgenen Reitern/Karten an die neue Größe anpassen
  var resizeAll = function () {
    document.querySelectorAll(".df-plotly").forEach(function (el) {
      if (el._fullLayout && el.offsetParent !== null) Plotly.Plots.resize(el);
    });
  };
  $(document).on("shown.bs.tab shown.bs.collapse", function () { setTimeout(resizeAll, 50); });
  document.addEventListener("bslib.card", function () { setTimeout(resizeAll, 50); });
})();
