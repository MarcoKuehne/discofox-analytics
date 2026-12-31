// tabellen.js – schlanke Tabellen für 02_tabellen.R (Ersatz für DT): sortieren, suchen, filtern, blättern, auswählen
(function () {
  function txt(h) { var d = document.createElement("div"); d.innerHTML = h; return (d.textContent || "").trim(); }
  function draw(el, spec) {
    var o = spec.opt, cols = spec.cols, n = spec.rows.length;
    var plain = spec.rows.map(function (r) { return r.map(txt); });
    var st = { page: 0, len: o.pageLength || 10, q: "", f: cols.map(function () { return ""; }), sortCol: null, dir: 1, sel: null };
    if (o.order && o.order.length) { st.sortCol = o.order[0][0]; st.dir = o.order[0][1] === "desc" ? -1 : 1; }
    var dom = o.dom || "lftip", paged = dom.indexOf("p") >= 0;
    if (!paged) st.len = Infinity;
    el.innerHTML = "";
    var top = document.createElement("div"); top.className = "df-dt-top";
    if (dom.indexOf("l") >= 0) {
      var ls = document.createElement("select"); ls.className = "form-select form-select-sm df-dt-len";
      [10, 25, 50, 100].forEach(function (v) { var op = document.createElement("option"); op.value = v; op.textContent = v + " Einträge"; if (v === st.len) op.selected = true; ls.appendChild(op); });
      ls.onchange = function () { st.len = +ls.value; st.page = 0; render(); }; top.appendChild(ls);
    }
    if (dom.indexOf("f") >= 0) {
      var sl = document.createElement("label"); sl.className = "df-dt-search"; sl.textContent = (o.search || "Suche:") + " ";
      var si = document.createElement("input"); si.type = "search"; si.className = "form-control form-control-sm";
      si.oninput = function () { st.q = si.value.toLowerCase(); st.page = 0; render(); }; sl.appendChild(si); top.appendChild(sl);
    }
    if (top.childNodes.length) el.appendChild(top);
    var wrap = document.createElement("div"); wrap.className = "df-dt-wrap"; el.appendChild(wrap);
    var tb = document.createElement("table"); tb.className = "table table-sm table-striped table-hover df-dt-table" + (o.selection === "single" ? " df-dt-select" : "");
    if (o.caption) { var cap = document.createElement("caption"); cap.textContent = o.caption; tb.appendChild(cap); }
    var th = tb.createTHead(), hr = th.insertRow();
    cols.forEach(function (c, j) {
      if (!c.visible) return;
      var h = document.createElement("th"); h.innerHTML = c.name; if (c.type === "num") h.className = "df-num";
      if (o.ordering) { h.classList.add("df-sortable"); h.onclick = function () { if (st.sortCol === j) st.dir = -st.dir; else { st.sortCol = j; st.dir = c.type === "text" ? 1 : -1; } st.page = 0; render(); }; }
      hr.appendChild(h);
    });
    if (o.filter) {
      var fr = th.insertRow(); fr.className = "df-dt-filter";
      cols.forEach(function (c, j) {
        if (!c.visible) return;
        var td = document.createElement("td"), fi = document.createElement("input");
        fi.type = "search"; fi.placeholder = "Filter"; fi.className = "form-control form-control-sm";
        fi.oninput = function () { st.f[j] = fi.value.toLowerCase(); st.page = 0; render(); };
        td.appendChild(fi); fr.appendChild(td);
      });
    }
    var body = tb.createTBody(); wrap.appendChild(tb);
    var bottom = document.createElement("div"); bottom.className = "df-dt-bottom"; el.appendChild(bottom);
    var cb = null;
    if (o.rowCallback) { try { cb = new Function("return (" + o.rowCallback + ")")(); } catch (e) { cb = null; } }
    function idx() {
      var ix = [];
      for (var i = 0; i < n; i++) {
        var r = plain[i], ok = true;
        if (st.q) { ok = false; for (var j = 0; j < cols.length; j++) if (cols[j].visible && r[j].toLowerCase().indexOf(st.q) >= 0) { ok = true; break; } }
        if (ok) for (var k = 0; k < cols.length; k++) if (st.f[k] && r[k].toLowerCase().indexOf(st.f[k]) < 0) { ok = false; break; }
        if (ok) ix.push(i);
      }
      if (st.sortCol !== null) {
        var j = st.sortCol, sv = spec.sort[j], d = st.dir;
        ix.sort(function (a, b) {
          var x = sv ? sv[a] : plain[a][j], y = sv ? sv[b] : plain[b][j];
          if (x === null || x === "") return 1; if (y === null || y === "") return -1;
          if (typeof x === "number") return (x - y) * d;
          return String(x).localeCompare(String(y), "de", { numeric: true }) * d;
        });
      }
      return ix;
    }
    function render() {
      var ix = idx(), total = ix.length, pages = Math.max(1, Math.ceil(total / st.len));
      if (st.page >= pages) st.page = pages - 1;
      var from = paged ? st.page * st.len : 0, to = paged ? Math.min(total, from + st.len) : total;
      body.innerHTML = "";
      if (!total) { var er = body.insertRow(), ec = er.insertCell(); ec.colSpan = cols.filter(function (c) { return c.visible; }).length; ec.className = "df-dt-empty"; ec.textContent = o.zero || "Keine Treffer"; }
      for (var p = from; p < to; p++) {
        var i = ix[p], r = spec.rows[i], tr = body.insertRow();
        tr.setAttribute("data-row", i + 1);
        cols.forEach(function (c, j) { if (!c.visible) return; var td = tr.insertCell(); td.innerHTML = r[j]; if (c.type === "num") td.className = "df-num"; });
        if (st.sel === i + 1) tr.classList.add("df-selected");
        if (cb) { try { cb(window.jQuery ? jQuery(tr) : tr, plain[i], p); } catch (e) {} }
      }
      bottom.innerHTML = "";
      if (dom.indexOf("i") >= 0 && total) {
        var inf = document.createElement("div"); inf.className = "df-dt-info";
        inf.textContent = (o.info || "_START_–_END_ von _TOTAL_").replace("_START_", from + 1).replace("_END_", to).replace("_TOTAL_", total);
        bottom.appendChild(inf);
      }
      if (paged && pages > 1) {
        var nav = document.createElement("div"); nav.className = "df-dt-pager";
        var btn = function (label, page, dis, act) { var b = document.createElement("button"); b.type = "button"; b.className = "btn btn-sm " + (act ? "btn-primary" : "btn-outline-secondary"); b.textContent = label; b.disabled = dis; b.onclick = function () { st.page = page; render(); }; nav.appendChild(b); };
        btn("‹", st.page - 1, st.page === 0);
        var a = Math.max(0, Math.min(st.page - 2, pages - 5)), z = Math.min(pages, a + 5);
        for (var k = a; k < z; k++) btn(String(k + 1), k, false, k === st.page);
        btn("›", st.page + 1, st.page >= pages - 1);
        bottom.appendChild(nav);
      }
    }
    if (o.selection === "single") {
      body.addEventListener("click", function (e) {
        if (e.target.closest("a")) return;
        var tr = e.target.closest("tr[data-row]"); if (!tr) return;
        var r = +tr.getAttribute("data-row"); st.sel = st.sel === r ? null : r; render();
        if (window.Shiny && el.id) Shiny.setInputValue(el.id + "_rows_selected", st.sel ? [st.sel] : null, { priority: "event" });
      });
    }
    render();
  }
  window.dfTabelle = draw;   // auch ohne Shiny nutzbar (fertige Reiter der Website)
  if (window.Shiny) {
    var b = new Shiny.OutputBinding();
    $.extend(b, {
      find: function (scope) { return $(scope).find(".df-dt"); },
      renderValue: function (el, value) { if (!value) { el.innerHTML = ""; return; } draw(el, typeof value === "string" ? JSON.parse(value) : value); }
    });
    Shiny.outputBindings.register(b, "discofox.tabelle");
  }
})();
