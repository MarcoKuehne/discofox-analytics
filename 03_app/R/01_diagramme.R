# =============================================================================
# 01_diagramme.R – schlanker Ersatz für das R-Paket plotly
#
# Die App zeichnet alle Diagramme mit plotly.js (liegt in www/plotly/). Statt des R-Pakets plotly
# (zieht ~25 weitere Pakete nach sich, u. a. ggplot2, data.table, httr, htmlwidgets, rmarkdown –
# im Browser/Shinylive der größte Teil der Ladezeit) übersetzt diese Datei die wenigen genutzten
# Funktionen selbst in eine plotly.js-Grafik. Gleiche Namen und Argumente wie im Paket:
#   plot_ly(), add_trace(), add_bars(), add_markers(), add_lines(), add_paths(), add_text(),
#   add_segments(), add_polygons(), add_annotations(), layout(), config(), plotlyOutput(), renderPlotly()
# Formeln (~spalte) werden in den Daten der Grafik ausgewertet, wie bei plotly.
# =============================================================================

PLOTLY_TRACE_MAP <- "scattermap"   # plotly.js 2.35: MapLibre-Karten (ohne Mapbox-Schlüssel)

.pl_fig <- function() structure(list(base = list(data = NULL, args = list()), traces = list(),
                                     layout = list(), config = list()), class = "pl_fig")

plot_ly <- function(data = NULL, ...) { p <- .pl_fig(); p$base <- list(data = data, args = list(...)); p }

.pl_add <- function(p, kind, args, data, inherit) {
  args$data <- NULL; args$inherit <- NULL
  p$traces[[length(p$traces) + 1]] <- list(kind = kind, args = args, data = data, inherit = inherit)
  p
}
add_trace    <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "trace", list(...), data, inherit)
add_bars     <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "bars", list(...), data, inherit)
add_markers  <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "markers", list(...), data, inherit)
add_lines    <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "lines", list(...), data, inherit)
add_paths    <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "paths", list(...), data, inherit)
add_text     <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "text", list(...), data, inherit)
add_segments <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "segments", list(...), data, inherit)
add_polygons <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "polygons", list(...), data, inherit)
add_annotations <- function(p, ..., data = NULL, inherit = TRUE) .pl_add(p, "annotations", list(...), data, inherit)

layout <- function(p, ...) { p$layout <- utils::modifyList(p$layout, list(...)); p }
config <- function(p, ...) { p$config <- utils::modifyList(p$config, list(...)); p }

# ---- Auswertung ---------------------------------------------------------------
# Werte aus Formeln sind Datenreihen und bleiben im JSON immer Arrays (I()).
.pl_value <- function(v) {
  if (is.factor(v)) v <- as.character(v)
  if (inherits(v, "Date")) v <- format(v, "%Y-%m-%d")
  if (inherits(v, "POSIXt")) v <- format(v, "%Y-%m-%dT%H:%M:%S")
  if (inherits(v, "AsIs")) class(v) <- setdiff(class(v), "AsIs")
  v
}
.pl_eval <- function(x, data) {
  if (inherits(x, "formula")) {
    env <- environment(x) %||% parent.frame()
    v <- eval(x[[2]], if (is.null(data)) NULL else as.list(data), env)
    if (is.atomic(v) && !is.null(v)) return(structure(list(v = v), class = "pl_data"))
    return(v)
  }
  if (is.list(x) && !is.data.frame(x) && !inherits(x, "pl_data")) return(lapply(x, .pl_eval, data = data))
  x
}
.pl_unwrap <- function(x, box) {   # pl_data -> Vektor (I() = Array), Rest unverändert
  if (inherits(x, "pl_data")) return(I(.pl_value(x$v)))
  if (is.list(x) && !is.data.frame(x)) return(lapply(x, .pl_unwrap, box = FALSE))
  if (box && is.atomic(x) && !is.null(x)) return(I(.pl_value(x)))
  if (is.factor(x) || inherits(x, c("Date", "POSIXt"))) return(.pl_value(x))
  x
}
.PL_ARRAYS <- c("x", "y", "z", "lat", "lon", "customdata", "ids", "xend", "yend")

.pl_make <- function(kind, args, data, lay) {
  titles <- list()
  for (ax in c("x", "y")) if (inherits(args[[ax]], "formula")) titles[[ax]] <- paste(deparse(args[[ax]][[2]], width.cutoff = 500L), collapse = " ")
  a <- .pl_eval(args, data)
  cats <- list()
  for (ax in c("x", "y")) {            # Faktoren: Reihenfolge der Kategorien wie bei plotly übernehmen
    v <- a[[ax]]; raw <- if (inherits(v, "pl_data")) v$v else v
    if (is.factor(raw)) cats[[ax]] <- levels(droplevels(raw))
  }
  if (!is.null(a[["symbol"]])) { a[["marker"]]$symbol <- a[["symbol"]]; a$symbol <- NULL }
  a$source <- NULL; a$colors <- NULL
  a <- stats::setNames(lapply(names(a), function(n) .pl_unwrap(a[[n]], box = n %in% .PL_ARRAYS)), names(a))
  a <- a[!vapply(a, is.null, TRUE)]

  if (kind == "annotations") {
    n <- max(1, vapply(a, length, 1L))
    return(list(annotations = lapply(seq_len(n), function(i) {
      z <- lapply(a, function(v) if (is.atomic(v) && length(v) == n && n > 1) unclass(v)[[i]] else if (is.atomic(v)) unclass(v)[[1]] else v)
      if (is.null(z[["xref"]])) z$xref <- "x"
      if (is.null(z[["yref"]])) z$yref <- "y"
      z
    })))
  }
  sc <- function(mode) { a$type <- "scatter"; if (is.null(a[["mode"]])) a$mode <- mode; a }
  a <- switch(kind,
    bars = { a$type <- "bar"; a },
    markers = sc("markers"), text = sc("text"), paths = sc("lines"),
    lines = { a <- sc("lines")
      if (length(a[["x"]]) > 1) { o <- order(unclass(a[["x"]])); n <- length(a[["x"]])
        for (k in names(a)) if (is.atomic(a[[k]]) && length(a[[k]]) == n) a[[k]] <- I(unclass(a[[k]])[o]) }
      a },
    polygons = { a <- sc("lines"); if (is.null(a[["fill"]])) a$fill <- "toself"; a },
    segments = { a <- sc("lines")
      x0 <- unclass(a[["x"]]); x1 <- unclass(a[["xend"]]); y0 <- unclass(a[["y"]]); y1 <- unclass(a[["yend"]])
      n <- max(length(x0), length(x1), length(y0), length(y1))
      a$x <- I(as.vector(rbind(rep_len(x0, n), rep_len(x1, n), NA)))
      a$y <- I(as.vector(rbind(rep_len(y0, n), rep_len(y1, n), NA)))
      a$xend <- NULL; a$yend <- NULL; a },
    a)
  if (is.null(a[["type"]])) a$type <- "scatter"
  if (a[["type"]] == "bar") {          # wie plotly: Balken ohne Kategorie (NA) weglassen
    cat_ax <- if (identical(a[["orientation"]], "h")) "y" else "x"
    v <- a[[cat_ax]]
    if (is.character(v) && anyNA(v)) { keep <- !is.na(v); n <- length(v)
      for (k in names(a)) if (is.atomic(a[[k]]) && length(a[[k]]) == n && n > 1) a[[k]] <- I(unclass(a[[k]])[keep]) }
  }
  if (a[["type"]] == "scatter" && is.null(a[["mode"]])) a$mode <- "markers"
  axn <- function(id, ax) { id <- id %||% ax; paste0(substr(id, 1, 1), "axis", substring(id, 2)) }
  axes <- lapply(names(cats), function(ax) list(name = axn(a[[paste0(ax, "axis")]], ax), cats = cats[[ax]]))
  cart <- a[["type"]] %in% c("scatter", "bar", "box", "heatmap", "contour", "histogram", "violin")
  used <- if (cart) lapply(c("x", "y"), function(ax) list(name = axn(a[[paste0(ax, "axis")]], ax), title = titles[[ax]])) else list()
  list(trace = a, axes = axes, used = used)
}

pl_build <- function(p) {
  b <- p$base
  traces <- list(); annos <- list(); lay <- p$layout
  todo <- list()
  if (length(b$args) && (!length(p$traces) || !is.null(b$args[["type"]]))) todo[[1]] <- list(kind = "trace", args = b$args, data = b$data)
  for (t in p$traces) {
    args <- if (isTRUE(t$inherit)) utils::modifyList(b$args, t$args) else t$args
    if (t$kind != "trace" && isTRUE(t$inherit) && is.null(t$args[["type"]])) args$type <- NULL
    todo[[length(todo) + 1]] <- list(kind = t$kind, args = args, data = t$data %||% (if (isTRUE(t$inherit)) b$data))
  }
  used <- list()
  for (t in todo) {
    r <- .pl_make(t$kind, t$args, t$data, lay)
    if (!is.null(r$annotations)) { annos <- c(annos, r$annotations); next }
    for (u in r$used) if (!u$name %in% vapply(used, `[[`, "", "name")) used[[length(used) + 1]] <- u
    traces[[length(traces) + 1]] <- r$trace
    for (ax in r$axes) {
      cur <- lay[[ax$name]] %||% list()
      if (is.null(cur[["categoryorder"]]) && is.null(cur[["categoryarray"]])) {
        cur$categoryorder <- "array"; cur$categoryarray <- I(unique(c(unclass(cur[["categoryarray"]]), ax$cats)))
        lay[[ax$name]] <- cur
      }
    }
  }
  if (length(annos)) lay$annotations <- c(lay$annotations %||% list(), annos)
  # Standards wie im R-Paket plotly: schmale Ränder, automargin, Achsentitel = Formel, hovermode "closest"
  lay$margin <- utils::modifyList(list(b = 40, l = 60, t = 25, r = 10), lay[["margin"]] %||% list())
  if (is.null(lay[["hovermode"]])) lay$hovermode <- "closest"
  for (u in used) {
    cur <- lay[[u$name]] %||% list()
    if (is.null(cur[["automargin"]])) cur$automargin <- TRUE
    if (!"title" %in% names(cur) && !is.null(u$title)) cur$title <- u$title
    lay[[u$name]] <- cur
  }
  cfg <- utils::modifyList(list(responsive = TRUE), p$config)
  if (!is.null(cfg[["modeBarButtonsToRemove"]])) cfg$modeBarButtonsToRemove <- I(cfg[["modeBarButtonsToRemove"]])
  list(data = traces, layout = lay, config = cfg)
}

# ---- Shiny ---------------------------------------------------------------------
plotlyOutput <- function(outputId, width = "100%", height = "400px", ...) {
  # wie bei htmlwidgets: in füllbaren Karten wächst das Diagramm mit (fill item)
  htmltools::bindFillRole(item = TRUE,
    shiny::div(id = outputId, class = "df-plotly",
               style = paste0("width:", shiny::validateCssUnit(width), ";height:", shiny::validateCssUnit(height), ";")))
}
renderPlotly <- function(expr, env = parent.frame(), quoted = FALSE) {
  func <- shiny::installExprFunction(expr, "func", env, quoted, label = "renderPlotly")
  shiny::createRenderFunction(func, function(value, session, name, ...) {
    if (is.null(value)) return(NULL)
    as.character(jsonlite::toJSON(pl_build(value), auto_unbox = TRUE, null = "null", na = "null", digits = NA, force = TRUE))
  }, plotlyOutput)
}

# Skripte für den Seitenkopf (app.R)
plotly_head <- function() shiny::tagList(
  shiny::tags$script(src = "plotly/plotly.min.js"),
  shiny::tags$script(src = "plotly/plotly-locale-de.js"),
  shiny::tags$script(src = "plotly/plotly-lite.js"))
