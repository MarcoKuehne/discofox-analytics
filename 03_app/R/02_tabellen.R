# =============================================================================
# 02_tabellen.R – schlanker Ersatz für das R-Paket DT
#
# DT zieht über htmlwidgets u. a. rmarkdown, knitr und stringi nach sich (im Browser/Shinylive
# viele MB). Diese Datei bietet die genutzten Funktionen mit gleichen Namen:
#   datatable(), renderDT(), DTOutput(), JS(), formatRound(), formatDate()
# Gezeichnet wird mit www/tabellen/tabellen.js: Sortieren per Klick auf die Kopfzeile, Suche,
# Spaltenfilter (Textfeld), Blättern, Zeilenauswahl (input$<id>_rows_selected), rowCallback.
# =============================================================================

JS <- function(...) structure(paste(..., collapse = "\n"), class = "JS_EVAL")

datatable <- function(data, options = list(), rownames = FALSE, escape = TRUE, colnames = NULL,
                      filter = "none", selection = "none", caption = NULL, ...) {
  data <- as.data.frame(data, stringsAsFactors = FALSE, check.names = FALSE)
  if (isTRUE(rownames)) data <- cbind(` ` = rownames(data), data, stringsAsFactors = FALSE)
  if (is.list(selection)) selection <- selection$mode %||% "single"
  structure(list(data = data, options = options, escape = escape, colnames = colnames %||% names(data),
                 filter = if (is.list(filter)) "top" else filter, selection = selection, caption = caption,
                 formats = list()), class = "dtl")
}
.dt_cols <- function(dt, columns) if (is.numeric(columns)) names(dt$data)[columns] else columns
formatRound <- function(table, columns, digits = 2, mark = "", dec.mark = getOption("OutDec"), ...) {
  for (k in .dt_cols(table, columns)) table$formats[[k]] <- list(digits = digits, mark = mark, dec = dec.mark)
  table
}
formatDate <- function(table, columns, method = "toDateString", params = NULL, ...) table   # Datum wird ohnehin TT.MM.JJJJ

.dt_num <- function(x) {
  out <- ifelse(is.na(x), "", ifelse(x == round(x) & abs(x) < 1e15, sprintf("%.0f", x), sub("0+$", "", sprintf("%.6f", x))))
  sub("\\.$", "", out)
}
.dt_esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }

.dt_spec <- function(dt) {
  d <- dt$data
  o <- utils::modifyList(getOption("DT.options", list()), dt$options)
  esc <- dt$escape
  esc_col <- function(j) if (isTRUE(esc)) TRUE else if (isFALSE(esc)) FALSE else
    !(j %in% (if (is.numeric(esc)) abs(esc) else match(esc, names(d))))
  hidden <- integer()
  for (cd in o$columnDefs %||% list()) if (isFALSE(cd$visible)) hidden <- c(hidden, as.integer(unlist(cd$targets)))
  cols <- list(); disp <- list(); sortv <- list()
  for (j in seq_along(d)) {
    x <- d[[j]]; nm <- names(d)[j]; type <- "text"; s <- NULL
    if (is.factor(x)) x <- as.character(x)
    if (inherits(x, "Date")) { type <- "date"; s <- format(x, "%Y-%m-%d"); v <- ifelse(is.na(x), "", format(x, "%d.%m.%Y")) }
    else if (inherits(x, "POSIXt")) { type <- "date"; s <- format(x, "%Y-%m-%dT%H:%M"); v <- ifelse(is.na(x), "", format(x, "%d.%m.%Y %H:%M")) }
    else if (is.numeric(x)) {
      type <- "num"; s <- ifelse(is.na(x), NA, x)
      f <- dt$formats[[nm]]
      v <- if (is.null(f)) .dt_num(x) else ifelse(is.na(x), "", formatC(x, format = "f", digits = f$digits, big.mark = f$mark, decimal.mark = f$dec))
    }
    else if (is.logical(x)) v <- ifelse(is.na(x), "", ifelse(x, "true", "false"))
    else v <- ifelse(is.na(x), "", as.character(x))
    if (type != "num" && esc_col(j)) v <- .dt_esc(v)
    cols[[j]] <- list(name = .dt_esc(as.character(dt$colnames[j] %||% nm)), type = type, visible = !((j - 1L) %in% hidden))
    disp[[j]] <- as.character(unname(v))
    sortv[[j]] <- if (is.null(s)) NULL else unname(s)
  }
  m <- if (nrow(d)) do.call(cbind, disp) else NULL
  rows <- if (nrow(d)) lapply(seq_len(nrow(d)), function(i) I(unname(m[i, ]))) else list()
  sortv <- lapply(sortv, function(z) if (is.null(z)) NULL else I(z))
  lang <- o$language %||% list()
  list(cols = cols, rows = rows, sort = sortv,
       opt = list(pageLength = o$pageLength %||% 10, dom = o$dom %||% "lftip", ordering = !isFALSE(o$ordering),
                  order = o$order %||% list(), filter = identical(dt$filter, "top"), selection = dt$selection,
                  rowCallback = if (!is.null(o$rowCallback)) as.character(o$rowCallback) else NULL,
                  caption = if (!is.null(dt$caption)) as.character(dt$caption) else NULL,
                  search = lang$search %||% "Suche:", info = lang$info %||% "_START_–_END_ von _TOTAL_",
                  zero = lang$zeroRecords %||% "Keine Treffer"))
}

DTOutput <- function(outputId, width = "100%", height = "auto", ...) shiny::div(id = outputId, class = "df-dt", style = paste0("width:", width, ";"))
dataTableOutput <- DTOutput
renderDT <- function(expr, server = TRUE, env = parent.frame(), quoted = FALSE, ...) {
  func <- shiny::installExprFunction(expr, "func", env, quoted, label = "renderDT")
  shiny::createRenderFunction(func, function(value, session, name, ...) {
    if (is.null(value)) return(NULL)
    if (is.data.frame(value)) value <- datatable(value)
    as.character(jsonlite::toJSON(.dt_spec(value), auto_unbox = TRUE, null = "null", na = "null", digits = NA))
  }, DTOutput)
}

# datatable() innerhalb von renderUI(): als einfache, statische Tabelle ausgeben
.dt_as_tags <- function(x, ...) {
  s <- .dt_spec(x)
  vis <- which(vapply(s$cols, function(c) isTRUE(c$visible), TRUE))
  shiny::div(class = "df-dt-wrap", shiny::tags$table(class = "table table-sm df-dt-table",
    shiny::tags$thead(shiny::tags$tr(lapply(s$cols[vis], function(c) shiny::tags$th(class = if (c$type == "num") "df-num", shiny::HTML(c$name))))),
    shiny::tags$tbody(lapply(s$rows, function(r) shiny::tags$tr(lapply(vis, function(j)
      shiny::tags$td(class = if (s$cols[[j]]$type == "num") "df-num", shiny::HTML(r[[j]]))))))))
}
registerS3method("as.tags", "dtl", .dt_as_tags, envir = asNamespace("htmltools"))

tabellen_head <- function() shiny::tagList(
  shiny::tags$link(rel = "stylesheet", href = "tabellen/tabellen.css"),
  shiny::tags$script(src = "tabellen/tabellen.js"))
