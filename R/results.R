# Keep the intermediate tables in engine units. Order the report only after
# all checks, including the reasons for withholding inference, have run.
.section <- function(title = "", position = 0) {
  x <- new.env(parent = emptyenv())
  attr(x, "title") <- title
  attr(x, "position") <- position
  x
}

.figure <- function(title, width, height, position) {
  list2env(list(kind = "figure", title = title, width = width, height = height,
                position = position), parent = emptyenv())
}

.messageBox <- function(text, title = "", position = 0) {
  list(kind = "message", title = title, position = position, text = text)
}

.tableResult <- function(title, data, columns, position, intervalTitle) {
  out <- list2env(list(kind = "table", title = title, position = position,
                      columns = columns, data = data, interval = intervalTitle),
                  parent = emptyenv())
  out$addFootnote <- function(text, ...) out$notes <- c(out$notes, text)
  out
}

.jamoviTable <- function(options, name, x) {
  tab <- jmvcore::Table$new(options, name, x$title)
  data <- x$data
  for (key in names(x$columns)) {
    col <- data[[key]]
    type <- if (is.integer(col)) "integer" else if (is.numeric(col)) "number" else "text"
    if (type == "text") data[[key]] <- as.character(col)
    tab$addColumn(key, title = x$columns[[key]], type = type,
                  superTitle = if (key %in% c("Lower", "Upper")) x$interval)
  }
  for (i in seq_len(nrow(data)))
    tab$addRow(rowKey = i, values = lapply(data, "[[", i))
  for (i in seq_along(x$notes)) tab$setNote(paste0("note", i), x$notes[[i]])
  tab
}

.publish <- function(parent, report, options, plots, prefix = "") {
  items <- as.list(report)
  pos <- vapply(items, function(x) if (is.null(x$kind)) attr(x, "position") else x$position, numeric(1))
  for (key in names(items)[order(pos)]) {
    item <- items[[key]]
    if (is.null(item$kind)) {
      child <- jmvcore::Group$new(options, key, attr(item, "title"))
      .publish(child, item, options, plots, paste0(prefix, key, "_"))
    } else if (item$kind == "table") {
      child <- .jamoviTable(options, key, item)
    } else if (item$kind == "figure") {
      id <- paste0(prefix, key)
      plots[[id]] <- item$plotObject
      child <- jmvcore::Image$new(options, name = id, title = item$title,
        width = item$width, height = item$height, renderFun = ".draw")
    } else if (key == "modelScript") {
      child <- jmvcore::Preformatted$new(options, key, item$title)
      child$setContent(item$text)
    } else {
      child <- jmvcore::Html$new(options, key, item$title)
      child$setContent(paste0("<p>", htmltools::htmlEscape(item$text), "</p>"))
    }
    parent$add(child)
  }
}

.quitAnalysis <- function(message) {
  stop(errorCondition(message, class = "validationError", call = NULL))
}

.tr <- function(text) {
  translate <- getOption("jamoviMfrmr.translate", identity)
  vapply(text, function(x) if (is.na(x)) x else translate(x), character(1), USE.NAMES = FALSE)
}
.trf <- function(fmt, ...) sprintf(.tr(fmt), ...)

.runReport <- function(analysis, compute, options) {
  previous <- options(jamoviMfrmr.translate = analysis$options$translate)
  on.exit(options(previous))
  report <- .section()
  compute(report, analysis$data, options)
  plots <- new.env(parent = emptyenv())
  output <- jmvcore::Group$new(analysis$options, "report", "")
  analysis$results$add(output)
  .publish(output, report, analysis$options, plots)
  plots
}
