# Compare original ratings before calibration. Every non-rater facet is part
# of the matching key, even when the display is filtered to one criterion.
.ratingMatchedData <- function(input, observed, options) {
  if (!length(input$rater)) return(.tr("Assign a Rater ID to compare ratings."))
  if (!length(input$response))
    return(.tr("Assign an essay or recording ID, or indicate that the person ID identifies the work."))
  if (is.character(observed)) return(observed)
  d <- observed$data
  facets <- setdiff(input$facets, input$rater)
  keys <- unique(c(input$person, input$response, facets))
  chosen <- function(x) length(x) == 1L && !is.na(x) && nzchar(x)
  keep <- !is.na(d[[input$response]])
  missing <- sum(!keep)
  if (chosen(options$workPerson)) keep <- keep & d[[input$person]] == trimws(options$workPerson)
  if (input$response != input$person && chosen(options$workResponse))
    keep <- keep & d[[input$response]] == trimws(options$workResponse)
  if (identical(options$layout, "wide")) {
    if (chosen(options$workWideCriterion))
      keep <- keep & d[[input$criterion]] == options$workWideCriterion
  } else if (chosen(options$workFacet) && chosen(options$workLevel)) {
    facet <- options$workFacet
    if (!facet %in% facets) return(.tr("Enter the name of the assigned criterion or another facet."))
    keep <- keep & d[[facet]] == trimws(options$workLevel)
  }
  d <- d[keep, , drop = FALSE]
  source <- observed$source[keep]
  # Integer codes avoid collisions if an ID contains spaces or punctuation.
  codes <- lapply(d[keys], function(x) match(x, unique(x)))
  key <- if (nrow(d)) do.call(paste, unname(codes)) else character()
  group <- match(key, unique(key))
  rater <- d[[input$rater]]
  repeated <- duplicated(data.frame(group, rater))
  n <- tabulate(group[!repeated], nbins = length(unique(group)))
  ambiguous <- tabulate(group[repeated], nbins = length(n)) > 0L
  eligible <- which(n > 1L & !ambiguous)
  notes <- c(if (missing) .trf("Ratings on the sheet excluded for missing work IDs: %d.", missing),
    if (any(ambiguous)) .trf("Combinations excluded because a rater scored them more than once: %d. Check repeated entries or add an occasion to Other facets.", sum(ambiguous)))
  if (!length(eligible))
    return(paste(c(.tr("No matching ratings from two different raters were found for this selection."), notes), collapse = " "))

  score <- d[[input$score]]
  first <- match(eligible, group)
  differs <- eligible %in% group[score != score[match(group, group)]]
  notes <- c(.trf("Raters gave different scores on %1$d of %2$d matched combinations.", sum(differs), length(eligible)), notes)
  if (isTRUE(options$workDifferences)) {
    eligible <- eligible[differs]
    first <- first[differs]
    if (!length(eligible))
      return(paste(c(notes, .tr("Clear the disagreements filter to see matching scores.")), collapse = " "))
  }
  page <- if (is.null(options$workPage)) 1L else options$workPage
  pages <- ceiling(length(eligible) / 12L)
  if (!is.numeric(page) || length(page) != 1L || !is.finite(page) ||
      page != trunc(page) || page < 1L || page > pages)
    return(.trf("Choose a matched ratings page from 1 to %d.", pages))
  if (pages > 1L) notes <- c(notes, .trf("Page %1$d of %2$d.", page, pages))
  idx <- seq.int(1L + (page - 1L) * 12L, min(page * 12L, length(eligible)))
  unit <- match(group, eligible[idx])
  rows <- which(!is.na(unit))
  rows <- rows[order(unit[rows], rater[rows])]
  ids <- c(keys, input$rater, input$score)
  fields <- d[rows, ids, drop = FALSE]
  names(fields) <- paste0("field", seq_along(ids))
  columns <- c(number = .tr("Match"), source = .tr("Input row"),
    stats::setNames(.ratingLabels(ids, input$displayLabels), names(fields)))
  details <- data.frame(number = idx[unit[rows]], source = source[rows], fields, check.names = FALSE)
  labels <- do.call(paste, c(unname(as.list(d[first[idx], keys, drop = FALSE])), sep = " \u00b7 "))
  labels <- ifelse(nchar(labels) > 42L, paste0("#", idx), paste0(idx, "   ", labels))
  list(details = details, columns = columns, labels = labels, rater = rater[rows],
    unit = unit[rows], score = score[rows], bounds = observed$bounds, notes = notes)
}

.ratingMatchedPlot <- function(matches) {
  raters <- sort(unique(matches$rater))
  labels <- matches$labels
  grid <- expand.grid(Work = labels, Rater = raters, stringsAsFactors = FALSE)
  at <- matches$unit + (match(matches$rater, raters) - 1L) * length(labels)
  grid$Rating <- NA_real_
  grid$Rating[at] <- matches$score
  grid$Work <- factor(grid$Work, levels = rev(labels))
  grid$Rater <- factor(grid$Rater, levels = raters)
  bounds <- matches$bounds
  if (diff(bounds) == 0) bounds <- bounds + c(-1, 1)
  grid$label <- ifelse(is.na(grid$Rating), "\u2014", as.character(grid$Rating))
  grid$ink <- ifelse(is.finite(grid$Rating) & grid$Rating < mean(bounds), "white", "#11202B")
  # Keep colours tied to the full rubric when filtering.
  values <- sort(unique(matches$score))
  palette <- ggplot2::scale_fill_viridis_c(begin = .08, end = .94)$palette
  colours <- palette((values - bounds[1]) / diff(bounds))
  grid$Score <- factor(grid$Rating, levels = values)
  ggplot2::ggplot(grid, ggplot2::aes(x = .data$Rater, y = .data$Work)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$Score), colour = "white", linewidth = .85) +
    ggplot2::geom_text(ggplot2::aes(label = .data$label, colour = .data$ink), size = 4) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_manual(values = colours, na.value = "#E2E8EC", guide = "none") +
    ggplot2::scale_x_discrete(expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(x = .tr("Rater"), y = NULL) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x =
      ggplot2::element_text(angle = if (max(nchar(raters)) > 10L) 45 else 0,
        hjust = if (max(nchar(raters)) > 10L) 1 else .5))
}

.ratingMatchedWork <- function(input, observed, options) {
  title <- .tr("Ratings of the same work")
  rows <- .ratingMatchedData(input, observed, options)
  if (is.character(rows)) return(.messageBox(title = title, text = rows, position = 11))
  out <- .section(title = title, position = 11)
  n <- length(unique(rows$rater))
  showPlot <- n <= 12L
  guide <- c(rows$notes, .tr("Each match has the same person, work and other facet levels. These are observed ratings. A difference on one match does not establish rater severity."),
    .tr("Equal totals can hide differences by criterion. Compare each rating with the training benchmark separately."),
    if (showPlot) .tr("A dash means no usable rating. Match numbers link the plot to the input rows.")
    else .tr("More than 12 raters appear on this page. Use the table or narrow the selection to show the plot."))
  out[["guide"]] <- .messageBox(text = paste(guide, collapse = " "), position = 1)
  if (showPlot) {
    plot <- .figure(title = .tr("Scores by rater"), width = max(590, 310 + 75 * n),
      height = max(210, 92 + 42 * length(rows$labels)), position = 2)
    plot$plotObject <- .ratingMatchedPlot(rows)
    out[["plot"]] <- plot
  }
  out[["ratings"]] <- .ratingScaleTable(.tr("Matched input ratings"), rows$details, rows$columns, 3)
  out
}
