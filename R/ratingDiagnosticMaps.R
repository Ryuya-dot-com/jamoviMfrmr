# Both maps use the same facet. The criterion column in a wide sheet is generated.
.ratingMapFacet <- function(fit, options, wide) {
  facets <- fit$encoding$base_facets
  if (isTRUE(options$mapsByCriterion) && wide) return(utils::tail(facets, 1L))
  key <- if (isTRUE(options$mapsByCriterion)) options$criterion else options$rater
  if (!length(key) || !nzchar(key)) return(NULL)
  if (key %in% facets) key
}

.ratingPathwayPlot <- function(fit, facet, statistic, columns, rater) {
  # Keep the engine's screening-independent coordinates, finite rows, fixed
  # locations and intervals. The two reference lines are descriptive.
  basis <- if ("InfitMnSq" %in% names(columns)) "plugin" else "posterior"
  engine <- plot(fit, type = "pathway", facet = facet, palette = "viridis",
                 fit_statistic = statistic, fit_method = basis)
  rows <- engine$data
  if (!nrow(rows)) return(NULL)
  rows$Level <- as.character(rows$Level)
  rows$Ratings <- rows$ObsCount
  rows$Fixed <- as.logical(rows$Fixed)
  rows$Low[rows$Fixed] <- rows$High[rows$Fixed] <- NA_real_
  x <- if (statistic == "outfit") columns[[2L]] else columns[[1L]]
  y <- if (rater) .tr("Rater severity (logits)") else .tr("Criterion difficulty (logits)")
  p <- ggplot2::ggplot(rows, ggplot2::aes(x = .data$FitMnSq, y = .data$Estimate, label = .data$Level)) +
    ggplot2::geom_vline(xintercept = 1, colour = "grey50", linetype = "dashed") +
    ggplot2::geom_hline(yintercept = 0, colour = "grey50", linetype = "dotted") +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$Low, ymax = .data$High),
      width = 0, colour = "#26828E", linewidth = .75, na.rm = TRUE) +
    ggplot2::scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 23), guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(.12, .23), add = .03)) +
    ggplot2::labs(x = x, y = y) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank(),
                   legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 36)))
  if (length(unique(rows$Ratings)) > 1L) {
    ticks <- sort(unique(rows$Ratings))
    if (length(ticks) > 5L) ticks <- ticks[round(seq(1, length(ticks), length.out = 5L))]
    p <- p + ggplot2::geom_point(ggplot2::aes(shape = .data$Fixed, colour = .data$Ratings),
      fill = "white", size = 3.6) +
      ggplot2::scale_colour_viridis_c(begin = .08, end = .64, breaks = ticks,
        name = if (fit$method == "JML") .tr("Calibration ratings") else .tr("Ratings"))
  } else p <- p + ggplot2::geom_point(ggplot2::aes(shape = .data$Fixed),
    colour = "#443983", fill = "white", size = 3.6)
  if (nrow(rows) <= 15L && max(nchar(rows$Level)) <= 12L) {
    offset <- .04 * max(.1, diff(range(1, rows$FitMnSq)))
    p <- p + ggplot2::geom_text(nudge_x = offset, hjust = 0, size = 3.5, check_overlap = TRUE)
  }
  p
}

.ratingPathwayMap <- function(fit, facet, options, columns, reason) {
  title <- .tr("Pathway map")
  withheld <- function(msg) .messageBox(title = title, text = msg, position = 13)
  if (length(reason)) return(withheld(reason))
  if (fit$connectivity$n_subsets > 1L)
    return(withheld(.tr("The rating design contains disconnected groups. A common pathway map is unavailable.")))
  statistic <- if (identical(options$pathwayStatistic, "outfit")) "outfit" else "infit"
  rater <- !isTRUE(options$mapsByCriterion)
  p <- .ratingPathwayPlot(fit, facet, statistic, columns, rater)
  if (is.null(p)) return(withheld(.tr("No level has both a finite measure and a finite fit value.")))
  out <- .section(title = title, position = 13)
  guide <- c(if (rater) .tr("Higher points indicate stricter raters.") else .tr("Higher points indicate harder criteria."),
    .tr("The vertical line marks expected fit (1). The horizontal line marks zero logits. Points to the right of 1 show more variation than predicted."),
    .tr("Vertical intervals use the adjusted SE from the pathway plot when available. See Facet measures for IDs and rating counts."),
    if (any(p$data$Fixed)) .tr("Open diamonds indicate fixed locations without an estimated interval."))
  out[["guide"]] <- .messageBox(text = paste(guide, collapse = " "), position = 1)
  fig <- .figure(title = if (rater) .tr("Severity and fit") else .tr("Difficulty and fit"),
    width = 565, height = 445, position = 2)
  fig$plotObject <- p
  out[["plot"]] <- fig
  out
}

# Each cell keeps one *actual* rating, not an average of residuals. Break
# ties by retained input order (and criterion order within a wide row).
.ratingResidualCells <- function(fit, facet, flagged = FALSE, page = 1L) {
  enc <- fit$encoding
  data <- enc$retained_data
  residual <- stats::residuals(fit, type = "pearson")
  if (!any(is.finite(residual))) return(.tr("No finite Pearson residuals are available."))
  persons <- as.character(data[[enc$person_col]])
  levels <- as.character(data[[facet]])
  people <- unique(persons)
  if (flagged) people <- people[people %in% persons[is.finite(residual) & abs(residual) >= 2]]
  if (!length(people)) return(.tr("No person has an absolute Pearson residual of at least 2."))
  ids <- unique(levels)
  # Form a grid for the requested page only, even for sparse assignments.
  across <- ceiling(length(ids) / 10)
  pages <- ceiling(length(people) / 20) * across
  if (length(page) != 1L || !is.numeric(page) || !is.finite(page) || page != trunc(page) || page < 1L || page > pages)
    return(.trf("Choose a residual map page from 1 to %d.", pages))
  start <- 1 + ((page - 1) %/% across) * 20
  left <- 1 + ((page - 1) %% across) * 10
  people <- people[start:min(length(people), start + 19)]
  ids <- ids[left:min(length(ids), left + 9)]
  keys <- match(persons, people) + (match(levels, ids) - 1L) * length(people)
  grid <- expand.grid(Person = people, Level = ids, stringsAsFactors = FALSE)
  usable <- which(is.finite(residual) & !is.na(keys))
  ranked <- usable[order(-abs(residual[usable]), usable)]
  at <- ranked[match(seq_len(nrow(grid)), keys[ranked])]
  grid$Total <- tabulate(keys, nbins = nrow(grid))
  grid$Used <- tabulate(keys[usable], nbins = nrow(grid))
  grid$index <- at
  grid$Pearson <- residual[at]
  list(grid = grid, pages = pages, page = page,
       limit = max(2, abs(residual[is.finite(residual)])), expected = stats::fitted(fit, type = "response"))
}

.ratingResidualPlot <- function(cells, rater) {
  grid <- cells$grid
  grid$Person <- factor(grid$Person, levels = rev(unique(grid$Person)))
  grid$Level <- factor(grid$Level, levels = unique(grid$Level))
  z <- grid$Pearson
  grid$label <- ifelse(grid$Total == 0L, "\u2014", ifelse(!is.finite(z), "?",
    paste0(ifelse(abs(z) < .005, "0.00", sprintf("%+.2f", z)), ifelse(abs(z) >= 2, "*", ""))))
  grid$ink <- ifelse(is.finite(z) & abs(z) >= .63 * cells$limit, "white", "#172331")
  ggplot2::ggplot(grid, ggplot2::aes(x = .data$Level, y = .data$Person)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$Pearson), colour = "white", linewidth = .6) +
    ggplot2::geom_text(ggplot2::aes(label = .data$label, colour = .data$ink), size = 3.5) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient2(name = .tr("Pearson residual"), midpoint = 0,
      low = "#440154", mid = "#F8F9F5", high = "#006961",
      limits = c(-cells$limit, cells$limit), na.value = "#DFE5E9") +
    ggplot2::scale_x_discrete(expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(x = if (rater) .tr("Rater") else .tr("Criterion"), y = .tr("Person")) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", panel.grid = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 20)),
      axis.text.x = ggplot2::element_text(angle = if (max(nchar(as.character(grid$Level))) > 10L) 45 else 0,
        hjust = if (max(nchar(as.character(grid$Level))) > 10L) 1 else .5))
}

.ratingResidualDetails <- function(fit, cells, source, response, labels) {
  enc <- fit$encoding
  ids <- unique(c(enc$person_col, response, enc$base_facets, enc$score_col))
  g <- cells$grid
  g <- g[is.finite(g$Pearson), , drop = FALSE]
  g <- g[order(-abs(g$Pearson), g$index), , drop = FALSE]
  data <- enc$retained_data[g$index, ids, drop = FALSE]
  names(data) <- paste0("field", seq_along(ids))
  columns <- stats::setNames(.ratingLabels(ids, labels), names(data))
  data$source <- source[g$index]
  data$expected <- cells$expected[g$index]
  data$residual <- g$Pearson
  data$used <- g$Used
  data$total <- g$Total
  list(data = data, columns = c(source = .tr("Input row"), columns, expected = .tr("Expected rating"),
    residual = .tr("Standardized residual"), used = .tr("Finite residuals"), total = .tr("Ratings in cell")))
}

.ratingResidualMap <- function(fit, facet, options, reason, source, response, labels) {
  title <- .tr("Residual heatmap by person")
  withheld <- function(msg) .messageBox(title = title, text = msg, position = 14)
  if (length(reason)) return(withheld(reason))
  page <- if (is.null(options$residualPage)) 1L else options$residualPage
  cells <- .ratingResidualCells(fit, facet, isTRUE(options$residualFlagged), page)
  if (is.character(cells)) return(withheld(cells))
  grid <- cells$grid
  out <- .section(title = title, position = 14)
  guide <- c(if (cells$pages > 1L) .trf("Page %1$d of %2$d.", page, cells$pages),
    .tr("Each cell shows the rating with the largest absolute Pearson residual. Teal (+) means higher than expected and purple (-) means lower."),
    .tr("An asterisk marks an absolute residual of at least 2 before rounding. A dash means no retained rating. A question mark means no finite residual."))
  out[["guide"]] <- .messageBox(text = paste(guide, collapse = " "), position = 1)
  fig <- .figure(title = .tr("Largest absolute residual with its sign"),
    width = max(510, 150 + 87 * length(unique(grid$Level))),
    height = max(300, 155 + 36 * length(unique(grid$Person))), position = 2)
  fig$plotObject <- .ratingResidualPlot(cells, !isTRUE(options$mapsByCriterion))
  out[["plot"]] <- fig
  if (isTRUE(options$residualDetails) && any(is.finite(grid$Pearson))) {
    rows <- .ratingResidualDetails(fit, cells, source, response, labels)
    tab <- .ratingScaleTable(.tr("Ratings shown in the heatmap"), rows$data, rows$columns, 3)
    tab$addFootnote(.tr("One row per displayed value. Ties use the first retained rating. Select Unexpected ratings for all absolute residuals of at least 2."))
    out[["ratings"]] <- tab
  }
  out
}
