# The plotted columns must follow the same fit statistic as the measure tables.
.ratingFitColumns <- function(jml, statistic) {
  if (jml || identical(statistic, "plugin"))
    c(InfitMnSq = .tr("Plug-in infit MnSq"), OutfitMnSq = .tr("Plug-in outfit MnSq"))
  else c(PostInfitMnSq = .tr("Posterior infit MnSq"), PostOutfitMnSq = .tr("Posterior outfit MnSq"))
}

.ratingRaterFitData <- function(fit, rater, columns) {
  facets <- as.data.frame(fit, component = "facets")
  rows <- facets[facets$Facet == rater, , drop = FALSE]
  data.frame(Rater = as.character(rows$Level), Infit = rows[[names(columns)[1L]]],
    Outfit = rows[[names(columns)[2L]]], Ratings = rows$ObsCount)
}

.ratingRaterFitPlot <- function(rows, columns, jml) {
  span <- range(1, rows$Infit, rows$Outfit)
  pad <- max(.08, diff(span) * .14)
  limits <- c(max(0, span[1L] - pad), span[2L] + pad)
  p <- ggplot2::ggplot(rows, ggplot2::aes(x = .data$Infit, y = .data$Outfit, label = .data$Rater)) +
    ggplot2::geom_vline(xintercept = 1, colour = "grey50", linetype = "dashed") +
    ggplot2::geom_hline(yintercept = 1, colour = "grey50", linetype = "dashed") +
    ggplot2::scale_x_continuous(limits = limits) +
    ggplot2::scale_y_continuous(limits = limits) +
    ggplot2::labs(x = columns[[1L]], y = columns[[2L]]) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank(),
                   legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 36)))
  if (length(unique(rows$Ratings)) > 1L) {
    ticks <- sort(unique(rows$Ratings))
    if (length(ticks) > 5L) ticks <- ticks[round(seq(1, length(ticks), length.out = 5L))]
    p <- p + ggplot2::geom_point(ggplot2::aes(colour = .data$Ratings), size = 3.6) +
      ggplot2::scale_colour_viridis_c(begin = .08, end = .65, breaks = ticks,
        name = if (jml) .tr("Calibration ratings") else .tr("Ratings"))
  } else p <- p + ggplot2::geom_point(colour = "#26828E", size = 3.6)
  if (nrow(rows) <= 15L && max(nchar(rows$Rater)) <= 12L)
    p <- p + ggplot2::geom_text(nudge_y = .05 * diff(limits), size = 3.5, check_overlap = TRUE)
  p
}

.ratingRaterFit <- function(fit, rater, columns) {
  title <- .tr("Rater fit: infit and outfit")
  withheld <- function(text) .messageBox(title = title, text = text, position = 6)
  if (!length(rater) || !nzchar(rater)) return(withheld(.tr("Assign a rater ID to show this plot.")))
  if (!isTRUE(fit$readiness$ready))
    return(withheld(.tr("Rater fit is unavailable. Check the model summary before interpreting fit.")))
  rows <- .ratingRaterFitData(fit, rater, columns)
  valid <- is.finite(rows$Infit) & is.finite(rows$Outfit)
  if (!any(valid)) return(withheld(.tr("No rater has both a finite infit and a finite outfit value.")))
  out <- .section(title = title, position = 6)
  message <- .tr("Each point represents one rater. The dashed lines mark the model expectation of 1. Inspect the underlying ratings before judging fit. See Facet measures for all IDs and values.")
  if (any(!valid))
    message <- paste(message, .trf("Raters omitted because a fit value is unavailable: %d.", sum(!valid)))
  out[["guide"]] <- .messageBox(text = message, position = 1)
  fig <- .figure(title = .tr("Rater fit"), width = 540, height = 480, position = 2)
  fig$plotObject <- .ratingRaterFitPlot(rows[valid, , drop = FALSE], columns, identical(fit$method, "JML"))
  out[["scatter"]] <- fig
  out
}

.ratingRaterCategoryData <- function(input, observed) {
  # Wide scales use the same sparse convention as the observed counts table.
  sparse <- diff(as.double(observed$bounds)) + 1 > 20
  scores <- if (sparse) sort(unique(observed$score)) else seq.int(observed$bounds[1L], observed$bounds[2L])
  if (length(scores) > 20L) return(NULL)
  counts <- .ratingCountMatrix(observed$data[[input$rater]], observed$score, scores)
  totals <- as.integer(rowSums(counts))
  n <- nrow(counts)
  rows <- data.frame(Rater = rep(rownames(counts), times = length(scores)),
    Score = rep(scores, each = n), Count = as.integer(counts), Total = rep(totals, times = length(scores)))
  rows$Percent <- 100 * rows$Count / rows$Total
  rows
}

.ratingRaterCategoryPlot <- function(rows, percent, limit) {
  rows$value <- if (percent) rows$Percent else rows$Count
  rows$label <- if (percent) ifelse(rows$Count == 0, "0%", ifelse(rows$Percent < .1, "<0.1%",
    ifelse(rows$Percent > 99.9 & rows$Count < rows$Total, ">99.9%", sprintf("%.1f%%", rows$Percent)))) else as.character(rows$Count)
  rows$ink <- ifelse(rows$value < .48 * limit, "white", "#131D28")
  rows$Score <- factor(rows$Score, levels = unique(rows$Score))
  ids <- sprintf("%s  (n = %d)", rows$Rater, rows$Total)
  rows$Rater <- factor(ids, levels = rev(unique(ids)))
  breaks <- if (percent) seq(0, 100, 25) else unique(round(seq(0, limit, length.out = 5L)))
  ggplot2::ggplot(rows, ggplot2::aes(x = .data$Score, y = .data$Rater)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$value), colour = "white", linewidth = .6) +
    ggplot2::geom_text(ggplot2::aes(label = .data$label, colour = .data$ink), size = 3.6) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_viridis_c(begin = .05, end = .92, limits = c(0, limit), breaks = breaks,
      name = if (percent) .trf("Within rater (%%)") else .tr("Ratings")) +
    ggplot2::scale_x_discrete(expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(x = .tr("Rating category"), y = .tr("Rater")) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", panel.grid = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 42)),
      plot.margin = ggplot2::margin(6, 6, 6, 19))
}

.ratingRaterCategories <- function(input, observed, options) {
  title <- .tr("Category use by rater")
  withheld <- function(text) .messageBox(title = title, text = text, position = 21)
  if (!length(input$rater)) return(withheld(.tr("Assign a rater ID to show this plot.")))
  if (is.character(observed)) return(withheld(observed))
  data <- .ratingRaterCategoryData(input, observed)
  if (is.null(data))
    return(withheld(.tr("More than 20 categories were observed. Use the rating counts table to inspect individual scores.")))
  percent <- !identical(options$raterCategoryUnit, "count")
  guide <- .tr("Each row covers one rater's complete ratings across all criteria. The total includes endpoint ratings. Zero means the category was unused.")
  if (percent) guide <- paste(guide, .tr("Percentages use the total for that rater."))
  if (diff(as.double(observed$bounds)) + 1 > 20)
    guide <- paste(guide, .tr("Only categories observed at least once across all raters are shown."))
  out <- .section(title = title, position = 21)
  out[["guide"]] <- .messageBox(text = guide, position = 1)
  ids <- unique(data$Rater)
  limit <- if (percent) 100 else max(data$Count)
  pageSize <- 25L
  for (first in seq.int(1L, length(ids), by = pageSize)) {
    last <- min(first + pageSize - 1L, length(ids))
    part <- data[data$Rater %in% ids[first:last], , drop = FALSE]
    page <- if (length(ids) > pageSize) .trf("Raters %1$d to %2$d", first, last) else title
    fig <- .figure(title = page, position = first + 1L,
      width = max(520, 165 + 74 * length(unique(part$Score))), height = max(280, 140 + 36 * (last - first + 1L)))
    fig$plotObject <- .ratingRaterCategoryPlot(part, percent, limit)
    out[[paste0("plot", first)]] <- fig
  }
  out
}
