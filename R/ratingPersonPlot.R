# Use the original, unrounded values from Person fair averages. A blank
# selection denotes the first retained person, never a replacement for a stale ID.
.ratingPersonPoints <- function(scores, id = "") {
  at <- if (length(id) && nzchar(id)) match(id, scores$Person) else 1L
  if (is.na(at) || !nrow(scores)) return(NULL)
  row <- scores[at, , drop = FALSE]
  plan <- "Estimate" %in% names(scores)
  values <- c(row$ObsAvg, row$FairM, if (plan) row$Estimate)
  labels <- c(.tr("Observed mean"), .tr("Fair(M)"), if (plan) .tr("Common-plan mean"))
  keys <- c("observed", "fair", if (plan) "plan")
  out <- data.frame(Person = as.character(row$Person), Kind = factor(keys, levels = keys),
    Measure = factor(labels, levels = rev(labels)), Rating = values,
    Lower = NA_real_, Upper = NA_real_)
  if (plan && row$Uncertainty %in% c("conditional_normal_ability_interval",
                                      "conditional_normal_posterior_approximation") &&
      all(is.finite(c(row$Lower, row$Estimate, row$Upper))) &&
      row$Lower <= row$Estimate && row$Estimate <= row$Upper) {
    out$Lower[3] <- row$Lower
    out$Upper[3] <- row$Upper
  }
  out
}

.ratingPersonPlot <- function(points, minimum, maximum) {
  span <- maximum - minimum
  breaks <- if (span <= 10) seq(minimum, maximum) else
    unique(round(seq(minimum, maximum, length.out = 6L)))
  points$Value <- ifelse(is.finite(points$Rating), sprintf("%.2f", points$Rating), "\u2014")
  bounds <- points[is.finite(points$Lower) & is.finite(points$Upper), , drop = FALSE]
  p <- ggplot2::ggplot(points, ggplot2::aes(x = .data$Rating, y = .data$Measure))
  if (nrow(bounds))
    p <- p + ggplot2::geom_segment(data = bounds, ggplot2::aes(x = .data$Lower, xend = .data$Upper,
      yend = .data$Measure), colour = "#25836D", linewidth = 1.1, lineend = "round")
  # Three viridis colours and different shapes keep the rows distinct in print.
  p + ggplot2::geom_point(ggplot2::aes(shape = .data$Kind, colour = .data$Kind), size = 4, na.rm = TRUE) +
    ggplot2::geom_text(ggplot2::aes(label = .data$Value), x = maximum + .15 * span,
      colour = "#273244", size = 3.9, fontface = "bold") +
    ggplot2::scale_shape_manual(values = c(observed = 16, fair = 18, plan = 15)) +
    ggplot2::scale_colour_manual(values = c(observed = "#443983", fair = "#26828E", plan = "#219C78")) +
    ggplot2::scale_x_continuous(breaks = breaks, limits = c(minimum, maximum + .15 * span),
      expand = ggplot2::expansion(mult = c(.035, .095))) +
    ggplot2::labs(x = .tr("Rating scale"), y = NULL) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "none", panel.grid.minor = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(colour = "#273244"),
      plot.margin = ggplot2::margin(6, 6, 6, 28))
}

.ratingPersonComparison <- function(fit, scores, options) {
  title <- .tr("Score comparison")
  points <- .ratingPersonPoints(scores, options$scorePerson)
  if (is.null(points))
    return(.messageBox(title = title, text = .tr("Select a person listed in Person fair averages."), position = 11))
  out <- .section(title = title, position = 11)
  note <- if (!isTRUE(options$commonPlan)) {
    .tr("Select a common rating plan to add the expected rating under the same conditions for everyone.")
  } else if (!"Estimate" %in% names(scores)) {
    .tr("The common plan could not be used. Check the note under Person fair averages.")
  } else if (any(is.finite(points$Lower))) {
    .trf("The line shows the conditional 95%% interval for the common-plan mean only. Calibration and plan weights are held fixed.")
  } else if (identical(scores$Uncertainty[match(points$Person[1], scores$Person)], "fixed_by_design")) {
    .tr("This person's ability is fixed. No interval is estimated.")
  } else .tr("The common-plan interval is unavailable. Check the interval status in Person fair averages.")
  if (any(!is.finite(points$Rating)))
    note <- paste(note, .tr("A dash indicates an unavailable score."))
  out[["guide"]] <- .messageBox(text = note, position = 1)
  fig <- .figure(title = .trf("Person %s", htmltools::htmlEscape(points$Person[1])),
    width = 570, height = 105 + 62 * nrow(points), position = 2)
  fig$plotObject <- .ratingPersonPlot(points, fit$rating_min, fit$rating_max)
  out[["plot"]] <- fig
  out
}
