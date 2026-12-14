# The pinned engine returns formatted English text. Capture its values verbatim so
# column names, participant IDs and formatted numbers never become translation keys.
.ratingFormatMessage <- function(text, formats) {
  for (format in formats) {
    pattern <- paste0("^\\Q", gsub("%s", "\\E(.+?)\\Q", format, fixed = TRUE), "\\E$")
    fields <- regmatches(text, regexec(pattern, text, perl = TRUE))[[1L]]
    if (length(fields))
      return(do.call(sprintf, c(.tr(format), as.list(fields[-1L]))))
  }
  text
}

# The engine numbers expanded rating rows. All messages refer to the active scoring sheet.
.ratingSourceMessage <- function(message, options) {
  if (!identical(options$layout, "wide")) return(message)
  if (startsWith(message, "Omitted ")) {
    pattern <- "(?<=First row: )[0-9]+"
  } else if (startsWith(message, "Missing intermediate score categories.") ||
             startsWith(message, "Observed scores fall outside [")) {
    pattern <- "(?<=at input row )[0-9]+"
  } else return(message)
  positions <- gregexpr(pattern, message, perl = TRUE)
  rows <- as.integer(regmatches(message, positions)[[1L]])
  sheetRows <- 1L + (rows - 1L) %/% length(options$criteria)
  regmatches(message, positions) <- list(as.character(sheetRows))
  message
}

.ratingEngineWarning <- function(note) {
  gap <- "Missing intermediate score categories. Preserved rubric codes. Observed score (count): %s."
  if (startsWith(note, "Missing intermediate score categories.")) {
    parts <- strsplit(note, " Single ratings next to a gap: ", fixed = TRUE)[[1L]]
    summary <- .ratingFormatMessage(parts[1L], gap)
    if (length(parts) == 1L) return(summary)
    singles <- strsplit(sub("\\.$", "", parts[2L]), ", ", fixed = TRUE)[[1L]]
    singles <- vapply(singles, .ratingFormatMessage, character(1), formats = "%s at input row %s")
    return(paste(summary, .trf("Single ratings next to a gap: %s.", paste(singles, collapse = ", "))))
  }
  .ratingFormatMessage(.tr(note), c(
    "Omitted %s rating row(s). First row: %s. Missing IDs: %s, missing scores: %s, missing weights: %s, zero weights: %s.",
    "Observed scores fall outside [`rating_min`, `rating_max`]: %s at input row %s.",
    "Trimmed whitespace in rating IDs: %s.",
    "Repeated person-facet cells: %s additional rating row(s). Review repeat occasions before inference (or set `repeated_ratings = 'independent'` for independent repeat occasions).",
    "Repeated person-facet cells: %s additional rating row(s). Unused column(s) in `data` that distinguish these rows: %s. Did you omit a facet in `facets = c(...)`? Otherwise review repeat occasions before inference (or set `repeated_ratings = 'independent'`).",
    "Disconnected rating design detected (%s disjoint subsets across Person and active facets). Relative locations across subsets are not jointly identified without common links or anchors; inspect check_mfrm_connectivity().",
    "The Person-by-%s graph has %s components with no shared persons between them. Cross-component comparisons rely on calibration assumptions or anchors.",
    "The Person-by-%s graph loses connectivity if an individual linking person is removed: %s.",
    "Additive facet design matrix is rank-deficient across (%s): rank %s < %s free facet parameters (nullity = %s). Check for confounded facets (e.g., nested/panel-mode-cohort collinearity) or supply identifying anchors.",
    "No finite structural %s estimate: a likelihood-increasing boundary direction was detected. Inference requires review."
  ))
}

.ratingCriterionThresholds <- function(fit, focus = NULL) {
  steps <- fit$steps
  if (length(focus)) steps <- steps[steps$ScaleLevel == focus, , drop = FALSE]
  if (!fit$readiness$ready) {
    steps$Estimate[] <- NA_real_
    steps$ModelSE[] <- NA_real_
  }
  table <- .ratingScaleTable(.tr("Category thresholds by criterion"), steps,
    c(ScaleLevel = .tr("Criterion"), FromCategory = .tr("From"), ToCategory = .tr("To"),
      Estimate = .tr("Threshold (logits)"), ModelSE = .tr("Model SE")), 5)
  table$addFootnote(.tr("Thresholds are offsets from each criterion's location. Each row compares two adjacent categories."))
  for (criterion in unique(steps$ScaleLevel)) {
    group <- steps[steps$ScaleLevel == criterion, , drop = FALSE]
    group <- group[order(group$StepIndex), , drop = FALSE]
    reversed <- which(diff(group$Estimate) < 0) + 1L
    if (length(reversed))
      table$addFootnote(.trf("%1$s: the threshold entering category %2$s is below the preceding threshold.",
        criterion, paste(group$ToCategory[reversed], collapse = ", ")))
  }
  if (!fit$readiness$ready) {
    counts <- .ratingCategories(fit, fit$encoding$step_facet)
    unused <- counts[counts$count == 0L & counts$level %in% steps$ScaleLevel, , drop = FALSE]
    for (criterion in unique(unused$level))
      table$addFootnote(.trf("%1$s: no ratings in declared categories %2$s.",
        criterion, paste(unused$category[unused$level == criterion], collapse = ", ")))
    table$addFootnote(paste(.ratingStatus(fit$readiness$reason_codes), collapse = "; "))
  }
  table
}

# Keep the engine's level order, shapes and line types. On white backgrounds
# avoid the brightest yellow for narrow lines, points and axis marks.
.ratingViridisLines <- function(p) {
  scale <- p$scales$get_scales("colour")
  if (!is.null(scale) && scale$is_discrete()) {
    original <- scale$palette
    scale$palette <- function(n) {
      values <- original(n)
      values[] <- grDevices::hcl.colors(101L, "viridis")[round(seq(8, 69, length.out = length(values)))]
      values
    }
  }
  p
}

.ratingScalePlot <- function(fit, type, wide = FALSE, focus = NULL) {
  p <- .ratingViridisLines(plot(fit, type = type, palette = "viridis"))
  if (type == "category_curves") {
    if (length(focus)) {
      if (!focus %in% p$data$ScaleGroup)
        return(ggplot2::ggplot() + ggplot2::theme_void() +
          ggplot2::labs(title = .trf("No estimated category curves for %s.", focus)))
      p$data <- p$data[p$data$ScaleGroup == focus, , drop = FALSE]
      for (layer in p$layers) {
        data <- layer$data
        if (is.data.frame(data) && "ScaleGroup" %in% names(data))
          layer$data <- data[data$ScaleGroup == focus, , drop = FALSE]
      }
    }
    for (key in c("colour", "linetype", "shape")) {
      scale <- p$scales$get_scales(key)
      scale$name <- .tr("Category")
    }
    # Desktop separates linetype from colour unless all symbols share one key.
    categories <- levels(droplevels(p$data$Category))
    symbols <- lapply(c("shape", "linetype"), function(aes)
      unname(p$scales$get_scales(aes)$palette(length(categories))[categories]))
    names(symbols) <- c("shape", "linetype")
    peak <- stats::ave(p$data$Probability, p$data$ScaleGroup, p$data$ThetaIdx, FUN = max)
    modal <- p$data
    modal$Probability[modal$Probability < peak] <- NA_real_
    return(p + ggplot2::geom_line(data = modal, linewidth = 1.6, show.legend = FALSE, na.rm = TRUE) +
      ggplot2::guides(colour = ggplot2::guide_legend(override.aes = symbols),
                      shape = "none", linetype = "none") +
      ggplot2::theme(legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 24))) +
      ggplot2::labs(x = .tr("Latent Measure Relative to Element Location (Logits)"),
                    y = .tr("Category Response Probability"),
                    subtitle = .tr("Bold lines show the most probable category. Dotted lines show thresholds.")))
  }

  p$labels$x <- .ratingFormatMessage(p$labels$x, c("Person count (N = %s; bin width %s logits)", "Person ability (N = %s)"))
  p$labels$y <- .tr("Logits")
  p$labels$subtitle <- .tr("Higher positions indicate higher ability, difficulty or severity.")
  axis <- p$scales$get_scales("x")
  facets <- unique(fit$facets$Facet[is.finite(fit$facets$Estimate)])
  stepColumn <- length(facets) + 2L
  # Histogram ticks and fitted facets precede the engine's step and fair-average columns.
  generated <- axis$breaks < 2 | axis$breaks >= stepColumn
  axis$labels[generated] <- .tr(axis$labels[generated])
  if (wide && .tr("Criterion") != "Criterion") {
    # Wide input adds one criterion facet after the user-assigned facets.
    criterion <- utils::tail(fit$encoding$base_facets, 1L)
    column <- match(criterion, facets)
    if (!is.na(column))
      axis$labels[axis$breaks == column + 1L] <- .ratingWideLabels(
        names(fit$encoding$retained_data), criterion, fit$encoding$score_col)[[criterion]]
  }
  steps <- fit$steps
  for (layer in p$layers) {
    d <- layer$data
    if (!is.data.frame(d) || !all(c("XPos", "Label", "Element") %in% names(d))) next
    rows <- which(d$XPos == stepColumn)
    if (length(rows)) {
      byCriterion <- fit$model != "RSM"
      ids <- if (byCriterion) paste(steps$ScaleLevel, steps$Step, sep = ":") else steps$Step
      i <- match(d$Element[rows], ids)
      labels <- .trf("%1$s to %2$s", steps$FromCategory[i], steps$ToCategory[i])
      layer$data$Label[rows] <- if (byCriterion) paste(steps$ScaleLevel[i], labels) else labels
    }
  }
  ability <- fit$person$Estimate
  fixed <- is.finite(ability) & fit$person$ScoreMethod %in% "fixed_anchor"
  omitted <- sum(!is.finite(ability))
  if (any(fixed)) {
    marks <- data.frame(Ability = unique(ability[fixed]))
    # The first histogram tick is the zero-count edge of every bar.
    p <- p + ggplot2::geom_point(data = marks, ggplot2::aes(y = .data$Ability),
      x = axis$breaks[1L], shape = 23, fill = "white", colour = "black", size = 2.5)
  }
  notes <- c(if (any(fixed)) .trf("Persons with fixed abilities in the histogram: %d. Open diamonds mark their locations.", sum(fixed)),
             if (omitted) .trf("Persons omitted because their measure is not finite: %d.", omitted))
  if (length(notes)) p <- p + ggplot2::labs(caption = paste(notes, collapse = "\n"))
  p
}

.ratingForestLabels <- function(rows) {
  number <- function(x) sprintf("%.2f", round(x, 2) + 0)
  value <- number(rows$Estimate)
  positive <- is.finite(rows$Estimate) & round(rows$Estimate, 2) > 0
  value[positive] <- paste0("+", value[positive])
  interval <- is.finite(rows$Lower) & is.finite(rows$Upper)
  value[interval] <- paste0(value[interval], "  [", number(rows$Lower[interval]), ", ", number(rows$Upper[interval]), "]")
  value[rows$Fixed] <- paste(value[rows$Fixed], .tr("(fixed)"))
  value[!is.finite(rows$Estimate)] <- "\u2014"
  # Labels follow the plotted order, from bottom to top.
  paste0("n = ", rows$ObsCount, "    ", value)[match(levels(rows$Level), rows$Level)]
}

.ratingForestPlot <- function(rows, limits) {
  rows$Level <- factor(rows$Level, levels = rev(rows$Level))
  ggplot2::ggplot(rows, ggplot2::aes(y = as.numeric(.data$Level))) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
    ggplot2::geom_segment(ggplot2::aes(x = .data$Lower, xend = .data$Upper, yend = as.numeric(.data$Level)), colour = "#21918C", linewidth = .7, na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(x = .data$Estimate, shape = .data$Fixed), colour = "#443983", fill = "white", size = 2.5, na.rm = TRUE) +
    ggplot2::scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 23), guide = "none") +
    ggplot2::scale_x_continuous(limits = limits) +
    ggplot2::scale_y_continuous(breaks = seq_len(nrow(rows)), labels = levels(rows$Level),
      limits = c(.5, nrow(rows) + .5), expand = ggplot2::expansion(),
      sec.axis = ggplot2::dup_axis(
      name = NULL, labels = .ratingForestLabels(rows))) +
    ggplot2::labs(x = .tr("Lenient  \u2190  Rater severity (logits)  \u2192  Strict"), y = NULL) +
    ggplot2::theme_bw() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(colour = "#172F40", size = 10),
                   axis.text.y.right = ggplot2::element_text(hjust = 0),
                   axis.ticks.y.right = ggplot2::element_blank(),
                   panel.grid.major.y = ggplot2::element_line(colour = "grey94"),
                   panel.grid.minor = ggplot2::element_blank())
}

.ratingForest <- function(fit, rater) {
  out <- .section(title = .tr("Rater severity (forest plot)"), position = 40)
  data <- fit$facets[fit$facets$Facet == rater, c("Level", "Estimate", "ModelSE", "ObsCount"), drop = FALSE]
  reason <- if (fit$connectivity$n_subsets > 1L)
    .tr("The rating design contains disconnected groups. A common severity plot is unavailable.")
  else if (nrow(data) < 2L)
    .tr("At least two rated rater levels are needed to compare severity.")
  else if (!any(is.finite(data$Estimate)))
    .tr("No finite rater severity estimates are available.")
  if (!is.null(reason)) {
    out[["status"]] <- .messageBox(text = reason)
    return(out)
  }

  data <- data[order(-data$Estimate, as.character(data$Level), na.last = TRUE), ]
  data$Level <- as.character(data$Level)
  anchors <- fit$encoding$anchor_application$individual
  fixed <- anchors$Level[anchors$Facet == rater]
  data$Fixed <- data$Level %in% fixed
  margin <- stats::qnorm(.975) * data$ModelSE
  margin[data$Fixed | !is.finite(margin) | margin <= 0] <- NA_real_
  data$Lower <- data$Estimate - margin
  data$Upper <- data$Estimate + margin
  limits <- range(c(0, data$Estimate, data$Lower, data$Upper), finite = TRUE)
  if (diff(limits) == 0) limits <- limits + c(-.5, .5)
  guide <- .trf("Points show severity, lines show individual 95%% Wald intervals and n counts ratings. The dashed line marks the scale origin. Use a contrast to compare raters.")
  if (length(fixed))
    guide <- paste(guide, .trf("Open diamonds mark raters fixed at a reference value. Their locations have no estimated interval: %s.",
      paste(fixed, collapse = ", ")))
  out[["guide"]] <- .messageBox(position = 1, text = guide)
  if (any(!is.finite(data$Estimate) | (!data$Fixed & !is.finite(margin))))
    out[["missing"]] <- .messageBox(position = 2, text = .tr("A label without a point has no finite estimate. A point without a line has no positive finite model SE."))

  pageSize <- 25L
  for (first in seq.int(1L, nrow(data), by = pageSize)) {
    last <- min(first + pageSize - 1L, nrow(data))
    rows <- data[first:last, , drop = FALSE]
    title <- if (nrow(data) > pageSize) .trf("Raters %1$d\u2013%2$d of %3$d", first, last, nrow(data))
             else .tr("Severity estimates")
    figure <- .figure(title = title, width = 680, height = max(200, 95 + 22 * nrow(rows)),
                             position = 3L + first)
    figure$plotObject <- .ratingForestPlot(rows, limits)
    out[[paste0("plot", first)]] <- figure
  }
  out
}

.ratingPerformanceCount <- function(counts, response) {
  missing <- is.na(counts)
  if (!any(missing)) return(counts)
  label <- if (length(response)) .tr("Unknown (missing essay or recording ID)") else
    .tr("Unknown (no essay or recording ID assigned)")
  if (all(missing)) return(rep(label, length(counts)))
  values <- as.list(counts)
  values[missing] <- label
  as.character(unlist(values))
}
