.ratingBiasContrasts <- function(pairs, raters) {
  title <- if (raters) .tr("Extra severity by criterion (rater A minus B)") else
    .tr("Extra severity by rater (criterion A minus B)")
  if (!NROW(pairs))
    return(.ratingScaleTable(title, data.frame(reason = .tr("No two usable combinations share the selected target.")),
      c(reason = .tr("Unavailable")), 26))
  columns <- if (raters)
    c(TargetLevel = .tr("Criterion"), Context1 = .tr("Rater A"), Context2 = .tr("Rater B"))
  else
    c(TargetLevel = .tr("Rater"), Context1 = .tr("Criterion A"), Context2 = .tr("Criterion B"))
  columns <- c(columns, Contrast = .tr("A minus B (logits)"), ContrastSE = .tr("Conditional SE"),
    t = .tr("t"), df = .tr("df"), pValue = .tr("Unadjusted p"), pAdj = .trf("Holm p (%d tests)", pairs$NTested[1L]))
  withheld <- !is.finite(pairs$pValue)
  if (any(withheld)) {
    pairs$note <- ""
    pairs$note[withheld] <- .tr("Contrast test unavailable")
    pairs$note[withheld & (!is.finite(pairs$df) | pairs$df <= 0)] <- .tr("Insufficient degrees of freedom")
    pairs$note[!is.finite(pairs$Contrast)] <- .tr("Local estimate unavailable")
    columns <- c(columns, note = .tr("Comparison note"))
  }
  table <- .ratingScaleTable(title, pairs, columns, 26)
  table$addFootnote(if (raters)
    .tr("A positive difference means rater A shows more extra severity than rater B on this criterion, after accounting for each rater's overall severity.")
    else .tr("A positive difference means this rater shows more extra severity on criterion A than on criterion B, after accounting for each criterion's difficulty."))
  table$addFootnote(.trf("FACETS Table 14 uses the unadjusted p. The RajuSA-Welch test holds the calibration fixed. Holm adjustment covers %d tested contrasts in this direction, separately from the cell tests.", pairs$NTested[1L]))
  table
}

.ratingBiasRatings <- function(fit, cells, options, wide, rater, criterion, sourceRows, response, labels) {
  title <- .tr("Ratings for the selected combination")
  unavailable <- function(reason) .ratingScaleTable(title, data.frame(reason = reason),
    c(reason = .tr("Unavailable")), 27)
  a <- options$biasRaterLevel
  b <- options$biasCriterionLevel
  if (!length(a) || !nzchar(a) || !length(b) || !nzchar(b))
    return(unavailable(.tr("Select a rater and a criterion to list the original ratings.")))
  cell <- cells[cells$LevelA == a & cells$LevelB == b, , drop = FALSE]
  if (!nrow(cell)) return(unavailable(.tr("No usable ratings for this combination.")))

  enc <- fit$encoding
  d <- enc$retained_data
  # JML persons without a finite measure do not contribute to local estimates.
  idx <- which(d[[rater]] == a & d[[criterion]] == b & is.finite(fit$person$Estimate[enc$person0 + 1L]))
  expected <- stats::predict(fit, type = "response")[idx]
  observed <- d[[enc$score_col]][idx]
  # Never present a different set of observations as the basis of Table 13.
  if (length(idx) != cell$ObsCount || sum(observed) != cell$ObsScore ||
      !isTRUE(all.equal(sum(expected), cell$ExpScore, tolerance = 1e-7)))
    return(unavailable(.tr("The input rows could not be matched to the local estimate.")))
  ids <- unique(c(enc$person_col, response, enc$base_facets))
  data <- d[idx, ids, drop = FALSE]
  names(data) <- paste0("field", seq_along(ids))
  columns <- stats::setNames(.ratingLabels(ids, labels), names(data))
  data$source <- sourceRows[idx]
  data$observed <- observed
  data$expected <- expected
  data$difference <- observed - expected
  table <- .ratingScaleTable(title, data, c(source = .tr("Input row"), columns,
    observed = .tr("Observed rating"), expected = .tr("Expected rating"),
    difference = .tr("Rating minus expected (points)")), 27)
  table$addFootnote(.tr("Expected ratings use the fitted model before the local adjustment. A negative difference means the rating was lower than expected."))
  table
}

.ratingBiasMapPlot <- function(cells, raters, criteria, limit) {
  grid <- expand.grid(LevelA = raters, LevelB = criteria, stringsAsFactors = FALSE)
  data <- merge(grid, cells[c("LevelA", "LevelB", "BiasSize", "pAdj")], by = c("LevelA", "LevelB"), all.x = TRUE)
  data$LevelA <- factor(data$LevelA, levels = rev(raters))
  data$LevelB <- factor(data$LevelB, levels = criteria)
  ok <- is.finite(data$BiasSize)
  data$BiasSize[!ok] <- NA_real_
  data$label <- "\u2014"
  data$label[ok] <- sprintf("%+.2f", data$BiasSize[ok])
  data$label[ok & abs(data$BiasSize) < .005] <- "0.00"
  mark <- ifelse(!is.finite(data$pAdj), "\u2020", ifelse(data$pAdj < .05, "*", ""))
  data$label[ok] <- paste0(data$label[ok], mark[ok])
  data$ink <- ifelse(ok & abs(data$BiasSize) > .64 * limit, "white", "#172F40")
  angle <- if (max(nchar(criteria, type = "width")) > 13L || length(criteria) > 5L) 40 else 0
  ggplot2::ggplot(data, ggplot2::aes(x = .data$LevelB, y = .data$LevelA)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$BiasSize), colour = "white", linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(label = .data$label, colour = .data$ink), size = 3.8) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient2(name = .tr("Extra severity (logits)"), midpoint = 0,
      low = "#440154", mid = "#F8F9F5", high = "#006961", limits = c(-limit, limit), na.value = "#DBE0E4") +
    ggplot2::scale_x_discrete(position = "top", expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = NULL,
      caption = .tr("* Holm-adjusted p < .05     \u2020 Test unavailable     \u2014 No estimate")) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text = ggplot2::element_text(colour = "#172F40"),
      axis.text.x = ggplot2::element_text(angle = angle, hjust = if (angle) 0 else .5),
      legend.position = "bottom", legend.title = ggplot2::element_text(size = 10, margin = ggplot2::margin(r = 38)),
      plot.margin = ggplot2::margin(12, 14, 6, 10))
}

.ratingBiasHeatmap <- function(cells) {
  out <- .section(title = .tr("Heatmap of extra severity"), position = 25)
  out[["guide"]] <- .messageBox(position = 1, text = .tr("Teal (+) means stricter than expected. Purple (-) means more lenient. Colour shows the size of the effect. The asterisk refers to the cell test, not a difference between raters."))
  # Keep one zero-centred colour scale across all pages, including sparse designs.
  limit <- max(c(.01, abs(cells$BiasSize[is.finite(cells$BiasSize)])))
  raters <- unique(cells$LevelA)
  criteria <- unique(cells$LevelB)
  page <- 0L
  for (i in seq.int(1L, length(raters), 20L)) {
    a <- raters[i:min(i + 19L, length(raters))]
    for (j in seq.int(1L, length(criteria), 8L)) {
      b <- criteria[j:min(j + 7L, length(criteria))]
      page <- page + 1L
      title <- if (length(raters) > 20L || length(criteria) > 8L)
        .trf("Raters %1$d\u2013%2$d, criteria %3$d\u2013%4$d", i, i + length(a) - 1L, j, j + length(b) - 1L)
        else .tr("Raters by criterion")
      figure <- .figure(title = title, width = max(500, 110 + 84 * length(b)),
        height = max(260, 120 + 33 * length(a)) + if (max(nchar(b, type = "width")) > 13L || length(b) > 5L) 70 else 0,
        position = page + 1L)
      figure$plotObject <- .ratingBiasMapPlot(cells, a, b, limit)
      out[[paste0("plot", page)]] <- figure
    }
  }
  out
}
