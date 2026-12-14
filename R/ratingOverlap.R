# Use the audit's counts before formatting unknown counts as text for display.
.ratingOverlapData <- function(pairs, persons = FALSE) {
  raters <- unique(c(pairs$first, pairs$second))
  grid <- expand.grid(row = raters, col = raters, stringsAsFactors = FALSE)
  m <- matrix(NA_integer_, length(raters), length(raters), dimnames = list(raters, raters))
  index <- cbind(as.character(pairs$first), as.character(pairs$second))
  m[index] <- m[index[, 2:1, drop = FALSE]] <- if (persons) pairs$persons else pairs$performances
  grid$count <- as.vector(m)
  grid$label <- ifelse(grid$row == grid$col, "\u2014", ifelse(is.na(grid$count), "?", as.character(grid$count)))
  grid$row <- factor(grid$row, levels = rev(raters))
  grid$col <- factor(grid$col, levels = raters)
  grid
}

.ratingOverlapPlot <- function(grid) {
  limit <- max(1, grid$count, na.rm = TRUE)
  grid$ink <- ifelse(!is.na(grid$count) & grid$count < .48 * limit, "white", "#172331")
  n <- nlevels(grid$row)
  p <- ggplot2::ggplot(grid, ggplot2::aes(x = .data$col, y = .data$row)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$count), colour = "white", linewidth = .4) +
    ggplot2::scale_fill_viridis_c(begin = .06, end = .90, limits = c(0, limit), na.value = "#E4E8EC",
      breaks = unique(round(seq(0, limit, length.out = 5))), name = NULL) +
    ggplot2::scale_x_discrete(position = "top", expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "bottom",
      axis.text.x = ggplot2::element_text(angle = if (n > 8 || max(nchar(levels(grid$row))) > 8L) 90 else 0),
      axis.text = ggplot2::element_text(colour = "#172331"))
  if (n <= 20L) {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = .data$label, colour = .data$ink),
      size = if (n > 12L) 3 else 4) + ggplot2::scale_colour_identity()
  } else {
    # Avoid overlapping text in large panels. Keep missing pairs distinct from the diagonal.
    p <- p + ggplot2::geom_point(data = grid[grid$label == "?", , drop = FALSE],
      shape = 4, colour = "#172331", size = 1.4)
  }
  p
}

.ratingOverlapMap <- function(pairs, options) {
  persons <- identical(options$overlapUnit, "persons")
  title <- if (persons) .tr("Shared persons by rater pair") else .tr("Shared essays or recordings by rater pair")
  out <- .section(title = title, position = 10)
  if (is.null(pairs) || !nrow(pairs)) {
    out[["guide"]] <- .messageBox(text = .tr("Assign at least two raters with usable ratings to display the overlap map."))
    return(out)
  }
  grid <- .ratingOverlapData(pairs, persons)
  n <- nlevels(grid$row)
  guide <- if (persons) .tr("A person counts once, even if the two raters scored different work.") else
    .tr("Each shared essay or recording counts once per person, across all criteria. A missing ID makes the count unknown.")
  key <- if (n <= 20L) .tr("A dash marks the same rater. Zero means no direct overlap. A question mark means unknown.") else
    .tr("The grey diagonal marks the same rater. A cross marks an unknown count. See the overlap table for exact counts.")
  out[["guide"]] <- .messageBox(text = paste(guide, key), position = 1)
  size <- max(390, min(1250, 115 + 34 * n))
  fig <- .figure(title = .tr("Rater overlap"), width = size, height = size, position = 2)
  fig$plotObject <- .ratingOverlapPlot(grid)
  out[["matrix"]] <- fig
  out
}
