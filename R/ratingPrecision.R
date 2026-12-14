# Counts are actual exposures for one person. Fair(M) weights have a different meaning.
.ratingPrecisionPlan <- function(fit, text) {
  facets <- fit$encoding$base_facets
  if ("Count" %in% facets)
    stop(.tr("Rename the facet called Count before specifying rating counts."), call. = FALSE)
  plan <- .ratingWeightCells(text, weights = FALSE)
  if (anyDuplicated(names(plan)) || !setequal(names(plan), c(facets, "Count")))
    stop(.trf("Include exactly these columns in each plan: %s.", paste(c(facets, "Count"), collapse = ", ")), call. = FALSE)
  plan[] <- lapply(plan, trimws)
  count <- suppressWarnings(as.numeric(plan$Count))
  if (!nrow(plan) || any(!is.finite(count) | count <= 0 | count != trunc(count) | count > .Machine$integer.max))
    stop(.tr("Count must be a positive whole number for each combination."), call. = FALSE)
  plan$Count <- as.integer(count)
  for (key in facets) {
    unknown <- setdiff(plan[[key]], fit$encoding$facet_levels[[key]])
    if (length(unknown))
      stop(.trf("Use only calibrated levels of %1$s. Check %2$s.", key, paste(unknown, collapse = ", ")), call. = FALSE)
  }
  if (anyDuplicated(plan[facets]))
    stop(.tr("Combine repeated rows for the same facet levels in a single Count."), call. = FALSE)
  plan[c(facets, "Count")]
}

.ratingPrecisionData <- function(fit, options) {
  theta <- options$precisionTheta
  if (is.null(theta)) theta <- 0
  if (!is.numeric(theta) || length(theta) != 1L || !is.finite(theta) || abs(theta) > 10)
    stop(.tr("Enter a reference ability between -10 and 10 logits."), call. = FALSE)
  data <- fit$encoding$retained_data
  plans <- list(NULL)
  if (isTRUE(options$precisionCustom)) {
    parse <- function(text, name) {
      if (!length(text) || !nzchar(trimws(text)))
        stop(.trf("Paste the facet levels and Count for plan %s.", name), call. = FALSE)
      tryCatch(.ratingPrecisionPlan(fit, text), error = function(e)
        stop(.trf("Plan %1$s. %2$s", name, conditionMessage(e)), call. = FALSE))
    }
    plans <- list(parse(options$precisionPlanA, "A"))
    if (length(options$precisionPlanB) && nzchar(trimws(options$precisionPlanB)))
      plans[[2L]] <- parse(options$precisionPlanB, "B")
  }
  limits <- range(-4, 4, floor(theta - .5), ceiling(theta + .5))
  curves <- lapply(seq_along(plans), function(i) {
    plan <- plans[[i]]
    curve <- mfrmr::compute_information(fit, limits, 201L, rating_plan = plan)$test_information
    # Evaluate at the exact reference rather than rounding to a grid position.
    at <- mfrmr::compute_information(fit, c(theta, theta + 1), 2L, rating_plan = plan)$test_information[1L, ]
    curve <- rbind(curve[abs(curve$Theta - theta) > 1e-10, ], at)
    curve$reference <- curve$Theta == theta
    curve$plan <- LETTERS[i]
    curve$count <- if (is.null(plan)) nrow(unique(data[fit$encoding$base_facets])) else sum(plan$Count)
    curve[order(curve$Theta), ]
  })
  do.call(rbind, curves)
}

.ratingPrecisionPlot <- function(data, information) {
  key <- if (information) "Information" else "SE"
  label <- if (information) .tr("Test information") else .tr("Conditional SE (logits)")
  data$value <- data[[key]]
  data$value[!is.finite(data$value)] <- NA_real_
  at <- data[data$reference, ]
  patterns <- c("solid", "dashed")[seq_len(nrow(at))]
  ggplot2::ggplot(data, ggplot2::aes(x = .data$Theta, y = .data$value, colour = .data$plan)) +
    ggplot2::geom_vline(xintercept = at$Theta[1L], colour = "grey45", linetype = "dotted") +
    ggplot2::geom_line(ggplot2::aes(linetype = .data$plan), linewidth = .9, na.rm = TRUE) +
    ggplot2::geom_point(data = at, size = 3, na.rm = TRUE) +
    ggplot2::scale_colour_viridis_d(begin = .1, end = .64) +
    ggplot2::scale_linetype_manual(values = patterns, guide = "none") +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(linetype = patterns))) +
    ggplot2::scale_y_continuous(limits = c(0, NA)) +
    ggplot2::labs(x = .tr("Ability (logits)"), y = label,
      colour = .tr("Plan")) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank(),
                   legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 16)))
}

.ratingPrecision <- function(fit, options) {
  out <- .section(title = .tr("Measurement precision by ability"), position = 12)
  data <- if (!fit$readiness$ready) paste(.ratingStatus(fit$readiness$reason_codes), collapse = "; ") else
    tryCatch(.ratingPrecisionData(fit, options), error = function(e) conditionMessage(e))
  if (is.character(data)) {
    out[["reason"]] <- .messageBox(text = data, position = 1)
    return(out)
  }
  at <- data[data$reference, ]
  tab <- .ratingScaleTable(.tr("Precision at the reference ability"), at,
    c(plan = .tr("Plan"), count = .tr("Ratings per person"), Theta = .tr("Ability (logits)"),
      SE = .tr("Conditional SE (logits)"), Information = .tr("Test information")), 1)
  if (!isTRUE(options$precisionCustom))
    tab$addFootnote(.tr("Plan A counts each distinct observed combination of facet levels once for one person."))
  tab$addFootnote(.tr("Smaller conditional SE means greater precision. Calculations assume fixed calibration and conditionally independent ratings. The dotted line marks the reference ability."))
  out[["reference"]] <- tab
  info <- identical(options$precisionMetric, "information")
  figure <- .figure(title = if (info) .tr("Test information") else .tr("Conditional SE (logits)"),
    width = 610, height = 380, position = 2)
  figure$plotObject <- .ratingPrecisionPlot(data, info)
  out[["curve"]] <- figure
  out
}
