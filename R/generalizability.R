.gStudyScores <- function(input, wide) {
  data <- .ratingAuditData(input)
  ids <- data.frame(Person = data[[input$person]], Rater = data[[input$rater]], Task = data[[input$facets[2L]]])
  criterionColumn <- input$facets[3L]
  criterion <- if (wide) input$data[[criterionColumn]] else data[[criterionColumn]]
  # Without the three model IDs a long row cannot be assigned to a scoring occasion.
  # Keep its known criterion in the definition of the composite.
  labels <- if (wide) unique(criterion) else sort(unique(criterion), method = "radix")
  unassigned <- 0L
  if (!wide) {
    identified <- stats::complete.cases(ids)
    unassigned <- sum(!identified)
    ids <- ids[identified, , drop = FALSE]
    criterion <- criterion[identified]
    data <- data[identified, , drop = FALSE]
  }
  if (anyNA(criterion))
    .quitAnalysis(.tr("Each score row needs a criterion ID to construct the fixed composite."))
  if (!length(labels)) .quitAnalysis(.tr("The scoring sheet contains no criterion scores."))
  if (wide) {
    group <- input$source
  } else {
    keys <- ids
    if (length(input$response)) {
      keys$Performance <- data[[input$response]]
      if (anyNA(keys$Performance))
        .quitAnalysis(.tr("Fill in the essay or recording ID on every long-format row. You can leave the ID unassigned if person, rater and task identify each scoring occasion."))
    }
    # Integer codes preserve arbitrary ID strings, including embedded separators.
    keys <- lapply(keys, function(x) match(x, unique(x)))
    group <- do.call(paste, c(keys, sep = ":"))
    if (anyDuplicated(data.frame(group = group, criterion = criterion)))
      .quitAnalysis(.tr("A scoring occasion contains repeated rows for a criterion. Assign a distinct essay or recording ID to each response, or provide separate wide-format rows."))
  }
  first <- !duplicated(group)
  keys <- paste0("score", seq_along(labels))
  scores <- matrix(NA_real_, sum(first), length(labels), dimnames = list(NULL, keys))
  scores[cbind(match(group, group[first]), match(criterion, labels))] <- data[[input$score]]
  rows <- cbind(ids[first, , drop = FALSE], as.data.frame(scores))
  list(data = rows, keys = keys, labels = labels, unassigned = unassigned)
}

.gStudyFit <- function(scores, options) {
  labels <- scores$labels
  w <- rep(1 / length(labels), length(labels))
  if (isTRUE(options$customWeights)) {
    cells <- options$weightCells
    if (!length(cells) || !nzchar(trimws(cells)))
      stop(.tr("Enter Criterion,Weight and each criterion with its weight. Separate rows with semicolons."), call. = FALSE)
    weights <- .ratingWeightCells(cells)
    if (length(names(weights)) != 2L || !setequal(names(weights), c("Criterion", "Weight")) ||
        anyDuplicated(weights$Criterion) || !setequal(weights$Criterion, labels))
      stop(.tr("Supply each fixed criterion once under the Criterion and Weight headers."), call. = FALSE)
    w <- weights$Weight[match(labels, weights$Criterion)]
    if (any(!is.finite(w)) || any(w <= 0))
      stop(.tr("Weights for the selected fixed criteria must be finite and positive."), call. = FALSE)
  }
  complete <- stats::complete.cases(scores$data)
  if (any(complete)) {
    fit <- tryCatch(mfrmr::mfrm_g_study(scores$data[complete, , drop = FALSE],
      person = "Person", facets = c("Rater", "Task"), scores = scores$keys,
      weights = stats::setNames(w, scores$keys), method = "urgenova",
      nesting = if (identical(options$design, "nested")) c(Rater = "Task"),
      d_study_grid = data.frame(Rater = 1L, Task = 1L)), error = conditionMessage)
  } else {
    fit <- "No scoring occasion has all model IDs and fixed criterion scores."
  }
  noSharedTasks <- FALSE
  if (is.character(fit) && !identical(options$design, "nested")) {
    cells <- unique(scores$data[complete, c("Person", "Rater", "Task"), drop = FALSE])
    noSharedTasks <- length(unique(cells$Task)) > 1L && !anyDuplicated(cells[c("Person", "Rater")])
  }
  list(fit = fit, noSharedTasks = noSharedTasks, weights = data.frame(criterion = labels, weight = w),
       used = sum(complete), omitted = sum(!complete), unassigned = scores$unassigned)
}

.gStudyProjections <- function(g, plans, options) {
  if (isTRUE(options$customProjection)) {
    counts <- unlist(options[c("taskFrom", "taskTo", "taskBy", "raterFrom", "raterTo", "raterBy")],
                     use.names = FALSE)
    if (length(counts) != 6L || !is.numeric(counts) || any(!is.finite(counts)) ||
        any(counts < 1 | counts != floor(counts) | counts > .Machine$integer.max))
      stop(.tr("Enter positive whole numbers for the ranges and increments."), call. = FALSE)
    if (options$taskFrom > options$taskTo || options$raterFrom > options$raterTo)
      stop(.tr("The start of each range must be at or below its end."), call. = FALSE)
    nTasks <- 1 + floor((options$taskTo - options$taskFrom) / options$taskBy)
    nRaters <- 1 + floor((options$raterTo - options$raterFrom) / options$raterBy)
    if (nTasks * nRaters > 10000)
      stop(.tr("More than 10,000 plans were requested. Narrow a range or increase its increment."), call. = FALSE)
    tasks <- seq(options$taskFrom, options$taskTo, by = options$taskBy)
    raters <- seq(options$raterFrom, options$raterTo, by = options$raterBy)
  } else {
    maxTasks <- max(2L, g$facet_levels[["Task"]], plans$Task)
    tasks <- sort(unique(c(round(seq(1, maxTasks, length.out = min(100, maxTasks))), plans$Task)))
    raters <- sort(unique(plans$Rater))
  }
  mfrmr::mfrm_d_study(g, design_grid = expand.grid(Rater = raters, Task = tasks))
}

# The engine builds these component labels from the three fixed role names in .gStudyFit.
.gStudyComponentLabels <- function(x) {
  x <- gsub("Person", .tr("Person"), as.character(x), fixed = TRUE)
  x <- gsub("Rater", .tr("Rater"), x, fixed = TRUE)
  x[x == "Residual"] <- .tr("Residual")
  gsub("Task", .tr("Task"), x, fixed = TRUE)
}

.gStudyVariancePlot <- function(g) {
  p <- .ratingViridisLines(plot(g, type = "variance", palette = "viridis"))
  roles <- c("Universe / Relative" = .tr("Universe score or relative error"),
             "Facet Main / Absolute" = .tr("Additional error for absolute decisions"))
  for (key in c("colour", "shape", "linetype")) {
    scale <- p$scales$get_scales(key)
    scale$name <- .tr("Variance Role")
    scale$labels <- roles
  }
  # Keep one key per role even when Desktop formats the three guides separately.
  n <- nlevels(droplevels(p$data$Role))
  key <- list(shape = p$scales$get_scales("shape")$palette(n),
              linetype = p$scales$get_scales("linetype")$palette(n))
  labels <- unique(as.character(p$data$Component))
  p + ggplot2::scale_y_discrete(labels = stats::setNames(.gStudyComponentLabels(labels), labels)) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2, override.aes = key),
                    shape = "none", linetype = "none") +
    ggplot2::theme(legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 24))) +
    ggplot2::labs(x = .trf("Percentage of Total Variance (%%)"))
}

.gStudyPlanPlot <- function(projection, plans, nested, target = NULL) {
  tasks <- sort(unique(projection$Task))
  raters <- sort(unique(projection$Rater))
  varyRaters <- length(tasks) == 1L && length(raters) > 1L
  horizontal <- if (varyRaters) "Rater" else "Task"
  plans <- plans[plans$Task %in% tasks & plans$Rater %in% raters, , drop = FALSE]
  metrics <- c(.tr("G (relative)"), .tr("Phi (absolute)"))
  curves <- data.frame(Task = projection$Task, Rater = projection$Rater,
                       Metric = rep(metrics, each = nrow(projection)),
                       Coefficient = c(projection$G, projection$Phi))
  selected <- data.frame(Task = plans$Task, Rater = plans$Rater, Plan = plans$Plan,
                         Metric = rep(metrics, each = nrow(plans)),
                         Coefficient = c(plans$G, plans$Phi))
  # Coincident plans share a marker, including when only one metric coincides.
  selected <- selected[is.finite(selected$Coefficient), , drop = FALSE]
  if (nrow(selected))
    selected <- stats::aggregate(selected["Plan"], selected[c(horizontal, "Metric", "Coefficient")], paste, collapse = "/")
  selected$labelVjust <- ifelse(selected$Plan == "B", 1.65, -0.7)
  legend <- if (nested) .tr("Raters per task") else .tr("Total raters")
  counts <- if (varyRaters) raters else tasks
  ticks <- if (length(counts) <= 10L) counts else counts[round(seq(1, length(counts), length.out = 6))]
  trace <- if (length(tasks) == 1L) ggplot2::geom_point else ggplot2::geom_line
  plot <- ggplot2::ggplot(curves, ggplot2::aes(x = .data[[horizontal]], y = .data$Coefficient))
  if (length(target))
    plot <- plot + ggplot2::geom_hline(yintercept = target, linetype = "dashed", colour = "grey40")
  if (varyRaters) {
    plot <- plot + ggplot2::geom_point(colour = "#21918C", na.rm = TRUE)
  } else if (length(raters) <= 6L) {
    mapping <- if (length(tasks) == 1L) ggplot2::aes(colour = factor(.data$Rater)) else
      ggplot2::aes(colour = factor(.data$Rater), linetype = factor(.data$Rater), group = .data$Rater)
    patterns <- c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")[seq_along(raters)]
    plot <- plot + trace(mapping, na.rm = TRUE) +
      ggplot2::scale_colour_viridis_d(name = legend, begin = .08, end = .72)
    if (length(tasks) > 1L)
      plot <- plot + ggplot2::scale_linetype_manual(values = patterns, guide = "none") +
        ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(linetype = patterns)))
  } else {
    plot <- plot + trace(ggplot2::aes(colour = .data$Rater, group = .data$Rater), na.rm = TRUE) +
      ggplot2::scale_colour_viridis_c(name = legend, end = 0.85)
  }
  unavailable <- c(if (!any(is.finite(projection$G))) paste(metrics[1], paste(.tr(unique(projection$GStatus)), collapse = ", ")),
                   if (!any(is.finite(projection$Phi))) paste(metrics[2], paste(.tr(unique(projection$PhiStatus)), collapse = ", ")))
  readings <- plans$Task * plans$Rater
  subtitle <- if (varyRaters) .trf("Tasks per person: %d", tasks)
  if (nrow(plans) == 2L && readings[1] == readings[2] && plans$Task[1] != plans$Task[2])
    subtitle <- .trf("Readings per person: %1$d     Tasks x raters per task    A: %2$d x %3$d    B: %4$d x %5$d",
      readings[1], plans$Task[1], plans$Rater[1], plans$Task[2], plans$Rater[2])
  plot +
    ggplot2::geom_point(data = selected, shape = 21, fill = "white", size = 2.6) +
    ggplot2::geom_text(data = selected, ggplot2::aes(label = .data$Plan, vjust = .data$labelVjust), size = 3.6) +
    ggplot2::facet_wrap(~ Metric) +
    ggplot2::scale_x_continuous(breaks = ticks) +
    ggplot2::scale_y_continuous(limits = c(0, 1), expand = ggplot2::expansion(mult = 0.08)) +
    ggplot2::labs(x = if (varyRaters) legend else .tr("Tasks per person"), y = .tr("Projected coefficient"),
                  subtitle = subtitle,
                  caption = if (length(unavailable)) paste(unavailable, collapse = "\n")) +
    ggplot2::theme_bw() + ggplot2::theme(legend.position = "bottom",
      legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 30)))
}

generalizabilityInternal <- function(report, dataset, options) {
  wide <- identical(options$layout, "wide")
  nested <- identical(options$design, "nested")
  required <- if (wide) unlist(options$criteria) else c(options$criterion, options$score)
  if ((!wide && length(required) != 2L) || length(c(options$person, options$rater, options$task)) != 3L ||
      !all(nzchar(c(options$person, options$rater, options$task))) || !length(required) || !all(nzchar(required))) {
    report[["instructions"]] <- .messageBox(text = .tr("Assign person, rater, task and fixed criterion scores."))
    return()
  }
  audit <- (isTRUE(options$showAssignment) || isTRUE(options$overlapMap))
  io <- options
  io$facets <- c(options$task, if (!wide) options$criterion)
  input <- .ratingScaleInput(dataset, io, integerScores = FALSE)
  if (audit) .ratingScaleShowAudit(report, input, io,
                                 raterParent = if (nested) input$facets[2L])
  b <- tryCatch(.gStudyFit(.gStudyScores(input, wide), options), error = function(e) .quitAnalysis(conditionMessage(e)))
  g <- b$fit
  table <- .ratingScaleTable(.tr("Fixed criterion composite"), b$weights,
    c(criterion = .tr("Criterion"), weight = .tr("Score weight")), 3)
  total <- sum(b$weights$weight)
  table$addFootnote(.trf("Sum of criterion weights: %s. Weights are applied as entered. SEM uses the same units as the composite score.", format(total, digits = 12, trim = TRUE)))
  if (!isTRUE(all.equal(total, 1, tolerance = 1e-12)))
    table$addFootnote(.tr("For a weighted average, divide each weight by the sum before entering it. For example, use 0.50, 0.30 and 0.20 for 50, 30 and 20 percent."))
  table$addFootnote(.trf("Complete scoring occasions: %1$d. Omitted occasions with a missing score or model ID: %2$d. All fixed criteria are required.", b$used, b$omitted))
  if (isTRUE(b$unassigned > 0L))
    table$addFootnote(.trf("Additionally excluded %d input rows with a missing person, rater or task ID. Their number of scoring occasions is unknown.", b$unassigned))
  table$addFootnote(.trf("mfrmr %s. Fixed criterion composite, Henderson Method 1.", as.character(utils::packageVersion("mfrmr"))))
  report[["weights"]] <- table
  if (is.character(g)) {
    details <- .tr(g)
    if (isTRUE(b$noSharedTasks))
      details <- c(details, .tr("No rater scored the same person on more than one task among the complete scoring occasions."))
    details <- c(details, .tr("Select 'Show scoring sheet and rater overlap' to inspect the assignments."))
    report[["gStudyWarning"]] <- .messageBox(
      title = .tr("Warning: G-study estimates and D-study projections are unavailable"),
      text = paste(details, collapse = " "), position = 0)
    return()
  }
  if (isTRUE(options$showRScript))
    .showModelScript(report, .gStudyScript(b$weights, options))
  details <- .section(title = .tr("G-study: observed assignment and variance components"), position = 12)
  components <- g$variance_components
  components$Component <- .gStudyComponentLabels(components$Component)
  table <- .ratingScaleTable(.tr("G-study variance components"), components,
    c(Component = .tr("Component"), RawEstimate = .tr("Raw variance"), Estimate = .tr("Variance used"),
      PercentVariance = .trf("Variance (%%)")), 2)
  table$addFootnote(.tr("Henderson Method 1. Composite components include cross-criterion covariance; negative variance estimates are set to zero for projection."))
  details[["components"]] <- table
  details[["observed"]] <- .ratingScaleTable(.tr("Observed assignment"), g$g_study_summary,
    c(G = .tr("G (relative)"), Phi = .tr("Phi (absolute)"), RelSEM = .tr("Relative SEM"),
      AbsSEM = .tr("Absolute SEM"), GStatus = .tr("G status"), PhiStatus = .tr("Phi status")), 1)
  if (isTRUE(options$variancePlot)) {
    if (!any(is.finite(components$PercentVariance))) {
      details[["varianceFigure"]] <- .messageBox(title = .tr("Composite variance components"),
        text = .tr("Variance percentages are unavailable because the total variance is zero or nonfinite."),
        position = 3)
    } else {
      fig <- .figure(title = .tr("Composite variance components"), width = 610, height = 420, position = 3)
      details[["varianceFigure"]] <- fig
      fig$plotObject <- .gStudyVariancePlot(g)
    }
  }
  report[["gDetails"]] <- details
  needPlot <- isTRUE(options$planPlot)
  needTable <- isTRUE(options$customProjection)
  grid <- data.frame(Rater = c(options$ratersA, options$ratersB), Task = c(options$tasksA, options$tasksB))
  d <- mfrmr::mfrm_d_study(g, design_grid = grid)
  d$Plan <- c("A", "B")
  d$Ratings <- d$TotalRatingsPerPerson * nrow(b$weights)
  table <- .ratingScaleTable(.tr("D-study scoring plans"), d, c(Plan = .tr("Plan"),
    Rater = if (nested) .tr("Raters per task") else .tr("Total raters"), Task = .tr("Tasks"),
    G = .tr("G (relative)"), Phi = .tr("Phi (absolute)"),
    TotalRatingsPerPerson = .tr("Readings/person"), Ratings = .tr("Criterion ratings/person"),
    RelSEM = .tr("Relative SEM"), AbsSEM = .tr("Absolute SEM"),
    GStatus = .tr("G status"), PhiStatus = .tr("Phi status")), 2)
  people <- if (nested) d$Rater * d$Task else d$Rater
  table$addFootnote(.trf("Distinct raters per person in plan A: %1$d. In plan B: %2$d. Phi is not a probability of passing.", people[1L], people[2L]))
  table$addFootnote(if (nested) .tr("Each task has its own rater pool. Rater counts are per task.")
                    else .tr("The same rater pool is crossed with tasks."))
  table$addFootnote(.tr("One reading rates all fixed criteria. G concerns relative standing and Phi concerns absolute scores. Changing the number of tasks changes the amount of task sampling."))
  if (any(g$variance_components$RawEstimate < 0, na.rm = TRUE))
    table$addFootnote(.tr("Negative variance estimates were set to zero for projection. The G-study section lists the original estimates."))
  report[["plans"]] <- table
  if (needTable || needPlot) {
    projection <- tryCatch(.gStudyProjections(g, d, options), error = conditionMessage)
    if (is.character(projection)) {
      report[["projectionWarning"]] <- .messageBox(
        title = .tr("Check the D-study projections"), text = projection, position = 6)
    } else {
      if (needTable) {
        report[["projectionTable"]] <- .ratingScaleTable(.tr("D-study projections"),
          projection, c(Task = .tr("Tasks"), Rater = if (nested) .tr("Raters per task") else .tr("Total raters"),
                        TotalRatingsPerPerson = .tr("Readings/person"),
                        G = .tr("G (relative)"), Phi = .tr("Phi (absolute)"),
                        RelSEM = .tr("Relative SEM"), AbsSEM = .tr("Absolute SEM"),
                        GStatus = .tr("G status"), PhiStatus = .tr("Phi status")), 7)
      }
      if (needPlot && !any(is.finite(c(projection$G, projection$Phi)))) {
        reasons <- .tr(unique(c(projection$GStatus, projection$PhiStatus)))
        report[["planFigure"]] <- .messageBox(title = .tr("Projected coefficients by scoring plan"),
          text = .trf("No projected coefficient is available for this range. %s", paste(reasons, collapse = ", ")), position = 6)
      } else if (needPlot) {
        fig <- .figure(title = .tr("Projected coefficients by scoring plan"), width = 610, height = 420, position = 6)
        report[["planFigure"]] <- fig
        fig$plotObject <- .gStudyPlanPlot(projection, d, nested, if (isTRUE(options$planGuide)) options$planTarget)
      }
    }
  }
}
