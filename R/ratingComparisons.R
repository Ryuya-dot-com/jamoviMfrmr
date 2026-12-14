.ratingReferencePlan <- function(fit, options) {
  facets <- fit$encoding$base_facets
  if (identical(options$planMode, "custom")) {
    cells <- options$planCells
    if (!length(cells) || !nzchar(trimws(cells)))
      stop(.trf("Enter the plan with these headers (%s). Use commas between columns and semicolons between rows. Weight is optional.",
                    paste(facets, collapse = ", ")), call. = FALSE)
    plan <- .ratingWeightCells(cells)
  } else {
    plan <- unique(fit$encoding$retained_data[facets])
  }
  # An explicit weight prevents the engine from partially matching a facet such as WeightGroup.
  if (!"Weight" %in% names(plan)) plan[["Weight"]] <- rep(1, nrow(plan))
  plan
}

.ratingWeightCells <- function(cells, weights = TRUE) {
  # jamovi text fields are single-line. Also accept tabular input from R.
  if (!grepl("\t", cells, fixed = TRUE)) {
    cells <- gsub(";", "\n", cells, fixed = TRUE)
    cells <- gsub(",", "\t", cells, fixed = TRUE)
  }
  con <- textConnection(cells)
  on.exit(close(con))
  widths <- utils::count.fields(con, sep = "\t", quote = "\"", comment.char = "")
  if (length(widths) < 2L || any(widths != widths[1L], na.rm = TRUE))
    stop(.tr("Use a header and one row per combination. Keep the same number of columns in every row."), call. = FALSE)
  plan <- utils::read.delim(text = cells, colClasses = "character", check.names = FALSE,
                            na.strings = character(), fill = FALSE)
  if (weights && "Weight" %in% names(plan))
    plan[["Weight"]] <- suppressWarnings(as.numeric(plan[["Weight"]]))
  plan
}

.ratingFairTable <- function(report, fit, persons, options, displayLabels = NULL) {
  data <- persons[c("Person", "ObsCount", "ObsAvg", "FairM")]
  cols <- c(Person = .tr("Person"), ObsCount = .tr("Ratings"),
            ObsAvg = .tr("Observed mean"), FairM = .tr("Fair(M)"))
  note <- NULL
  if (isTRUE(options$commonPlan)) {
    fair <- tryCatch(mfrmr::fair_average_table(fit, facets = "Person", fair_se = TRUE,
      reference_plan = .ratingReferencePlan(fit, options)), error = identity)
    if (inherits(fair, "error")) {
      note <- .trf("Common-plan scores unavailable: %s", conditionMessage(fair))
    } else {
      ref <- fair$reference_scores
      data <- cbind(data, ref[match(data$Person, ref$Person), c("Estimate", "Lower", "Upper", "Uncertainty")])
      fixed <- persons$ScoreMethod == "fixed_anchor"
      data$Uncertainty[fixed] <- "fixed_by_design"
      cols <- c(cols, Estimate = .tr("Common-plan mean"), Lower = .tr("Lower bound"),
                Upper = .tr("Upper bound"), Uncertainty = .tr("Interval status"))
      note <- if (identical(fit$method, "JML")) .trf("The common-plan mean uses each person's JML measure. The 95%% bounds transform a normal interval based on the person's model SE, holding calibration and plan weights fixed.") else
        .trf("The common-plan mean uses each person's EAP. The 95%% bounds transform a conditional normal posterior interval, holding calibration and plan weights fixed. They describe the expected rating on the original scale.")
      plan <- fair$reference_plan
      # Column keys must stay distinct from arbitrary facet names.
      labels <- c(.ratingLabels(fit$encoding$base_facets, displayLabels), .tr("Normalized weight"))
      plan <- plan[c(fit$encoding$base_facets, "NormalizedWeight")]
      names(plan) <- paste0("plan", seq_along(plan))
      report[["referencePlan"]] <- .ratingScaleTable(.tr("Common rating plan"), plan,
        stats::setNames(labels, names(plan)), 13)
    }
  }
  table <- .ratingScaleTable(.tr("Person fair averages"), data, cols, 12,
                             intervalTitle = .trf("Conditional 95%% interval for the common-plan mean"))
  table$addFootnote(.tr("Fair(M) is the model-expected rating at the mean facet locations on the original rating scale."))
  if (!is.null(note)) {
    table$addFootnote(note)
    if ("Estimate" %in% names(data))
      table$addFootnote(.tr("The interval applies only to the common-plan mean. Compare it with the observed mean before considering a review of the original ratings."))
  }
  report[["fairScores"]] <- table
  data
}

.ratingPanelMembers <- function(panelA, panelB) {
  a <- trimws(as.character(unlist(panelA, use.names = FALSE)))
  b <- trimws(as.character(unlist(panelB, use.names = FALSE)))
  if (!length(a) || !length(b))
    stop(.tr("Select at least one rater on each side."), call. = FALSE)
  if (anyDuplicated(c(a, b)))
    stop(.tr("Each rater can appear only once and on only one side."), call. = FALSE)
  list(a = a, b = b)
}

.ratingPanelWeights <- function(fit, rater, panelA, panelB) {
  if (!length(rater) || !nzchar(rater))
    stop(.tr("Assign the rater column to Rater ID to compare raters or panels."), call. = FALSE)
  panels <- .ratingPanelMembers(panelA, panelB)
  a <- panels$a
  b <- panels$b
  unknown <- setdiff(c(a, b), fit$facets$Level[fit$facets$Facet == rater])
  if (length(unknown))
    stop(.trf("No calibrated rating for: %s.", paste(unknown, collapse = ", ")), call. = FALSE)
  weights <- stats::setNames(c(rep(1/length(a), length(a)), rep(-1/length(b), length(b))), c(a, b))
  list(AminusB = weights)
}

.ratingPanelContrast <- function(fit, rater, response, panelA, panelB) {
  weights <- .ratingPanelWeights(fit, rater, panelA, panelB)
  summary(mfrmr::mfrm_contrasts(fit, weights, facet = rater,
    response_id = if (length(response) && nzchar(response)) response))
}

.ratingBenchmarkTable <- function(fit, options) {
  title <- .tr("Panel contrast after releasing each fixed ability")
  result <- tryCatch({
    if (!any(is.finite(fit$encoding$person_anchor)))
      stop(.tr("Supply at least one fixed person or script ability for this comparison."), call. = FALSE)
    rater <- if (length(options$rater) && nzchar(options$rater)) options$rater
    weights <- .ratingPanelWeights(fit, rater, options$panelA, options$panelB)
    mfrmr::mfrm_anchor_sensitivity(fit, weights, facet = rater)
  }, error = identity)
  if (inherits(result, "error"))
    return(.ratingScaleTable(title, data.frame(message = conditionMessage(result)),
      c(message = .tr("Comparison status")), 9))
  result$ReleasedID[is.na(result$ReleasedID)] <- .tr("None (original calibration)")
  cols <- c(ReleasedID = .tr("Released ID"), AnchorTheta = .tr("Reference ability (logits)"),
    RemainingAnchors = .tr("Abilities still fixed"), Estimate = .tr("A minus B (logits)"),
    Change = .tr("Change from original (logits)"), SE = .tr("Model SE"),
    Lower = .tr("Lower bound"), Upper = .tr("Upper bound"), Status = .tr("Inference status"))
  details <- !is.na(result$Detail)
  if (any(details)) {
    lines <- strsplit(result$Detail[details], "\n", fixed = TRUE)
    result$Detail[details] <- vapply(lines, function(x)
      paste(vapply(x, .ratingEngineWarning, character(1)), collapse = "\n"), character(1))
    cols <- c(cols, Detail = .tr("Refit details"))
  }
  table <- .ratingScaleTable(title, result, cols, 9,
    intervalTitle = .trf("95%% Wald interval for A minus B (logits)"))
  table$addFootnote(.tr("Each row releases one ability from the original calibration. Its interval conditions on the remaining reference values."))
  table
}

.ratingPanelInterpretation <- function(result) {
  if (identical(result$Status, "unidentified_contrast"))
    return(.tr("Check which persons, tasks and raters link the panels. The direction of the difference is unknown."))
  if (!identical(result$Status, "provided") || !is.finite(result$Lower) || !is.finite(result$Upper))
    return(NULL)
  if (result$Lower > 0)
    return(.tr("The interval lies above zero. The model suggests that A is more severe than B."))
  if (result$Upper < 0)
    return(.tr("The interval lies below zero. The model suggests that B is more severe than A."))
  .tr("The interval includes zero. The direction of the severity difference remains uncertain. This does not establish equivalence.")
}

.ratingPanelTable <- function(report, fit, options, response) {
  title <- .tr("Rater severity contrast (A minus B)")
  name <- function(x) if (length(x) && nzchar(x)) x
  result <- tryCatch(.ratingPanelContrast(fit, name(options$rater), response,
                                          options$panelA, options$panelB), error = identity)
  if (inherits(result, "error")) {
    table <- .ratingScaleTable(title, data.frame(message = conditionMessage(result)),
                              c(message = .tr("Comparison status")), 7)
  } else {
    result$SharedResponses <- .ratingPerformanceCount(result$SharedResponses, response)
    result$A <- paste(unlist(options$panelA), collapse = ", ")
    result$B <- paste(unlist(options$panelB), collapse = ", ")
    table <- .ratingScaleTable(title, result, c(A = .tr("Panel A"), B = .tr("Panel B"),
      Estimate = .tr("A minus B (logits)"), SE = .tr("Model SE"), Lower = .tr("Lower bound"),
      Upper = .tr("Upper bound"), SharedPersons = .tr("Shared persons"),
      SharedResponses = .tr("Shared essays or recordings"),
      if (identical(fit$method, "JML")) c(JMLInformativeSharedPersons = .tr("Informative shared persons")),
      Status = .tr("Inference status")), 7,
      intervalTitle = .trf("95%% Wald interval for A minus B (logits)"))
    interpretation <- .ratingPanelInterpretation(result)
    if (length(interpretation)) table$addFootnote(interpretation)
    table$addFootnote(.trf("Weight per rater: +1/%1$d in A and -1/%2$d in B. A positive difference means A is more severe. The 95%% Wald interval uses the joint model covariance.",
                               length(options$panelA), length(options$panelB)))
    if (NROW(fit$encoding$anchor_application$individual))
      table$addFootnote(.tr("Uncertainty in this contrast is conditional on the fixed locations. A difference fixed entirely by the anchors has no estimated interval."))
    table$addFootnote(if (identical(fit$method, "JML")) .tr("Ordinary JML uses links in the observed assignments. Informative shared persons have ratings in both panels and either a nonextreme total or a fixed ability. Zero shared essays or recordings means the panels scored different work.") else
      .tr("MML uses the common person population model and observed assignments. If the panels scored different essays or recordings, other facets or persons can still link them. Missing essay or recording IDs in either panel leave the shared count unknown."))
  }
  report[["panelContrast"]] <- table
}
