.ratingScaleFit <- function(input, options) {
  minScore <- if (isTRUE(options$specifyRange)) options$ratingMin
  maxScore <- if (isTRUE(options$specifyRange)) options$ratingMax
  method <- if (is.null(options$estimationMethod)) "MML" else match.arg(options$estimationMethod, c("MML", "JML"))
  model <- if (is.null(options$measurementModel)) "RSM" else match.arg(options$measurementModel, c("RSM", "PCM", "GMFRM"))
  if (model != "RSM" && !length(input$criterion))
    .quitAnalysis(.tr("Assign the criterion column to Criterion ID for this model."))
  if (model == "GMFRM" && method != "MML")
    .quitAnalysis(.tr("Select marginal maximum likelihood (MML) for the criterion-discrimination model."))
  anchors <- .ratingFixedAnchors(options, input)
  notes <- character()
  fit <- tryCatch(withCallingHandlers(
    mfrmr::fit_mfrm(input$data, person = input$person, facets = input$facets, score = input$score,
                    model = model, method = method, anchors = anchors, rating_min = minScore, rating_max = maxScore,
                    # GMFRM defaults to its slope facet for steps, even when the column is named "Common" or "RSM".
                    step_facet = if (model == "PCM") input$criterion,
                    slope_facet = if (model == "GMFRM") input$criterion),
    warning = function(w) {
      notes <<- c(notes, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) {
      msg <- .ratingSourceMessage(conditionMessage(e), options)
      prefix <- "Unmatched anchor in retained ratings: "
      if (startsWith(msg, prefix))
        .quitAnalysis(.trf("No retained rating matches this anchor: %s.", substring(msg, nchar(prefix) + 1L)))
      .quitAnalysis(.ratingEngineWarning(msg))
    })
  list(fit = fit, warnings = unique(notes), sourceRows = input$source[fit$encoding$retained_rows])
}

.ratingScaleTable <- function(title, data, columns, position, intervalTitle = NULL) {
  # Translate engine status values only; facet levels and other user data are labels.
  for (key in intersect(names(columns), c("Status", "Uncertainty")))
    data[[key]] <- .ratingStatus(data[[key]])
  for (key in intersect(names(columns), c("GStatus", "PhiStatus")))
    data[[key]] <- .tr(data[[key]])
  .tableResult(title, data[names(columns)], columns, position, intervalTitle)
}

ratingScaleInternal <- function(report, dataset, options) {
  wide <- identical(options$layout, "wide")
  scores <- if (wide) unlist(options$criteria) else options$score
  if (!length(options$person) || !nzchar(options$person) ||
      (!wide && !any(nzchar(c(options$rater, unlist(options$facets))))) ||
      !length(scores) || !all(nzchar(scores))) {
    report[["instructions"]] <- .messageBox(
      text = if (wide) .tr("Assign a person ID and the criterion score columns.")
             else .tr("Assign a person ID, a rater or other facet, and a rating."))
    .ratingSaveScores(dataset, options)
    return()
  }
  inspect <- isTRUE(options$inspectOnly)
  problem <- tryCatch({
    input <- .ratingScaleInput(dataset, options)
    .ratingScaleShowAudit(report, input, options,
                          details = wide || isTRUE(options$showAssignment) || isTRUE(options$overlapMap) || isTRUE(options$matchedWork) || inspect)
    needCounts <- isTRUE(options$ratingCounts)
    needMap <- isTRUE(options$raterCategoryPlot)
    needWork <- isTRUE(options$matchedWork)
    if (needCounts || needMap || needWork) {
      observed <- .ratingObservedRatings(input, options)
      if (needWork)
        report[["matchedWork"]] <- .ratingMatchedWork(input, observed, options)
      if (needCounts)
        report[["ratingCounts"]] <- .ratingCountTables(input, options, observed)
      if (needMap)
        report[["raterCategories"]] <- .ratingRaterCategories(input, observed, options)
    }
    if (isTRUE(options$compareRaters) && isTRUE(options$showPanelLinks)) {
      .ratingShowPanelLinks(report, input, options)
    }
    if (!inspect) calibration <- .ratingScaleFit(input, options)
    NULL
  }, validationError = identity)
  if (!is.null(problem)) {
    if (!isTRUE(options$saveScores)) stop(problem)
    report[["scoreWarning"]] <- .messageBox(
      title = .tr("Person scores are unavailable"), text = conditionMessage(problem), position = 0)
  }
  if (inspect || !is.null(problem)) {
    .ratingSaveScores(dataset, options)
    return()
  }
  fit <- calibration$fit
  if (isTRUE(options$showRScript))
    .showModelScript(report, .ratingModelScript(fit, options))
  e <- fit$encoding
  labels <- if (wide) .ratingWideLabels(names(e$retained_data), utils::tail(e$base_facets, 1L), e$score_col)
  response <- .ratingResponseId(options)
  anchors <- e$anchor_application$individual
  if (NROW(anchors)) {
    display <- anchors
    if (!"Person" %in% e$base_facets) display$Facet[display$Facet == "Person"] <- e$person_col
    display$Facet <- .ratingLabels(display$Facet, labels)
    table <- .ratingScaleTable(.tr("Fixed reference locations"), display,
      c(Facet = .tr("Facet"), Level = .tr("Level"), Anchor = .tr("Fixed location (logits)")), 3)
    table$addFootnote(.tr("These values were supplied from a reference calibration. Model uncertainty is conditional on the supplied values."))
    report[["anchorLocations"]] <- table
  }
  persons <- as.data.frame(fit, component = "person")
  jml <- identical(fit$method, "JML")
  fixedAbility <- persons$ScoreMethod == "fixed_anchor"
  extreme <- jml & persons$ExtremeFlag != 0L & !fixedAbility
  if (any(extreme)) {
    # Diagnostic counts omit free extremes. Their observed ratings are known.
    retained <- fit$encoding$retained_data
    counts <- table(as.character(retained[[fit$encoding$person_col]]))
    persons$ObsCount[extreme] <- as.integer(counts[as.character(persons$Person[extreme])])
    persons$ObsAvg[extreme] <- ifelse(persons$ExtremeFlag[extreme] < 0, fit$rating_min, fit$rating_max)
    persons$Estimate[extreme] <- NA_real_
  }

  overview <- data.frame(ratings = fit$n_obs, persons = fit$n_person, minimum = fit$rating_min,
    maximum = fit$rating_max, subsets = fit$connectivity$n_subsets, zero = sum(persons$ExtremeFlag == -1L),
    perfect = sum(persons$ExtremeFlag == 1L), converged = if (fit$converged) .tr("Yes") else .tr("No"),
    readiness = if (fit$readiness$ready) .tr("Ready") else .tr("Review required"))
  table <- .ratingScaleTable(.tr("Model summary"), overview, c(ratings = .tr("Ratings"),
    persons = .tr("Persons"), minimum = .tr("Minimum category"), maximum = .tr("Maximum category"),
    subsets = .tr("Connected subsets"), zero = .tr("All minimum"), perfect = .tr("All maximum"),
    converged = .tr("Converged"), readiness = .tr("Inference")), 2)
  table$addFootnote(.ratingRangeNote(c(fit$rating_min, fit$rating_max),
    range(e$retained_data[[e$score_col]]), options$specifyRange))
  version <- as.character(utils::packageVersion("mfrmr"))
  if (fit$model == "RSM")
    table$addFootnote(.trf("mfrmr %1$s. Model: %2$s with common thresholds. Calibration: %3$s. Person scores: %4$s.",
      version, fit$model, fit$method, fit$score_method))
  else
    table$addFootnote(.trf("mfrmr %1$s. Model: %2$s. Thresholds by %3$s. Calibration: %4$s. Person scores: %5$s.",
      version, if (fit$model == "GPCM") "GMFRM" else "PCM", .ratingLabels(e$step_facet, labels), fit$method, fit$score_method))
  if (jml) {
    counts <- fit$summary
    table$addFootnote(.trf("Ordinary JML used %1$d of %2$d ratings for calibration. Freely estimated persons with only minimum or only maximum ratings have no finite measure. Ratings of fixed persons contribute to calibration. No extreme-score adjustment was applied.",
      counts$CalibrationRows, counts$N))
    if (isTRUE(counts$FitDiagnosticRows != counts$CalibrationRows))
      table$addFootnote(.trf("Infit and outfit used %d ratings. Ratings with negligible model variance can contribute to calibration but are excluded from these diagnostics.",
        counts$FitDiagnosticRows))
  }
  for (note in calibration$warnings)
    table$addFootnote(.ratingEngineWarning(.ratingSourceMessage(note, options)))
  if (!fit$readiness$ready)
    table$addFootnote(.trf("Measures and plots withheld: %s.", paste(.ratingStatus(fit$readiness$reason_codes), collapse = "; ")))
  if ("unobserved_step_category" %in% fit$readiness$reason_codes)
    table$addFootnote(.tr("Open Rating diagnostics and select Use of rating categories to locate unused scores. Check the endpoints under Specify possible rating range against the rubric."))
  report[["overview"]] <- table
  if (isTRUE(options$compareRaters))
    .ratingPanelTable(report, fit, options, response)
  if (isTRUE(options$compareRaters) && isTRUE(options$useAnchors) && isTRUE(options$benchmarkSensitivity))
    report[["benchmarkSensitivity"]] <- .ratingBenchmarkTable(fit, options)
  fitCols <- .ratingFitColumns(jml, options$fitStatistic)
  needPathway <- isTRUE(options$pathwayMap)
  needResidual <- isTRUE(options$residualMap)
  if (needPathway || needResidual) {
    facet <- .ratingMapFacet(fit, options, wide)
    reason <- if (!length(facet)) {
      if (isTRUE(options$mapsByCriterion)) .tr("Assign the criterion column to Criterion ID for these maps.")
      else .tr("Assign a rater ID to show this plot.")
    } else if (!fit$readiness$ready) .tr("Check the model summary. The diagnostic map requires a model ready for interpretation.")
    if (needPathway)
      report[["pathway"]] <- .ratingPathwayMap(fit, facet, options, fitCols, reason)
    if (needResidual) {
      sourceRows <- calibration$sourceRows
      report[["residualMap"]] <- .ratingResidualMap(fit, facet, options, reason,
        sourceRows, response, labels)
    }
  }
  if (isTRUE(options$raterFitPlot)) {
    rater <- if (length(options$rater) && nzchar(options$rater)) options$rater
    report[["raterFit"]] <- .ratingRaterFit(fit, rater, fitCols)
  }
  if (isTRUE(options$categoryUse))
    report[["categoryUse"]] <- .ratingCategoryTable(fit, wide, labels)
  if (isTRUE(options$precisionCurve))
    report[["precision"]] <- .ratingPrecision(fit, options)
  if (isTRUE(options$raterCriterionBias))
    .ratingBiasResults(report, fit, options, wide,
                       calibration$sourceRows, response, labels)
  forest <- !identical(options$raterForest, FALSE) && length(options$rater) && nzchar(options$rater)
  focus <- NULL
  if (fit$model != "RSM") {
    selected <- options$shownCriterion
    if (length(selected) && nzchar(selected))
      focus <- selected
  }
  details <- NULL
  if (fit$readiness$ready || fit$model != "RSM" ||
                           "unobserved_step_category" %in% fit$readiness$reason_codes) {
    details <- .section(title = .tr("Facet measures, separation and thresholds"),
      position = 51)
    report[["modelDetails"]] <- details
  }
  if (fit$model != "RSM") {
    details[["thresholds"]] <- .ratingCriterionThresholds(fit, focus)
  } else if (!is.null(details)) {
    steps <- as.data.frame(fit, component = "steps")
    if (!fit$readiness$ready) {
      steps$Estimate[] <- NA_real_
      steps$ModelSE[] <- NA_real_
    }
    table <- .ratingScaleTable(.tr("Common category thresholds"), steps,
      c(FromCategory = .tr("From"), ToCategory = .tr("To"), Estimate = .tr("Threshold (logits)"),
        ModelSE = .tr("Model SE")), 5)
    reversed <- which(diff(steps$Estimate) < 0) + 1L
    if (length(reversed))
      table$addFootnote(.trf("Thresholds out of order: the threshold entering category %s is lower than the preceding threshold.",
        paste(steps$ToCategory[reversed], collapse = ", ")))
    if (!fit$readiness$ready) {
      missing <- setdiff(c(fit$rating_min, steps$ToCategory), e$retained_data[[e$score_col]])
      table$addFootnote(.trf("No retained ratings in categories %s. Common threshold estimates and standard errors are withheld.",
                                 paste(missing, collapse = ", ")))
    }
    details[["thresholds"]] <- table
  }
  if (!fit$readiness$ready) {
    .ratingSaveScores(dataset, options)
    return()
  }
  if (forest)
    report[["raterForest"]] <- .ratingForest(fit, options$rater)
  if (isTRUE(options$fairAverage)) {
    fairScores <- .ratingFairTable(report, fit, persons, options, labels)
    if (isTRUE(options$scoreComparison))
      report[["scoreComparison"]] <- .ratingPersonComparison(fit, fairScores, options)
  }

  personDetails <- .section(title = .tr("Person score details"), position = 52)
  ratingCols <- if (!isTRUE(options$fairAverage))
    c(ObsCount = .tr("Ratings"), ObsAvg = .tr("Observed mean"), FairM = .tr("Fair(M)"))
  scoreCols <- if (jml) c(Estimate = .tr("JML measure (logits)"), ModelSE = .tr("Model SE"))
               else c(EAP = .tr("EAP (logits)"), PosteriorSD = .tr("Posterior SD"))
  showExtremes <- jml && any(persons$ExtremeFlag != 0L)
  if (showExtremes) {
    persons$ExtremeScore <- ""
    persons$ExtremeScore[persons$ExtremeFlag == -1L] <- .tr("All ratings at minimum")
    persons$ExtremeScore[persons$ExtremeFlag == 1L] <- .tr("All ratings at maximum")
  }
  if (any(fixedAbility)) {
    persons$LocationSource <- ifelse(fixedAbility, .tr("Fixed"),
      ifelse(extreme, .tr("Unavailable"), .tr("Estimated")))
    persons$ModelSE[fixedAbility] <- NA_real_
  }
  personDetails[["personMeasures"]] <- .ratingScaleTable(.tr("Person measures"), persons,
    c(Person = .tr("Person"), scoreCols, if (showExtremes) c(ExtremeScore = .tr("Extreme score")),
      if (any(fixedAbility)) c(LocationSource = .tr("Location source")), ratingCols, fitCols), 1)
  report[["personDetails"]] <- personDetails
  facets <- as.data.frame(fit, component = "facets")
  if (NROW(anchors)) {
    fixed <- rep(FALSE, nrow(facets))
    for (key in unique(anchors$Facet))
      fixed <- fixed | (facets$Facet == key & facets$Level %in% anchors$Level[anchors$Facet == key])
    facets$LocationSource <- ifelse(fixed, .tr("Fixed"), .tr("Estimated"))
    facets$ModelSE[fixed] <- NA_real_
  }
  facets$Facet <- .ratingLabels(facets$Facet, labels)
  table <- .ratingScaleTable(.tr("Facet measures"), facets,
    c(Facet = .tr("Facet"), Level = .tr("Level"), Estimate = .tr("Measure (logits)"),
      if (NROW(anchors)) c(LocationSource = .tr("Location source")),
      ModelSE = .tr("Model SE"),
      ObsCount = if (any(extreme)) .tr("Calibration ratings") else .tr("Ratings"),
      ObsAvg = if (any(extreme)) .tr("Calibration rating mean") else .tr("Observed mean"),
      FairM = .tr("Fair(M)"), fitCols), 3)
  if (length(options$rater) && nzchar(options$rater))
    table$addFootnote(.tr("With higher scores indicating better performance, a rater at -1 logit is more lenient than a rater at zero under the same scoring conditions."))
  details[["facetMeasures"]] <- table
  if (fit$model == "GPCM") {
    table <- .ratingScaleTable(.tr("Discrimination by criterion"), fit$slopes,
      c(Level = .tr("Criterion"), Estimate = .tr("Discrimination"), ModelSE = .tr("Model SE")), 5)
    table$addFootnote(.tr("The geometric mean of the criterion discriminations is one. Larger values indicate a steeper change in adjacent-category log odds per logit of ability."))
    details[["criterionSlopes"]] <- table
  }
  showUnexpected <- isTRUE(options$unexpectedRatings)
  diagnostics <- mfrmr::diagnose_mfrm(fit)
  details[["separation"]] <- .ratingSeparationTable(fit, diagnostics,
      if (length(options$rater) && nzchar(options$rater)) options$rater, labels)
  if (showUnexpected) {
    sourceRows <- calibration$sourceRows
    report[["unexpected"]] <- .ratingUnexpectedTable(fit, diagnostics,
      response,
      sourceRows, labels)
  }
  if (isTRUE(options$raterAgreement))
    report[["agreement"]] <- .ratingAgreementTable(fit,
      if (length(options$rater) && nzchar(options$rater)) options$rater,
      response, labels)
  if (isTRUE(options$residualPca))
    .ratingResidualPca(report, fit, options$pcaGrouping, labels)
  types <- c(wrightMap = "wright", categoryCurves = "category_curves")
  titles <- c(wrightMap = .tr("Wright map"), categoryCurves = .tr("Category probability curves"))
  for (key in names(types)) {
    if (isTRUE(options[[key]])) {
      byCriterion <- key == "categoryCurves" && fit$model != "RSM"
      figure <- .figure(title = titles[[key]], width = 610, height = 420, position = 40 + match(key, names(types)))
      report[[key]] <- figure
      figure$plotObject <- .ratingScalePlot(fit, types[[key]], wide, if (byCriterion) focus)
    }
  }
  .ratingSaveScores(dataset, options, persons)
}
