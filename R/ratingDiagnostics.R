.ratingSeparationTable <- function(fit, diagnostics, rater, labels = NULL) {
  data <- diagnostics$reliability
  data$Facet[1L] <- fit$encoding$person_col
  data$Facet <- .ratingLabels(data$Facet, labels)
  table <- .ratingScaleTable(.tr("Separation and reliability"), data,
    c(Facet = .tr("Facet"), N = .tr("Levels"), ModelSeparation = .tr("Model separation"),
      ModelReliability = .tr("Model reliability"), RealSeparation = .tr("Real separation"),
      RealReliability = .tr("Real reliability")), 4)
  if (length(rater) && rater %in% data$Facet)
    table$addFootnote(.tr("For raters, higher reliability means their severity differences are easier to distinguish."),
                      colNames = c("ModelReliability", "RealReliability"), rowNames = rownames(data)[match(rater, data$Facet)])
  table$addFootnote(if (identical(fit$method, "JML")) .tr("JML separation uses the sample variance of finite measures corrected for mean squared measurement error. Real indices use fit-inflated standard errors.") else
    .tr("Person separation uses the variance of EAP scores and mean squared posterior SD. Facet separation uses the spread of measures after subtracting mean squared SE. Real indices use fit-inflated SEs."))
  table
}

.ratingUnexpectedTable <- function(fit, diagnostics, response, sourceRows, labels = NULL) {
  rows <- diagnostics$unexpected
  enc <- fit$encoding
  ids <- unique(c(enc$person_col, response, enc$base_facets, enc$score_col))
  index <- match(rownames(rows), rownames(enc$retained_data))
  data <- enc$retained_data[index, ids, drop = FALSE]
  names(data) <- paste0("field", seq_along(ids))
  cols <- stats::setNames(.ratingLabels(ids, labels), names(data))
  data$source <- sourceRows[index]
  data$expected <- rows[[ncol(rows) - 1L]]
  data$residual <- rows[[ncol(rows)]]
  table <- .ratingScaleTable(.tr("Unexpected ratings"), data, c(source = .tr("Input row"),
    cols, expected = .tr("Expected rating"), residual = .tr("Standardized residual")), 21)
  table$addFootnote(.trf("Ratings with an absolute Pearson residual of at least 2: %d. Listed in descending order of absolute residual.", nrow(rows)))
  table
}

.ratingAgreementTable <- function(fit, rater, response, labels = NULL) {
  title <- .tr("Exact agreement between raters")
  enc <- fit$encoding
  unit <- unique(c(enc$person_col, response, setdiff(enc$base_facets, rater)))
  if (!length(rater)) {
    reason <- .tr("Assign a Rater ID to compare ratings.")
  } else if (!length(response)) {
    reason <- .tr("Assign an essay or recording ID to match ratings of the same work.")
  } else {
    result <- tryCatch(mfrmr::interrater_agreement(fit, rater = rater, unit = unit,
      metric = "exact", model_expected = TRUE)$model_expected, error = identity)
    if (!inherits(result, "error")) {
      table <- .ratingScaleTable(title, result, c(ObservedExact = .tr("Observed proportion"),
        ExpectedExact = .tr("Model-expected proportion"), Units = .tr("Paired units"),
        ObservedPairs = .tr("Observed pairs"), Pairs = .tr("Usable pairs"),
        Status = .tr("Status")), 22)
      table$addFootnote(.trf("Ratings are paired within %s. Both proportions use the same usable rater pairs. The expectation assumes independent ratings conditional on the fitted person measure.", paste(.ratingLabels(unit, labels), collapse = ", ")))
      return(table)
    }
    reason <- .tr(conditionMessage(result))
  }
  .ratingScaleTable(title, data.frame(reason = reason), c(reason = .tr("Unavailable")), 22)
}

.ratingBiasResults <- function(results, fit, options, wide, sourceRows, response, labels) {
  title <- .tr("Rater-by-criterion bias")
  unavailable <- function(reason) {
    results[["raterCriterionBias"]] <- .ratingScaleTable(title, data.frame(reason = reason),
      c(reason = .tr("Unavailable")), 24)
    invisible(NULL)
  }
  if (!length(options$rater) || !nzchar(options$rater))
    return(unavailable(.tr("Assign a Rater ID to examine rater-by-criterion bias.")))
  rater <- options$rater
  facets <- fit$encoding$base_facets
  criterion <- if (wide) utils::tail(facets, 1L) else if (length(options$criterion) && nzchar(options$criterion))
    options$criterion
  if (!length(criterion) || !criterion %in% setdiff(facets, rater))
    return(unavailable(.tr("Assign the criterion column to Criterion ID for this table.")))
  if (!fit$readiness$ready)
    return(unavailable(paste(.ratingStatus(fit$readiness$reason_codes), collapse = "; ")))

  local <- mfrmr::estimate_bias(fit, facet_a = rater, facet_b = criterion,
                                method = "local", p_adjust = "holm")
  cells <- local$table
  if (!nrow(cells)) return(unavailable(.tr("No rater and criterion combination has usable ratings.")))
  if (length(unique(cells$LevelA)) < 2L || length(unique(cells$LevelB)) < 2L)
    return(unavailable(.tr("This comparison requires usable ratings from at least two raters and two criteria.")))
  results[["raterCriterionBias"]] <- .ratingBiasTable(title, cells, fit, rater, criterion)
  if (isTRUE(options$biasHeatmap))
    results[["biasHeatmap"]] <- .ratingBiasHeatmap(cells)
  if (isTRUE(options$biasContrasts)) {
    # Table 14 holds the target (facet_a) fixed and varies the context (facet_b).
    raters <- !identical(options$biasDirection, "criteria")
    pairs <- if (raters) mfrmr::estimate_bias(fit, facet_a = criterion, facet_b = rater,
      method = "local", p_adjust = "holm")$pairwise else local$pairwise
    results[["biasContrasts"]] <- .ratingBiasContrasts(pairs, raters)
  }
  if (isTRUE(options$biasRatings))
    results[["biasRatings"]] <- .ratingBiasRatings(fit, cells, options, wide, rater, criterion,
      sourceRows, response, labels)
}

.ratingBiasTable <- function(title, cells, fit, rater, criterion) {
  enc <- fit$encoding
  d <- enc$retained_data
  # Use the same finite person measures as the original-ratings table.
  keep <- is.finite(fit$person$Estimate[enc$person0 + 1L])
  a <- unique(cells$LevelA)
  b <- unique(cells$LevelB)
  key <- function(x, y) (match(x, a) - 1) * length(b) + match(y, b)
  group <- match(key(d[[rater]][keep], d[[criterion]][keep]), key(cells$LevelA, cells$LevelB))
  uniqueIDs <- !duplicated(data.frame(group, person = enc$person0[keep]))
  cells$PersonCount <- tabulate(group[uniqueIDs], nrow(cells))
  cells$PersonCount[tabulate(group, nrow(cells)) != cells$ObsCount] <- NA_integer_
  columns <- c(LevelA = .tr("Rater"), LevelB = .tr("Criterion"),
    PersonCount = .tr("Distinct person IDs"), ObsCount = .tr("Usable ratings"),
    ObsExpAvg = .tr("Observed minus expected (points)"), BiasSize = .tr("Extra severity (logits)"),
    BiasSE = .tr("Conditional SE"), t = .tr("t"), df = .tr("df"), pValue = .tr("Unadjusted p"),
    pAdj = .tr("Holm-adjusted p"))
  boundary <- cells$ObsScore == cells$ObsCount * fit$rating_min | cells$ObsScore == cells$ObsCount * fit$rating_max
  if (any(boundary) || any(!is.finite(cells$pValue))) {
    cells$note <- vapply(seq_len(nrow(cells)), function(i) {
      notes <- c(if (boundary[i]) .tr("Extreme cell total adjusted"),
        if (!is.finite(cells$BiasSize[i])) .tr("Local estimate unavailable"),
        if (!is.finite(cells$pValue[i])) .tr("Cell test unavailable"))
      paste(notes, collapse = "; ")
    }, character(1))
    columns <- c(columns, note = .tr("Cell note"))
  }
  table <- .ratingScaleTable(title, cells, columns, 24)
  table$addFootnote(.tr("Each row compares one rater on one criterion with the additive model. A negative observed minus expected difference means a lower rating than expected, in rubric points. Positive extra severity means stricter scoring, in logits."))
  table$addFootnote(.trf("FACETS Table 13 uses the same sign for Bias = Difficulty and the opposite sign for Bias = Ability. Prob. is the unadjusted p. Holm adjustment covers %d tested combinations. Tests hold person and facet measures fixed.", cells$NTested[1L]))
  if (any(cells$PersonCount < cells$ObsCount, na.rm = TRUE))
    table$addFootnote(.tr("Some person IDs contribute more than one rating to a combination. Check scoring occasions and possible dependence before interpreting the p values."))
  if (anyNA(cells$PersonCount))
    table$addFootnote(.tr("A missing ID count means the input rows could not be matched to the local estimate."))
  if (any(boundary))
    table$addFootnote(.tr("For a cell with only minimum or maximum ratings, the local fit moves its total 0.3 points towards the interior. The observed score difference uses the original ratings."))
  table
}

.ratingCategories <- function(fit, groups) {
  enc <- fit$encoding
  data <- enc$retained_data
  categories <- seq.int(fit$rating_min, fit$rating_max)
  score <- factor(data[[enc$score_col]], levels = categories)
  measure <- fit$person$Estimate[enc$person0 + 1L]
  measure[!is.finite(measure)] <- NA_real_
  if (!fit$readiness$ready) measure[] <- NA_real_
  summarize <- function(group, facet) {
    level <- factor(group)
    counts <- table(score, level)
    means <- tapply(measure, list(score, level), mean, na.rm = TRUE)
    means[is.nan(means)] <- NA_real_
    data.frame(facet = facet, level = rep(levels(level), each = length(categories)),
      category = categories, count = as.integer(counts), mean = as.numeric(means))
  }
  do.call(rbind, lapply(groups, function(key) summarize(data[[key]], key)))
}

.ratingRangeNote <- function(bounds, observed, specified) {
  if (isTRUE(specified))
    return(.trf("Specified rubric range: %1$d to %2$d. Observed minimum: %3$d. Observed maximum: %4$d.",
                    bounds[1L], bounds[2L], observed[1L], observed[2L]))
  .trf("Range inferred from retained ratings: %1$d to %2$d. If the rubric extends beyond this range, enter its endpoints under Specify possible rating range.",
           bounds[1L], bounds[2L])
}

.ratingObservedRatings <- function(input, options) {
  data <- .ratingAuditData(input)
  fields <- c(input$person, input$facets, input$score)
  used <- stats::complete.cases(data[fields])
  data <- data[used, , drop = FALSE]
  score <- data[[input$score]]
  if (!length(score))
    return(.tr("No ratings have both a score and all required model IDs."))
  observed <- range(score)
  bounds <- if (isTRUE(options$specifyRange)) c(options$ratingMin, options$ratingMax) else observed
  if (observed[1L] < bounds[1L] || observed[2L] > bounds[2L] ||
      (isTRUE(options$specifyRange) && bounds[1L] >= bounds[2L]))
    return(.tr("Check the minimum and maximum against the observed scores."))

  list(data = data, score = score, observed = observed, bounds = bounds, source = input$source[used])
}

.ratingCountMatrix <- function(id, score, categories) {
  table(as.character(id), factor(score, levels = categories))
}

.ratingCountTables <- function(input, options, ratings = .ratingObservedRatings(input, options)) {
  title <- .tr("Observed rating counts")
  if (is.character(ratings))
    return(.messageBox(title = title, text = ratings, position = 22))
  data <- ratings$data
  score <- ratings$score
  observed <- ratings$observed
  bounds <- ratings$bounds
  # For a wide rubric use one row per observed ID/score pair to keep the result readable.
  long <- diff(as.double(bounds)) + 1 > 20
  categories <- if (long) sort(unique(score)) else seq.int(bounds[1L], bounds[2L])
  result <- .section(title = title, position = 22)
  for (role in c("person", if (length(input$rater)) "rater")) {
    id <- data[[input[[role]]]]
    person <- role == "person"
    idTitle <- if (person) .tr("Person") else .tr("Rater")
    tableTitle <- if (person) .tr("Ratings received by person") else .tr("Ratings given by rater")
    if (long) {
      rows <- stats::aggregate(list(count = rep.int(1L, length(score))), list(id = id, score = score), sum)
      columns <- c(id = idTitle, score = .tr("Score"), count = .tr("Ratings"))
      footnote <- .tr("Only observed ID and score combinations are listed. All other counts are zero.")
    } else {
      counts <- .ratingCountMatrix(id, score, categories)
      keys <- paste0("category", seq_along(categories))
      rows <- data.frame(id = rownames(counts), total = as.integer(rowSums(counts)))
      rows[keys] <- as.data.frame.matrix(counts)
      columns <- c(id = idTitle, total = .tr("Ratings"), stats::setNames(as.character(categories), keys))
      footnote <- .tr("Each score column gives a count. Zero means this ID had no retained ratings with that score. Totals include ratings at the endpoints.")
    }
    tab <- .ratingScaleTable(tableTitle, rows, columns, if (person) 1 else 2)
    tab$addFootnote(.ratingRangeNote(bounds, observed, options$specifyRange))
    tab$addFootnote(footnote)
    result[[role]] <- tab
  }
  result
}

.ratingCategoryTable <- function(fit, wide, labels = NULL) {
  groups <- fit$encoding$base_facets
  if (wide) groups <- utils::tail(groups, 1L)
  data <- .ratingCategories(fit, groups)
  data$facet <- .ratingLabels(data$facet, labels)
  table <- .ratingScaleTable(.tr("Use of rating categories"), data,
    c(facet = .tr("Facet"), level = .tr("Level"), category = .tr("Category"),
      count = .tr("Ratings"), mean = if (identical(fit$method, "JML")) .tr("Mean finite JML measure (logits)") else .tr("Mean person EAP (logits)")), 23)
  table$addFootnote(.tr("Each mean weights the person measure once per retained rating in the category. A zero count marks an unused rubric category."))
  table
}
