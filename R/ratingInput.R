.ratingResponseId <- function(options) {
  id <- if (isTRUE(options$personIsPerformance)) options$person else options$responseId
  if (length(id) && nzchar(id)) id
}

# Only the two columns created when reshaping wide data get display names.
.ratingWideLabels <- function(columns, criterion, score) {
  generated <- c(criterion, score)
  original <- setdiff(columns, generated)
  display <- enc2utf8(c(original, .tr("Criterion"), .tr("Score")))
  translated <- utils::tail(make.unique(display), 2L)
  stats::setNames(translated, generated)
}

.ratingLabels <- function(columns, labels) {
  i <- match(columns, names(labels))
  columns[!is.na(i)] <- unname(labels[i[!is.na(i)]])
  columns
}

.ratingScaleInput <- function(dataset, options, integerScores = TRUE) {
  wide <- identical(options$layout, "wide")
  person <- options$person
  rater <- options$rater[nzchar(options$rater)]
  response <- .ratingResponseId(options)
  facets <- c(rater, unlist(options$facets, use.names = FALSE))
  ratings <- if (wide) unlist(options$criteria, use.names = FALSE) else options$score
  roles <- c(person, facets, if (!isTRUE(options$personIsPerformance)) response, ratings)
  if (anyDuplicated(roles) || !all(roles %in% names(dataset)))
    .quitAnalysis(.tr("Assign a different data column to each role."))

  values <- lapply(ratings, function(key) {
    raw <- dataset[[key]]
    if (is.factor(raw)) raw <- as.character(raw)
    if (is.character(raw)) raw[!nzchar(trimws(raw))] <- NA_character_
    number <- suppressWarnings(as.numeric(raw))
    # An empty scale cell can arrive as NaN. Normalize it before validation.
    number[is.na(raw)] <- NA_real_
    invalid <- !is.finite(number)
    if (integerScores) invalid <- invalid | number != trunc(number) | abs(number) > .Machine$integer.max
    bad <- which(!is.na(raw) & invalid)
    if (length(bad)) {
      message <- if (integerScores) .tr("Ratings must be integer scores.") else .tr("Scores must be finite numbers.")
      .quitAnalysis(.trf("%1$s Check column '%2$s', input row %3$d.", message, key, bad[1L]))
    }
    number
  })
  n <- nrow(dataset)
  source <- rep(seq_len(n), each = length(ratings))
  ids <- unique(c(person, facets, response))
  data <- as.data.frame(dataset)[source, ids, drop = FALSE]
  # Desktop can supply numeric NaN for a missing ID. Preserve it as missing when
  # ID columns are later converted to text, along with whitespace-only cells.
  for (key in ids) {
    id <- data[[key]]
    data[[key]][is.na(id) | !nzchar(trimws(as.character(id)))] <- NA
  }
  if (length(response)) {
    id <- trimws(as.character(data[[response]]))
    id[!nzchar(id)] <- NA_character_
    data[[response]] <- id
  }
  if (wide) {
    # Preserve original ID names, even if the scoring sheet already uses "Criterion" or "Score".
    generated <- utils::tail(make.unique(c(names(data), "Criterion", "Score")), 2L)
    data[[generated[1L]]] <- rep(ratings, times = n)
    facets <- c(facets, generated[1L])
    score <- generated[2L]
    criterion <- generated[1L]
  } else {
    score <- ratings
    criterion <- options$criterion
  }
  data[[score]] <- as.vector(t(do.call(cbind, values)))
  rownames(data) <- NULL
  list(data = data, source = source, person = person, facets = facets, rater = rater,
       response = response, score = score, criterion = criterion, n = n,
       displayLabels = if (wide) .ratingWideLabels(names(data), criterion, score))
}

.ratingAuditData <- function(input) {
  data <- input$data
  ids <- c(input$person, input$facets)
  for (key in unique(c(ids, input$response))) {
    x <- trimws(as.character(data[[key]]))
    x[!nzchar(x)] <- NA_character_
    data[[key]] <- x
  }
  data
}

.ratingScaleAudit <- function(input, raterParent = NULL, details = TRUE) {
  data <- .ratingAuditData(input)
  ids <- c(input$person, input$facets)
  missingID <- !stats::complete.cases(data[ids])
  missingScore <- is.na(data[[input$score]])
  used <- !(missingID | missingScore)
  status <- rep(.tr("Used"), nrow(data))
  status[missingID] <- .tr("Missing model ID")
  status[missingScore] <- .tr("Missing rating")
  status[missingID & missingScore] <- .tr("Missing model ID and rating")

  valid <- data[used, , drop = FALSE]
  person <- valid[[input$person]]
  rater <- if (length(input$rater)) valid[[input$rater]]
  if (length(raterParent))
    rater <- paste(encodeString(rater, quote = '"'), .tr("within"), encodeString(valid[[raterParent]], quote = '"'))
  performance <- rep(NA_character_, nrow(valid))
  repeats <- missingWork <- rep(FALSE, nrow(data))
  if (length(input$response)) {
    resp <- valid[[input$response]]
    # Integer pairs keep reused performance labels distinct across persons.
    known <- !is.na(resp)
    missingWork[used] <- !known
    performance[known] <- paste(match(person[known], unique(person)), match(resp[known], unique(resp)))
    keys <- valid[unique(c(ids, input$response))]
    repeats[used] <- known & (duplicated(keys) | duplicated(keys, fromLast = TRUE))
  }
  summary <- data.frame(inputRows = input$n, cells = nrow(data), used = sum(used), omitted = sum(!used),
    missingRatingOnly = sum(missingScore & !missingID), missingIDOnly = sum(missingID & !missingScore),
    missingBoth = sum(missingID & missingScore), persons = length(unique(person)),
    performances = if (length(input$response) && !anyNA(performance)) length(unique(performance)) else NA_integer_,
    raters = if (length(input$rater)) length(unique(rater)) else NA_integer_)

  if (!details && !any(repeats | missingWork)) return(list(summary = summary))

  overlap <- NULL
  coRated <- NULL
  if (length(unique(rater)) >= 2L) {
    persons <- split(person, rater)
    performances <- split(performance, rater)
    pairs <- utils::combn(names(persons), 2L)
    shared <- function(first, second) length(intersect(first, second))
    overlap <- data.frame(first = pairs[1L, ], second = pairs[2L, ],
      persons = mapply(shared, persons[pairs[1L, ]], persons[pairs[2L, ]], USE.NAMES = FALSE),
      performances = mapply(function(a, b) {
        if (anyNA(a) || anyNA(b)) return(NA_integer_)
        shared(a, b)
      }, performances[pairs[1L, ]], performances[pairs[2L, ]], USE.NAMES = FALSE))
    if (length(input$response)) {
      memberships <- unique(data.frame(key = performance, person = person,
        performance = valid[[input$response]], rater = rater))
      groups <- split(memberships, memberships$key)
      sharedGroups <- Filter(function(x) nrow(x) > 1L, groups)
      if (length(sharedGroups)) coRated <- do.call(rbind, lapply(sharedGroups, function(x)
        data.frame(person = x$person[1L], performance = x$performance[1L], count = nrow(x),
                   raters = paste(sort(x$rater), collapse = ", "))))
    }
  }

  # Column keys are internal; display labels come from the user's scoring sheet.
  fields <- data[unique(c(input$person, input$response, input$facets, input$score))]
  fieldLabels <- .ratingLabels(names(fields), input$displayLabels)
  names(fields) <- paste0("field", seq_along(fields))
  status[repeats] <- .tr("Used (repeated cell)")
  status[missingWork] <- .tr("Used (missing work ID)")
  trace <- data.frame(source = input$source, fields, status = status, check.names = FALSE)
  columns <- c(source = .tr("Input row"), stats::setNames(fieldLabels, names(fields)), status = .tr("Use"))
  list(summary = summary, overlap = overlap, coRated = coRated, columns = columns,
       repeatRows = length(unique(input$source[repeats])),
       missingWorkRows = length(unique(input$source[missingWork])),
       preview = utils::head(trace, 12L), issues = trace[!used | repeats | missingWork, , drop = FALSE])
}

.ratingScaleShowAudit <- function(report, input, options, raterParent = NULL, details = TRUE) {
  audit <- .ratingScaleAudit(input, raterParent, details)
  audit$summary$performances <- .ratingPerformanceCount(audit$summary$performances, input$response)
  summary <- .ratingScaleTable(.tr("Scoring sheet"), audit$summary,
    c(inputRows = .tr("Input rows"), cells = .tr("Rating cells"), used = .tr("Used ratings"),
      omitted = .tr("Omitted ratings"), missingRatingOnly = .tr("Missing rating only"),
      missingIDOnly = .tr("Missing model ID only"), missingBoth = .tr("Both missing"),
      persons = .tr("Persons"), performances = .tr("Essays or recordings"), raters = .tr("Raters")), 1)
  summary$addFootnote(.tr("Each distinct essay or recording counts once per person, even when several raters score it. A missing ID makes the total unknown. The rating can still be used."))
  summary$addFootnote(.tr("Counts cover entered ratings only. Check the assignment roster for missing submissions. A blank score is missing. Zero counts as a score."))
  if (isTRUE(audit$repeatRows > 0L))
    summary$addFootnote(.trf("Input rows with repeated ratings: %d. The ratings were retained. Check the original rows in Ratings to review.", audit$repeatRows))
  if (isTRUE(audit$missingWorkRows > 0L))
    summary$addFootnote(.trf("Input rows with usable ratings but no work ID: %d. Check Ratings to review before comparing the same work.", audit$missingWorkRows))
  inspect <- isTRUE(options$inspectOnly) || isTRUE(options$showAssignment)
  if (!inspect && NROW(audit$issues))
    summary$addFootnote(.tr("Check the input row numbers under Rating rows and rater overlap."))
  report[["scoringSheet"]] <- summary
  if (is.null(audit$preview)) return(invisible(NULL))
  rows <- .section(title = .tr("Rating rows and rater overlap"),
                              position = if (inspect) 4 else 53)
  rows[["inputPreview"]] <- .ratingScaleTable(.tr("Rating rows (first 12)"), audit$preview,
                                              audit$columns, 4)
  if (isTRUE(options$overlapMap))
    report[["overlapMap"]] <- .ratingOverlapMap(audit$overlap, options)
  if (!is.null(audit$overlap)) {
    audit$overlap$performances <- .ratingPerformanceCount(audit$overlap$performances, input$response)
    table <- .ratingScaleTable(.tr("Rater overlap"), audit$overlap, c(first = .tr("Rater A"),
      second = .tr("Rater B"), persons = .tr("Shared persons"),
      performances = .tr("Shared essays or recordings")), 2)
    table$addFootnote(.tr("A shared essay or recording has the same person ID and essay or recording ID for both raters. Zero means the raters scored different work. A missing ID on either side makes the count unknown."))
    rows[["raterOverlap"]] <- table
  }
  if (!is.null(audit$coRated))
    rows[["sharedPerformances"]] <- .ratingScaleTable(.tr("Essays or recordings scored by multiple raters"),
      audit$coRated, c(person = .tr("Person"), performance = .tr("Essay or recording ID"),
      count = .tr("Number of raters"), raters = .tr("Raters")), 3)
  if (nrow(audit$issues)) {
    table <- .ratingScaleTable(.tr("Ratings to review"),
                               audit$issues, audit$columns, 1)
    table$addFootnote(.tr("Repeated entries for the same essay or recording and the same facet levels are retained. Input row numbers follow the active data order."))
    rows[["ratingIssues"]] <- table
  }
  report[["inputDetails"]] <- rows
  if (isTRUE(options$inspectOnly) && audit$summary$used > 0) {
    connectivity <- tryCatch(mfrmr::check_mfrm_connectivity(input$data, person = input$person,
      facets = input$facets, score = input$score,
      rater_facet = if (length(input$rater)) input$rater,
      rating_min = if (isTRUE(options$specifyRange)) options$ratingMin,
      rating_max = if (isTRUE(options$specifyRange)) options$ratingMax),
      error = function(e) e)
    if (inherits(connectivity, "error"))
      summary$addFootnote(.ratingEngineWarning(.ratingSourceMessage(conditionMessage(connectivity), options)))
    else {
      summary$addFootnote(.trf("Connected subsets across all model facets: %d.", connectivity$n_subsets))
      if (length(input$rater) && !is.null(connectivity$rater_linkage$n_components))
        summary$addFootnote(.trf("Connected subsets using shared persons and raters only: %d.",
                                    connectivity$rater_linkage$n_components))
    }
  }
}
