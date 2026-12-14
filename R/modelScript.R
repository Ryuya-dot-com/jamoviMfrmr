# R literals keep user-defined column names and text separate from executable syntax.
.scriptLiteral <- function(x) {
  paste(deparse(unname(x), width.cutoff = 90L,
                control = c("keepInteger", "keepNA", "digits17")), collapse = "\n")
}

.scriptStart <- function() {
  engine <- paste0("mfrmr=url::", utils::packageDescription("jamoviMfrmr", fields = "Config/mfrmr/source"))
  c(if (length(engine)) paste0("# pak::pkg_install(", .scriptLiteral(engine[[1L]]), ")"),
    paste0("# ", .tr("Select a UTF-8 CSV containing the same rows and original column names as the jamovi analysis.")),
    'sheet <- read.csv(file.choose(), check.names = FALSE, colClasses = "character",',
    '                  na.strings = "", fileEncoding = "UTF-8-BOM")',
    "",
    "as_score <- function(x) {",
    "  x <- trimws(as.character(x))",
    '  x[x == ""] <- NA_character_',
    "  value <- as.numeric(x)",
    "  stopifnot(all(is.na(x) | is.finite(value)))",
    "  value",
    "}", "")
}

.ratingPanelScript <- function(fit, options, rater, response) {
  if (!isTRUE(options$compareRaters)) return(NULL)
  weights <- tryCatch(.ratingPanelWeights(fit, rater, options$panelA, options$panelB), error = identity)
  if (inherits(weights, "error")) {
    reason <- gsub("[\r\n]+", " ", conditionMessage(weights))
    return(c("", paste0("# ", .trf("Panel comparison unavailable: %s", reason))))
  }
  w <- weights$AminusB
  c("", paste0("weights <- list(AminusB = setNames(", .scriptLiteral(w), ", ", .scriptLiteral(names(w)), "))"),
    paste0("contrast <- mfrmr::mfrm_contrasts(fit, weights, facet = ", .scriptLiteral(rater),
           ", response_id = ", .scriptLiteral(response), ")"),
    "print(summary(contrast))",
    if (isTRUE(options$benchmarkSensitivity) && any(is.finite(fit$encoding$person_anchor)))
      paste0("print(mfrmr::mfrm_anchor_sensitivity(fit, weights, facet = ", .scriptLiteral(rater), "))"))
}

.ratingModelScript <- function(fit, options) {
  e <- fit$encoding
  score <- .scriptLiteral(e$score_col)
  response <- .ratingResponseId(options)
  rater <- if (length(options$rater) && nzchar(options$rater)) options$rater
  model <- if (identical(fit$model, "GPCM")) "GMFRM" else fit$model
  wide <- identical(options$layout, "wide")
  if (wide) {
    columns <- unlist(options$criteria, use.names = FALSE)
    criterion <- utils::tail(e$base_facets, 1L)
    ids <- unique(c(e$person_col, utils::head(e$base_facets, -1L), response))
    prep <- c(paste0("criteria <- ", .scriptLiteral(columns)),
      paste0("ids <- ", .scriptLiteral(ids)),
      "rows <- rep(seq_len(nrow(sheet)), each = length(criteria))",
      "ratings <- sheet[rows, ids, drop = FALSE]",
      paste0("ratings[[", .scriptLiteral(criterion), "]] <- rep(criteria, times = nrow(sheet))"),
      "values <- do.call(cbind, lapply(sheet[criteria], as_score))",
      paste0("ratings[[", score, "]] <- as.vector(t(values))"))
  } else {
    columns <- unique(c(e$person_col, e$base_facets, response, e$score_col))
    prep <- c(paste0("ratings <- sheet[", .scriptLiteral(columns), "]"),
              paste0("ratings[[", score, "]] <- as_score(ratings[[", score, "]])"))
  }
  if (length(response)) {
    column <- paste0("ratings[[", .scriptLiteral(response), "]]")
    prep <- c(prep, paste0("work_id <- trimws(as.character(", column, "))"),
      'work_id[work_id == ""] <- NA_character_', paste0(column, " <- work_id"))
  }
  anchors <- e$anchor_application$individual
  if (NROW(anchors)) {
    prep <- c(prep, "", paste0("anchors <- data.frame(Facet = ", .scriptLiteral(anchors$Facet), ","),
      paste0("  Level = ", .scriptLiteral(anchors$Level), ","),
      paste0("  Anchor = ", .scriptLiteral(anchors$Anchor), ", stringsAsFactors = FALSE)"))
  }
  args <- c(paste0("person = ", .scriptLiteral(e$person_col)), paste0("facets = ", .scriptLiteral(e$base_facets)),
    paste0("score = ", score), paste0("model = ", .scriptLiteral(model)),
    paste0("method = ", .scriptLiteral(fit$method)),
    if (NROW(anchors)) "anchors = anchors",
    if (model == "PCM") paste0("step_facet = ", .scriptLiteral(e$step_facet)),
    if (model == "GMFRM") paste0("slope_facet = ", .scriptLiteral(e$step_facet)),
    if (isTRUE(options$specifyRange)) c(paste0("rating_min = ", .scriptLiteral(options$ratingMin)),
                                         paste0("rating_max = ", .scriptLiteral(options$ratingMax))))
  explanation <- switch(model,
    RSM = .tr("Estimate the thresholds shared by all criteria."),
    PCM = .tr("Estimate separate category thresholds for each criterion."),
    GMFRM = .tr("Estimate thresholds and discrimination for each criterion. The geometric mean discrimination is one."))
  modelIds <- c(e$person_col, if (wide) utils::head(e$base_facets, -1L) else e$base_facets)
  c(.scriptStart(), paste0("for (id in ", .scriptLiteral(modelIds), ") {"),
    '  sheet[[id]][trimws(sheet[[id]]) %in% ""] <- NA_character_', "}", prep, "", paste0("# ", explanation), "fit <- mfrmr::fit_mfrm(ratings,",
    paste0("  ", paste(args, collapse = ",\n  "), ")"),
    "print(fit$readiness)", "if (isTRUE(fit$readiness$ready)) {",
    '  print(as.data.frame(fit, component = "person"))',
    '  print(as.data.frame(fit, component = "facets"))',
    "  print(fit$steps)", if (model == "GMFRM") "  print(fit$slopes)",
    '  # plot(fit, type = "wright")', '  # plot(fit, type = "category_curves")', "}",
    .ratingPanelScript(fit, options, rater, response))
}

.gStudyScript <- function(weights, options) {
  wide <- identical(options$layout, "wide")
  performance <- !wide && length(options$responseId) && nzchar(options$responseId)
  idColumns <- c(options$person, options$rater, options$task, if (performance) options$responseId)
  roles <- c("Person", "Rater", "Task", if (performance) "WorkID")
  prep <- c(paste0("criteria <- ", .scriptLiteral(as.character(weights$criterion))),
    'keys <- paste0("score", seq_along(criteria))',
    paste0("ids <- sheet[", .scriptLiteral(idColumns), "]"),
    paste0("names(ids) <- ", .scriptLiteral(roles)),
    "ids[] <- lapply(ids, function(x) {", "  x <- trimws(x)",
    '  x[x == ""] <- NA_character_', "  x", "})")
  if (wide) {
    prep <- c(prep, "scores <- ids", "scores[keys] <- lapply(sheet[criteria], as_score)")
  } else {
    prep <- c(prep, paste0("# ", .tr("Match fixed criteria within each scoring occasion before forming the composite.")),
      'identified <- complete.cases(ids[c("Person", "Rater", "Task")])',
      "ids <- ids[identified, , drop = FALSE]",
      "sheet <- sheet[identified, , drop = FALSE]",
      if (performance) "stopifnot(!anyNA(ids$WorkID))",
      "id_codes <- lapply(ids, function(x) match(x, unique(x)))",
      'occasion <- do.call(paste, c(unname(id_codes), sep = ":"))',
      "first <- !duplicated(occasion)",
      paste0("criterion <- trimws(sheet[[", .scriptLiteral(options$criterion), "]])"),
      "index <- cbind(match(occasion, occasion[first]), match(criterion, criteria))",
      "stopifnot(!anyNA(index), !anyDuplicated(as.data.frame(index)))",
      "values <- matrix(NA_real_, sum(first), length(keys), dimnames = list(NULL, keys))",
      paste0("values[index] <- as_score(sheet[[", .scriptLiteral(options$score), "]])"),
      'scores <- cbind(ids[first, c("Person", "Rater", "Task"), drop = FALSE], as.data.frame(values))')
  }
  weightValues <- if (isTRUE(options$customWeights)) .scriptLiteral(weights$weight) else
    "rep(1 / length(keys), length(keys))"
  c(.scriptStart(), prep, "", paste0("# ", .tr("Use occasions with all fixed criteria and model IDs.")),
    "complete <- scores[complete.cases(scores), , drop = FALSE]",
    paste0("weights <- setNames(", weightValues, ", keys)"),
    "g <- mfrmr::mfrm_g_study(complete,",
    '  person = "Person", facets = c("Rater", "Task"), scores = keys,',
    if (identical(options$design, "nested")) '  nesting = c(Rater = "Task"),',
    '  weights = weights, method = "urgenova",',
    "  d_study_grid = data.frame(Rater = 1L, Task = 1L))",
    "print(g$variance_components)", "print(g$g_study_summary)", '# plot(g, type = "variance")', "",
    paste0("# ", .tr("Compare G for relative standing and Phi for absolute scores in plans A and B.")),
    paste0("plans <- data.frame(Rater = ", .scriptLiteral(c(options$ratersA, options$ratersB)),
           ", Task = ", .scriptLiteral(c(options$tasksA, options$tasksB)), ")"),
    "d <- mfrmr::mfrm_d_study(g, design_grid = plans)", 'd$Plan <- c("A", "B")',
    'print(d[c("Plan", "Rater", "Task", "G", "Phi", "RelSEM", "AbsSEM")])')
}

.showModelScript <- function(report, lines) {
  code <- paste(lines, collapse = "\n")
  note <- .tr("Run this code with mfrmr 0.4.3. Select the CSV exported from the same scoring sheet, with the same filters applied.")
  report[["modelScript"]] <- .messageBox(title = .tr("R script"),
    text = paste0("# ", note, "\n", code), position = 30)
}
