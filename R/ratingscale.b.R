.ratingSaveScores <- function(dataset, options, persons = NULL) {
  if (!options$saveScores) return()
  rowIndex <- if (!is.null(persons))
    match(trimws(as.character(dataset[[options$person]])), persons$Person)
  fields <- c(measure = if (options$estimationMethod == "JML") "Estimate" else "EAP",
              fair = "FairM")
  for (key in names(fields)) {
    output <- options[[key]]
    if (!output$enabled) next
    scores <- if (is.null(persons)) rep(NA_real_, nrow(dataset)) else persons[[fields[[key]]]][rowIndex]
    output$setRowNums(rownames(dataset))
    output$setValues(scores)
  }
}

ratingScaleClass <- R6::R6Class("ratingScaleClass", inherit = ratingScaleBase,
  public = list(initialize = .initializeAnalysis),
  private = list(
    .plots = NULL,
    .draw = function(image, ...) print(private$.plots[[image$name]]),
    .run = function() {
      o <- as.list(self$options$values())
      if (o$layout == "long" && length(o$criterion)) {
        o$facets <- c(o$facets, o$criterion)
      }
      for (key in c("panelA", "panelB"))
        o[[key]] <- trimws(strsplit(o[[key]], ",", fixed = TRUE)[[1L]])
      o$measure <- self$results$measure
      o$fair <- self$results$fair
      o$saveScores <- o$measure$enabled || o$fair$enabled
      private$.plots <- .runReport(self, ratingScaleInternal, o)
    }
  ))
