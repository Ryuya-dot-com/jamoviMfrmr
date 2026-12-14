generalizabilityClass <- R6::R6Class("generalizabilityClass", inherit = generalizabilityBase,
  public = list(initialize = .initializeAnalysis),
  private = list(
    .plots = NULL,
    .draw = function(image, ...) print(private$.plots[[image$name]]),
    .run = function() {
      private$.plots <- .runReport(self, generalizabilityInternal, as.list(self$options$values()))
    }
  ))
