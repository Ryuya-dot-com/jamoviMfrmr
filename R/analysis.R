# With no assigned variables, jmvcore 2.7.35 tries to restore the input row
# names onto a zero-row selection. Use an empty frame for that R call only.
.initializeAnalysis <- function(options, data = NULL, ...) {
  if (is.data.frame(data) && !length(options$varsRequired)) data <- data.frame()
  super$initialize(options, data, ...)
}
