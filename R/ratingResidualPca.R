.ratingResidualPca <- function(report, fit, grouping, displayLabels = NULL) {
  diag <- tryCatch(mfrmr::diagnose_mfrm(fit, residual_pca = grouping, pca_max_factors = 1L), error = identity)
  title <- .tr("Residual PCA: first contrast")
  if (inherits(diag, "error")) {
    report[["pcaSummary"]] <- .ratingScaleTable(title, data.frame(reason = .tr(conditionMessage(diag))),
      c(reason = .tr("Unavailable")), 15)
    return()
  }
  results <- diag$residual_pca_by_facet
  facets <- as.list(names(results))
  labels <- .ratingLabels(names(results), displayLabels)
  if (!is.null(diag$residual_pca_overall)) {
    results <- c(results, list(diag$residual_pca_overall))
    facets <- c(facets, list(NULL))
    labels <- c(labels, .tr("Joint rating contexts"))
  }
  rows <- vector("list", length(results))
  for (i in seq_along(results)) {
    x <- results[[i]]
    overlap <- if (!is.null(x$residual_matrix) && ncol(x$residual_matrix) > 1L) {
      counts <- crossprod(is.finite(as.matrix(x$residual_matrix)) * 1L)
      counts[upper.tri(counts)]
    }
    rows[[i]] <- data.frame(group = labels[i],
      eigenvalue = if (is.null(x$error)) x$pca$values[1L] else NA_real_,
      minPersons = if (length(overlap)) min(overlap) else NA_integer_,
      maxPersons = if (length(overlap)) max(overlap) else NA_integer_,
      status = if (is.null(x$error)) .tr("Available") else .trf("Withheld (%d)", i))
    if (is.null(x$error)) {
      fig <- .figure(title = .trf("Residual loadings: %s", labels[i]),
                            width = 610, height = 420, position = 15 + i)
      report[[paste0("pcaPlot", i)]] <- fig
      fig$plotObject <- plot(diag, type = "residual_pca", facet = facets[[i]], palette = "viridis") +
        ggplot2::labs(x = .tr("Loading on first residual contrast"),
                      y = if (length(facets[[i]])) labels[i])
    }
  }
  tab <- .ratingScaleTable(title, do.call(rbind, rows), c(group = .tr("Columns"),
    eigenvalue = .tr("First eigenvalue"), minPersons = .tr("Min. shared persons"),
    maxPersons = .tr("Max. shared persons"), status = .tr("Status")), 15)
  for (i in seq_along(results)) {
    reason <- results[[i]]$error
    if (!is.null(reason)) tab$addFootnote(.trf("Withheld (%1$d). %2$s", i, .tr(reason)))
  }
  tab$addFootnote(.tr("These patterns alone cannot establish a halo effect or differential facet functioning."))
  tab$addFootnote(.tr("Rows are persons. Standardized residuals are averaged within each person and level or joint context. Correlations use pairwise shared persons. Loadings are exploratory and their signs can be reversed."))
  report[["pcaSummary"]] <- tab
}
