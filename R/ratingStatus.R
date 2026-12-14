.ratingStatus <- function(codes) {
  # Contrasts may carry several readiness reasons separated by a slash.
  describe <- function(code) {
    if (startsWith(code, "population_boundary_review:")) code <- "population_boundary_review"
    switch(code,
      provided = .tr("Estimate available"),
      inference_not_ready = .tr("Inference withheld"),
      cross_subset_link_unverified = .tr("A difference across disconnected groups cannot be estimated"),
      fixed_by_design = .tr("Fixed by design"),
      covariance_unavailable = .tr("The covariance could not be estimated"),
      nonpositive_or_unavailable_variance = .tr("The variance is nonpositive or unavailable"),
      conditional_normal_ability_interval = .tr("Conditional normal interval for the person measure"),
      unidentified_contrast = .tr("The assignments do not identify this contrast"),
      no_finite_contrast_mle = .tr("This contrast has no finite joint maximum likelihood estimate"),
      boundary_check_unavailable = .tr("The likelihood boundary could not be checked for this contrast"),
      contrast_invariant_covariance_unverified = .tr("The contrast is invariant but its covariance at the likelihood boundary is unverified"),
      conditional_normal_posterior_approximation = .tr("Conditional posterior interval (normal approximation)"),
      unavailable = .tr("Unavailable"),
      available = .tr("Available"),
      not_computed = .tr("Not calculated"),
      partially_available = .tr("Some pairs could be evaluated"),
      no_usable_model_pairs = .tr("No pairs had usable model probabilities"),
      refit_error = .tr("Refitting failed"),
      solver_error = .tr("The numerical solver failed"),
      quadrature_sensitivity_not_stable = .tr("Estimates changed with numerical integration accuracy"),
      repeated_rating_cells_require_review = .tr("Check repeated ratings of the same unit"),
      unmatched_anchor = .tr("An anchor level was absent from the data"),
      nonunit_observation_weights_inference_unvalidated = .tr("Inference is unverified for unequal observation weights"),
      population_assumption_linked = .tr("The comparison depends on the common person population assumption"),
      conditional_location_rank_deficient = .tr("The assignments do not identify all conditional locations"),
      optimizer_not_converged = .tr("The optimizer did not converge"),
      disconnected_design = .tr("The rating design contains disconnected groups"),
      factor_score_input = .tr("Check that ratings are numeric rubric scores"),
      population_location_rank_deficient = .tr("The model does not identify all population and facet locations"),
      structural_information_unavailable = .tr("The information matrix cannot support standard errors"),
      scale_weakly_identified = .tr("The scale is weakly identified"),
      nonfinite_calibration = .tr("Calibration returned a nonfinite value"),
      structural_likelihood_boundary = .tr("The likelihood reaches its optimum at a boundary"),
      structural_nonidentification = .tr("Some model parameters are unidentified"),
      structural_boundary_not_checked = .tr("The likelihood boundary could not be checked"),
      unobserved_step_category = .tr("Unobserved categories prevent estimation of all thresholds"),
      population_boundary_review = .tr("The population estimate requires a boundary check"),
      .tr("The engine could not verify this result"))
  }
  vapply(strsplit(as.character(codes), "/", fixed = TRUE), function(parts)
    paste(vapply(parts, describe, character(1)), collapse = "; "), character(1), USE.NAMES = FALSE)
}
