fit_one_year <- function(cohort, spec, cfg, seed) {
  b <- cohort$baseline
  observed <- which(b$R0 == 1)
  XA <- design_matrix(b, spec$A)
  XR <- design_matrix(b, c("A0", spec$R))

  # Fit exposure and observation models to all baseline participants.
  fit <- fit_pair(XR, b$R0, XA, b$A0, cfg, seed, "Year 1 exposure/observation")
  num_A <- observed_probability(b$A0, empirical_rate(b$A0))
  num_R <- empirical_rate(b$R0, b$A0)

  # Only observed outcomes enter the outcome model.
  w <- paired_weights(XR[observed, , drop = FALSE],
                      coefficients_of(fit, "betaR", ncol(XR)), num_R[observed], b$R0[observed],
                      XA[observed, , drop = FALSE],
                      coefficients_of(fit, "betaA", ncol(XA)), num_A[observed], b$A0[observed])
  d <- period_data(b$id[observed], 0L, b$A0[observed], 0L,
                   b$Y0[observed], w$combined, cfg)
  list(periods = d, components = cbind(id = b$id[observed], w),
       diagnostics = fit$diagnostics,
       effects = bootstrap_effects(d, 1L, cfg, seed + 1L))
}
