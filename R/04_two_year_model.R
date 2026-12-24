fit_two_year <- function(cohort, year1, spec, approach, cfg, seed) {
  stopifnot(approach %in% c("joint", "sequential"))
  s <- cohort$year2
  complete <- which(s$O1 == 1)
  # Joint: model exposure and outcome availability together.
  # Sequential: model exposure availability, exposure, then outcome availability.
  observed <- if (approach == "joint") s$O1 else s$E1
  eligible <- which(observed == 1)
  k <- match(complete, eligible)
  stopifnot(!anyNA(k))

  XR <- design_matrix(s, c("A0", history_vars(spec$R)))
  XA <- design_matrix(s[eligible, ], c("A0", history_vars(spec$A)))
  fit <- fit_pair(XR, observed, XA, s$A1[eligible], cfg, seed,
                  paste("Year 2", approach, "exposure/observation"))

  num_R <- empirical_rate(observed, s$A0)
  num_A <- observed_probability(s$A1[eligible],
                                empirical_rate(s$A1[eligible], s$A0[eligible]))
  w <- paired_weights(XR[complete, , drop = FALSE],
                      coefficients_of(fit, "betaR", ncol(XR)), num_R[complete], observed[complete],
                      XA[k, , drop = FALSE],
                      coefficients_of(fit, "betaA", ncol(XA)), num_A[k], s$A1[complete])
  w$outcome_observation <- 1
  diagnostics <- fit$diagnostics

  if (approach == "sequential") {
    XY <- design_matrix(s[eligible, ], c("A0", "A1", history_vars(spec$R)))
    fit_Y <- fit_binary(XY, s$R1[eligible], cfg, seed + 1L, "Year 2 outcome observation")
    num_Y <- empirical_rate(s$R1[eligible], interaction(s$A0[eligible], s$A1[eligible]))
    w$outcome_observation <- single_weights(XY[k, , drop = FALSE],
      coefficients_of(fit_Y, "beta", ncol(XY)), num_Y[k], s$R1[complete])
    diagnostics <- rbind(diagnostics, fit_Y$diagnostics)
  }

  # Multiply the untrimmed baseline weight by the Year 2 increment.
  # Cap the cumulative weights separately within each period.
  baseline <- year1$periods
  index <- match(s$id[complete], baseline$id)
  stopifnot(!anyNA(index))
  cumulative <- baseline$weight_raw[index] * w$combined * w$outcome_observation
  followup <- period_data(s$id[complete], 1L, s$A1[complete], s$A0[complete],
                          s$Y1[complete], cumulative, cfg)
  d <- rbind(baseline, followup)
  support <- as.data.frame(with(followup, table(previous = A_previous, current = A)))
  if (nrow(support) != 4 || any(support$Freq == 0)) stop("Incomplete exposure history support.")
  list(periods = d, components = cbind(id = s$id[complete], w),
       diagnostics = diagnostics, support = support,
       effects = bootstrap_effects(d, 2L, cfg, seed + 2L))
}
