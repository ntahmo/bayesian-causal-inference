# E-values describe the strength of unmeasured confounding on the RR scale.
e_value <- function(rr) {
  stopifnot(all(rr > 0 & is.finite(rr)))
  rr <- pmax(rr, 1 / rr)
  rr + sqrt(rr * (rr - 1))
}
e_value_interval <- function(lower, upper) {
  if (lower <= 1 && upper >= 1) return(1)
  e_value(if (lower > 1) lower else upper)
}

# Explore how a latent dual typology might alter a descriptive risk contrast.
# This is a scenario-based proportional adjustment, not a refitted causal model.
dual_scenarios <- function(risk0, risk1, rr) {
  grid <- expand.grid(dual_physical = seq(0, .4, .1),
                      dual_virtual = seq(0, .4, .1),
                      dual_risk_ratio = c(.75, 1.5, 2))
  exclusive0 <- risk0 / (1 - grid$dual_physical + grid$dual_physical * grid$dual_risk_ratio)
  dual <- grid$dual_risk_ratio * exclusive0
  exclusive1 <- (risk1 - grid$dual_virtual * dual) / (1 - grid$dual_virtual)
  grid$valid <- exclusive0 > 0 & exclusive0 <= 1 & exclusive1 > 0 & exclusive1 <= 1 &
    dual >= 0 & dual <= 1
  grid$adjusted_rr <- ifelse(grid$valid,
                            rr * (exclusive1 / exclusive0) / (risk1 / risk0), NA_real_)
  grid
}

sensitivity_analysis <- function(results) {
  rr <- subset(results, measure == "risk_ratio")
  evalues <- transform(rr, point_e_value = e_value(estimate),
                       interval_e_value = mapply(e_value_interval, lower, upper))
  list(evalues = evalues)
}
