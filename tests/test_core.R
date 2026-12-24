# Lightweight tests; no JAGS sampling or plotting required.
# Run from repository root: source("tests/test_core.R")
source("R/helpers.R")
source("R/01_simulate_data.R")
source("R/02_prepare_cohort.R")
source("R/06_sensitivity_analysis.R")

# With identical paired draws, mean(product) differs from product(mean).
X <- matrix(1, nrow = 2, ncol = 1)
d <- matrix(c(-1, 1), ncol = 1)
w <- paired_weights(X, d, c(.5, .5), c(1, 1), X, d, c(.5, .5), c(1, 1))
expected <- mean((.5 / plogis(c(-1, 1)))^2)
stopifnot(isTRUE(all.equal(w$combined, rep(expected, 2))),
          all(w$combined > w$observation * w$exposure))

stopifnot(length(cap_weights(c(1, 2, 30))) == 3,
          max(cap_weights(c(1, 2, 30))) < 30)
toy <- data.frame(A = c(0, 0, 1, 1), event = c(0, 1, 1, 1))
effect <- estimate_effect(toy, c(1, 1, 1, 1), 1L)
stopifnot(effect[["risk_ratio"]] == 2,
          isTRUE(all.equal(cumulative_risk(c(.1, .2)), .28)))

set.seed(1)
m <- client_multipliers(c("a", "b", "a"))
stopifnot(m[1] == m[3], all(m > 0))

cohort <- prepare_cohort(simulate_data(1000L, 2026L))
stopifnot(all(cohort$year2$R0 == 1), all(cohort$year2$Y0 == 0),
          !anyDuplicated(cohort$year2$id))
stopifnot(e_value(1) == 1, e_value_interval(.8, 1.2) == 1)
grid <- dual_scenarios(.12, .18, 1.4)
stopifnot(all(abs(subset(grid, dual_physical == 0 & dual_virtual == 0)$adjusted_rr - 1.4) < 1e-10))
message("Core tests passed.")
