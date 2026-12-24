# Run from the repository root: source("run_analysis.R")
if (!file.exists("R/00_config.R")) stop("Set your working directory to the repository root.")
for (pkg in c("R2jags", "ggplot2")) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop("Install ", pkg, " and ensure JAGS is installed before running.")
}
source("R/00_config.R")
source("R/helpers.R")
for (script in list.files("R", pattern = "^0[1-7]_.*[.]R$", full.names = TRUE)) source(script)

dir.create("outputs", showWarnings = FALSE)
dir.create("outputs/figures", showWarnings = FALSE)
dir.create("data/synthetic", recursive = TRUE, showWarnings = FALSE)

message("Generating fictional data and constructing the risk sets.")
synthetic <- simulate_data(config$n, config$seed)
cohort <- prepare_cohort(synthetic)
write.csv(synthetic$baseline, "data/synthetic/baseline.csv", row.names = FALSE)
write.csv(synthetic$followup, "data/synthetic/followup.csv", row.names = FALSE)
write.csv(cohort$counts, "outputs/cohort_counts.csv", row.names = FALSE)

# Each specification uses the same baseline weights in both Year 2 approaches.
results <- list()
for (i in seq_along(specifications)) {
  name <- names(specifications)[i]
  spec <- specifications[[i]]
  seed <- config$seed + 100L * i
  message("Year 1: ", name)
  first <- fit_one_year(cohort, spec, config, seed)
  results[[paste(name, "one_year")]] <- list(fit = first, specification = name,
                                             horizon = 1L, approach = "baseline")
  for (j in seq_along(c("joint", "sequential"))) {
    approach <- c("joint", "sequential")[j]
    message("Year 2: ", name, " / ", approach)
    second <- fit_two_year(cohort, first, spec, approach, config, seed + 10L * j)
    results[[paste(name, approach)]] <- list(fit = second, specification = name,
                                            horizon = 2L, approach = approach)
  }
}

# Collect outputs with enough metadata to identify each analysis.
collect <- function(extract) {
  do.call(rbind, lapply(results, function(r) {
    d <- extract(r)
    if (is.null(d)) return(NULL)
    cbind(specification = r$specification, horizon = r$horizon, approach = r$approach, d)
  }))
}
effects <- collect(function(r) r$fit$effects$summary)
draws <- collect(function(r) r$fit$effects$draws)
mcmc <- collect(function(r) r$fit$diagnostics)
weights <- collect(function(r) weight_diagnostics(r$fit$periods))
balance <- collect(function(r)
  balance_diagnostics(cohort, r$fit$periods, specifications[[r$specification]]))
support <- collect(function(r) r$fit$support)

# For the dual-typology exercise, use unweighted observed risks as the
# illustrative mixture inputs and the estimated one-year core capped RR as reference.
first <- results[["core one_year"]]$fit$periods
crude <- estimate_effect(first, rep(1, nrow(first)), 1L)
reference <- subset(effects, horizon == 1 & specification == "core" &
                    weight == "p99" & measure == "risk_ratio")$estimate
scenarios <- dual_scenarios(crude[["risk_physical"]], crude[["risk_virtual"]], reference)
evalues <- sensitivity_analysis(effects)$evalues

tables <- list(effects = effects, bootstrap_draws = draws, mcmc_diagnostics = mcmc,
               weight_diagnostics = weights, covariate_balance = balance,
               exposure_history_support = support, e_values = evalues,
               dual_typology_scenarios = scenarios)
for (name in names(tables))
  write.csv(tables[[name]], file.path("outputs", paste0(name, ".csv")), row.names = FALSE)
save_figures(effects, balance, scenarios, "outputs/figures")
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
writeLines(capture.output(str(config)), "outputs/settings.txt")
message("Finished. Review diagnostics before interpreting outputs/.")
