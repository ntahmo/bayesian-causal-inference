# Example results

These files are snapshots from the default synthetic demonstration run. They contain no study records or empirical HIV risk estimates. Regenerate all outputs, including the participant-level bootstrap draws and full R session information, by running `source("run_analysis.R")` from the repository root.

| File | Contents |
| --- | --- |
| `cohort_counts.csv` | Synthetic risk-set sizes |
| `effects.csv` | Risk, risk difference and risk ratio estimates with conditional bootstrap intervals |
| `weight_diagnostics.csv` | Weight ranges and weighted effective sample sizes |
| `covariate_balance.csv` | Descriptive absolute standardized mean differences |
| `mcmc_diagnostics.csv` | Posterior summaries, R-hat and effective sample sizes |
| `exposure_history_support.csv` | Counts for the four Year 2 exposure histories |
| `e_values.csv` | E-values for risk ratios and interval limits |
| `dual_typology_scenarios.csv` | Exploratory proportional-adjustment scenarios |
| `settings.txt` and `run_environment.txt` | Run settings and selected software versions |

The demonstration completed without reported warnings. All 211 reported MCMC parameter summaries satisfied the R-hat criterion (≤ 1.01); the minimum reported MCMC effective sample size was 940. All four exposure histories were represented and all 6,000 bootstrap draws were present. Weighted baseline absolute standardized mean differences were below 0.10. The Year 2 marginal comparisons retain some imbalance, especially in prior exposure and PrEP. Stabilizing numerators condition on prior exposure, and PrEP is included in the expanded observation models rather than the exposure models; marginal balance alone is therefore not a definitive check of longitudinal weighting. These diagnostics do not establish causal identification or empirical validity.
