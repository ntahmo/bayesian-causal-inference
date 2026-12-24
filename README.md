# Bayesian causal inference

**A longitudinal marginal structural model in R and JAGS**

This project demonstrates how Bayesian weighting can be used to estimate risk contrasts under sustained sexual network typologies over time. It is a synthetic-data adaptation of the methodology developed for my doctoral research, using how partners are met (physical or virtual spaces) as the time-varying exposure.

The analysis uses **entirely fictional, simulated records**. No original participant data, program identifiers, unpublished estimates or fitted study models are included.

## Approach

| Step | Method |
|---|---|
| Construct the cohort | Simulate model-ready data; define successive risk sets and observation status |
| Estimate weights | Bayesian logistic models for exposure and observation; stabilized inverse-probability weights |
| Estimate risks | One-year weighted risks and two-year pooled logistic marginal structural models |
| Quantify uncertainty | Participant-level Bayesian bootstrap, retaining repeated observations together |
| Assess robustness | Core and expanded covariate sets, joint and sequential observation models, 99th-percentile weight capping, E-values and exploratory dual-typology scenarios |

The two-year analysis compares sustained physical and virtual exposure patterns. Participants must have an observed, event-free first year to contribute to the second-year risk set. Cumulative weights account for prior exposure and observation; weight capping does not remove participants.

## Example outputs

All figures present a demonstration using simulated data.

**Risk contrasts** — one- and two-year risk ratios across model specifications and observation-weighting approaches.

![Synthetic risk ratio estimates with bootstrap intervals](figures/risk-ratios.webp)

**Covariate balance** — comparison before and after weighting, using the core baseline specification. The dashed line marks an absolute standardized mean difference of 0.10.

![Baseline covariate balance before and after weighting](figures/covariate-balance.webp)

**Sensitivity analysis** — illustrative changes to the risk ratio under scenarios that allow a dual typology.

![Sensitivity to a latent dual typology](figures/dual-typology-sensitivity.webp)

The demonstration run completed without reported warnings; all parameter summaries met the specified R-hat threshold. Baseline balance improved after weighting, with some residual marginal imbalance at Year 2. See the [example results and diagnostics](example-results/README.md) for the numerical outputs and interpretation.

## Repository

```text
R/
  00_config.R                Analysis settings
  01_simulate_data.R         Generate fictional data
  02_prepare_cohort.R        Construct risk sets
  03_one_year_model.R        Estimate baseline weights and risks
  04_two_year_model.R        Estimate longitudinal weights and risks
  05_diagnostics.R           Weight distributions and covariate balance
  06_sensitivity_analysis.R  E-values and dual-typology scenarios
  07_figures.R               Generate figures
  helpers.R                  Shared statistical functions
models/                      Bayesian logistic models in JAGS
tests/                       Core statistical checks
figures/                     Reviewed synthetic example plots
example-results/             Synthetic example tables and diagnostics
run_analysis.R               Run the complete workflow
```

## Run the analysis

Install R, [JAGS](https://mcmc-jags.sourceforge.io/) and the R packages:

```r
install.packages(c("R2jags", "ggplot2"))
```

Set your working directory to the repository root in R or RStudio, then run:

```r
source("tests/test_core.R")
source("run_analysis.R")
```

The default settings use a shorter MCMC run and 500 bootstrap draws for demonstration. For a longer run with stricter convergence checks:

```r
Sys.setenv(BMSM_PROFILE = "full")
source("run_analysis.R")
```

## Outputs

The workflow generates synthetic data, risk estimates, risk differences, risk ratios, uncertainty intervals, weight and covariate-balance diagnostics, exposure-history support, sensitivity analyses and three figures. These appear in `data/synthetic/` and `outputs/`, along with settings and R session information. Generated files are excluded from Git by default; the reviewed example snapshots are kept separately in `figures/` and `example-results/`.

Review convergence, effective sample sizes, weight distributions and exposure-history support before interpreting any estimates.

## Scope and limitations

This is a methodological demonstration, not a reproduction of the doctoral study. It starts with model-ready synthetic data and assumes administrative eligibility; the original data harmonization, eligibility adjudication and study-specific checks are not included. Simulated event rates and covariate distributions are illustrative, not calibrated to the study.

The one-year analysis implements a saturated binary-exposure outcome model through weighted group risks rather than calling the original `bayesmsm` package. The two-year analysis uses a pooled logistic outcome model with period-specific cumulative weights. Bootstrap intervals condition on posterior-mean fitted weights and do not propagate all uncertainty from the weight models. The dual-typology exercise applies a scenario-based proportional adjustment to the one-year contrast; it is not a full longitudinal misclassification analysis.

A causal interpretation would require assumptions including consistency, exchangeability, positivity and appropriate models for exposure and observation. All results in this repository are synthetic and should not be interpreted as empirical HIV risk estimates.
