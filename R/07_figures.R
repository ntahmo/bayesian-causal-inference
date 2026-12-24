save_figures <- function(effects, balance, scenarios, directory) {
  theme <- ggplot2::theme_minimal(base_size = 12)
  rr <- subset(effects, weight == "p99" & measure == "risk_ratio")
  rr$analysis <- paste(rr$horizon, "year /", rr$approach)
  p <- ggplot2::ggplot(rr, ggplot2::aes(x = estimate, y = analysis, colour = specification)) +
    ggplot2::geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = .5)) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lower, xmax = upper),
                           orientation = "y", width = .18,
                           position = ggplot2::position_dodge(width = .5)) +
    ggplot2::scale_x_log10() +
    ggplot2::labs(title = "Sustained virtual versus physical typology",
                  subtitle = "Synthetic demonstration only | 99th-percentile capped weights",
                  x = "Risk ratio (95% Bayesian bootstrap interval)", y = NULL, colour = "Specification") + theme
  ggplot2::ggsave(file.path(directory, "risk-ratios.png"), p, width = 9, height = 4.7, dpi = 180)

  bal <- subset(balance, horizon == 1 & specification == "core")
  p <- ggplot2::ggplot(bal, ggplot2::aes(x = abs_smd, y = covariate, colour = weight)) +
    ggplot2::geom_vline(xintercept = .1, linetype = 2, colour = "grey50") +
    ggplot2::geom_point(size = 2.5) +
    ggplot2::labs(title = "Baseline covariate balance",
                  subtitle = "Synthetic demonstration only | descriptive weighted balance",
                  x = "Absolute standardized mean difference", y = NULL, colour = "Weights") + theme
  ggplot2::ggsave(file.path(directory, "covariate-balance.png"), p, width = 8, height = 5, dpi = 180)

  p <- ggplot2::ggplot(scenarios, ggplot2::aes(x = dual_physical, y = dual_virtual, fill = adjusted_rr)) +
    ggplot2::geom_tile() +
    ggplot2::facet_wrap(~ dual_risk_ratio, labeller = ggplot2::label_both) +
    ggplot2::scale_fill_viridis_c(na.value = "grey85") +
    ggplot2::labs(title = "Sensitivity to a latent dual typology",
                  subtitle = "Synthetic scenarios only | proportional adjustment, not model refitting",
                  x = "Dual fraction among physical", y = "Dual fraction among virtual",
                  fill = "Adjusted RR") + theme
  ggplot2::ggsave(file.path(directory, "dual-typology-sensitivity.png"), p, width = 10, height = 4.5, dpi = 180)
}
