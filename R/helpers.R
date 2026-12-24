# Shared helpers: design matrices, Bayesian weights and outcome estimates.
design_matrix <- function(data, vars) {
  x <- data[unique(vars)]
  for (v in names(x)) {
    if (is.numeric(x[[v]])) {
      missing <- is.na(x[[v]])
      if (all(missing)) stop("All values missing: ", v)
      x[[v]][missing] <- median(x[[v]], na.rm = TRUE)
      if (any(missing)) x[[paste0(v, "_missing")]] <- as.integer(missing)
      if (v == "age") x[[v]] <- (x[[v]] - mean(x[[v]])) / 5
    } else {
      x[[v]] <- as.character(x[[v]])
      x[[v]][is.na(x[[v]])] <- "Missing"
      levels_v <- sort(unique(x[[v]]))
      if (length(levels_v) == 1L) levels_v <- c(levels_v, "Unused")
      x[[v]] <- factor(x[[v]], levels = levels_v)
    }
  }
  X <- model.matrix(~ ., x)
  stopifnot(nrow(X) == nrow(data), all(is.finite(X)))
  X
}

# Stabilization numerators must be estimated in the correct risk set.
empirical_rate <- function(y, group = rep("all", length(y))) {
  stopifnot(length(y) == length(group), all(y %in% 0:1), !anyNA(group))
  as.numeric(ave(y, group, FUN = mean))
}
observed_probability <- function(y, p) ifelse(y == 1, p, 1 - p)

fit_jags <- function(data, file, parameters, cfg, seed, label) {
  set.seed(seed)
  fit <- R2jags::jags(data = data, model.file = file,
                     parameters.to.save = parameters,
                     n.chains = cfg$chains, n.iter = cfg$iterations,
                     n.burnin = cfg$burn, n.thin = cfg$thin,
                     DIC = FALSE, jags.seed = seed)
  diagnostics <- as.data.frame(fit$BUGSoutput$summary)
  diagnostics$term <- rownames(diagnostics)
  diagnostics$model <- label
  diagnostics$pass <- is.finite(diagnostics$Rhat) & diagnostics$Rhat <= 1.01
  if (!all(diagnostics$pass)) {
    msg <- paste("Review MCMC convergence:", label)
    if (cfg$strict) stop(msg) else warning(msg, call. = FALSE)
  }
  list(draws = fit$BUGSoutput$sims.matrix, diagnostics = diagnostics)
}

fit_pair <- function(XR, R, XA, A, cfg, seed, label) {
  fit_jags(list(XR = XR, R = R, nR = nrow(XR), pRcols = ncol(XR),
                XA = XA, A = A, nA = nrow(XA), pAcols = ncol(XA)),
           "models/paired_logistic.jags", c("betaR", "betaA"), cfg, seed, label)
}
fit_binary <- function(X, y, cfg, seed, label) {
  fit_jags(list(X = X, y = y, n = nrow(X), pcols = ncol(X)),
           "models/binary_logistic.jags", "beta", cfg, seed, label)
}
coefficients_of <- function(fit, name, p) {
  fit$draws[, paste0(name, "[", seq_len(p), "]"), drop = FALSE]
}

# Evaluate observed-response probabilities for a block of paired posterior draws.
ratio_block <- function(X, draws, numerator, observed) {
  eta <- X %*% t(draws)
  p <- plogis(eta * ifelse(observed == 1, 1, -1))
  if (any(!is.finite(p) | p < 1e-10) || any(numerator <= 0))
    stop("Near-zero probability: inspect positivity before estimating weights.")
  sweep(1 / p, 1, numerator, "*")
}

paired_weights <- function(XR, dR, nR, yR, XA, dA, nA, yA) {
  stopifnot(nrow(XR) == nrow(XA), nrow(dR) == nrow(dA))
  sum_R <- sum_A <- sum_product <- numeric(nrow(XR))
  # Average the PRODUCT within draws, not the product of separate averages.
  for (start in seq(1, nrow(dR), by = 100L)) {
    k <- start:min(start + 99L, nrow(dR))
    wR <- ratio_block(XR, dR[k, , drop = FALSE], nR, yR)
    wA <- ratio_block(XA, dA[k, , drop = FALSE], nA, yA)
    sum_R <- sum_R + rowSums(wR)
    sum_A <- sum_A + rowSums(wA)
    sum_product <- sum_product + rowSums(wR * wA)
  }
  data.frame(observation = sum_R / nrow(dR), exposure = sum_A / nrow(dR),
             combined = sum_product / nrow(dR))
}

single_weights <- function(X, draws, numerator, observed) {
  total <- numeric(nrow(X))
  for (start in seq(1, nrow(draws), by = 100L)) {
    k <- start:min(start + 99L, nrow(draws))
    total <- total + rowSums(ratio_block(X, draws[k, , drop = FALSE], numerator, observed))
  }
  total / nrow(draws)
}

cap_weights <- function(w, q = .99) {
  stopifnot(all(is.finite(w) & w > 0))
  pmin(w, as.numeric(quantile(w, q)))
}

effect_measures <- function(risk0, risk1) {
  stopifnot(is.finite(risk0), is.finite(risk1), risk0 > 0, risk1 > 0,
            risk0 <= 1, risk1 <= 1)
  c(risk_physical = risk0, risk_virtual = risk1,
    risk_difference = risk1 - risk0, risk_ratio = risk1 / risk0)
}
cumulative_risk <- function(hazards) -expm1(sum(log1p(-hazards)))

estimate_effect <- function(d, w, horizon) {
  if (horizon == 1L) {
    # A saturated binary-exposure model is simply two weighted group risks.
    return(effect_measures(weighted.mean(d$event[d$A == 0], w[d$A == 0]),
                           weighted.mean(d$event[d$A == 1], w[d$A == 1])))
  }
  # Pooled discrete-time outcome model; A_previous is zero in period 0.
  model <- glm(event ~ period + A + period:A_previous, data = d,
               weights = w / mean(w), family = quasibinomial())
  if (!model$converged || model$rank < length(coef(model)) || any(!is.finite(coef(model))))
    stop("Pooled outcome model did not converge or lacks support.")
  risk <- function(a) {
    new <- data.frame(period = 0:1, A = rep(a, 2), A_previous = c(0, a))
    cumulative_risk(predict(model, newdata = new, type = "response"))
  }
  effect_measures(risk(0), risk(1))
}

client_multipliers <- function(ids) {
  unique_ids <- unique(ids)
  rexp(length(unique_ids))[match(ids, unique_ids)]
}

bootstrap_effects <- function(d, horizon, cfg, seed) {
  set.seed(seed)
  modes <- c("raw", "p99")
  points <- lapply(modes, function(mode) estimate_effect(d, d[[paste0("weight_", mode)]], horizon))
  draws <- lapply(points, function(p) matrix(NA_real_, cfg$bootstrap, length(p),
                                              dimnames = list(NULL, names(p))))
  # One multiplier per participant; reused across periods and weight modes.
  for (i in seq_len(cfg$bootstrap)) {
    multiplier <- client_multipliers(d$id)
    for (j in seq_along(modes)) {
      draws[[j]][i, ] <- estimate_effect(d, d[[paste0("weight_", modes[j])]] * multiplier, horizon)
    }
  }
  summaries <- lapply(seq_along(modes), function(j) {
    data.frame(weight = modes[j], measure = names(points[[j]]),
               estimate = as.numeric(points[[j]]),
               lower = apply(draws[[j]], 2, quantile, .025),
               upper = apply(draws[[j]], 2, quantile, .975), row.names = NULL)
  })
  samples <- lapply(seq_along(modes), function(j)
    data.frame(weight = modes[j], draw = seq_len(cfg$bootstrap), draws[[j]]))
  list(summary = do.call(rbind, summaries), draws = do.call(rbind, samples))
}

period_data <- function(id, period, A, previous, event, raw, cfg) {
  data.frame(id = id, period = period, A = A, A_previous = previous,
             event = event, weight_raw = raw, weight_p99 = cap_weights(raw, cfg$cap))
}
