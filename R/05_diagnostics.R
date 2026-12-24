weight_diagnostics <- function(d) {
  do.call(rbind, lapply(sort(unique(d$period)), function(t) {
    do.call(rbind, lapply(c("raw", "p99"), function(mode) {
      w <- d[[paste0("weight_", mode)]][d$period == t]
      data.frame(period = t, weight = mode, n = length(w),
                 minimum = min(w), median = median(w),
                 p99 = as.numeric(quantile(w, .99)), maximum = max(w),
                 effective_n = sum(w)^2 / sum(w^2))
    }))
  }))
}

# SMDs use the unweighted pooled SD as a common denominator.
smd <- function(x, a, w) {
  if (!all(0:1 %in% a)) return(NA_real_)
  sd_pool <- sqrt((var(x[a == 0]) + var(x[a == 1])) / 2)
  if (!is.finite(sd_pool) || sd_pool == 0) return(NA_real_)
  abs(weighted.mean(x[a == 1], w[a == 1]) -
        weighted.mean(x[a == 0], w[a == 0])) / sd_pool
}

balance_diagnostics <- function(cohort, d, spec) {
  do.call(rbind, lapply(sort(unique(d$period)), function(t) {
    rows <- d[d$period == t, ]
    source <- if (t == 0) cohort$baseline else cohort$year2
    vars <- union(spec$A, spec$R)
    if (t == 1) vars <- c("A0", history_vars(vars))
    X <- design_matrix(source[match(rows$id, source$id), ], vars)
    X <- X[, colnames(X) != "(Intercept)", drop = FALSE]
    do.call(rbind, lapply(c("unweighted", "raw", "p99"), function(mode) {
      w <- if (mode == "unweighted") rep(1, nrow(rows)) else rows[[paste0("weight_", mode)]]
      data.frame(period = t, weight = mode, covariate = colnames(X),
                 abs_smd = apply(X, 2, smd, a = rows$A, w = w))
    }))
  }))
}
