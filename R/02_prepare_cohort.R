prepare_cohort <- function(data) {
  b <- data$baseline
  t <- data$followup
  stopifnot(!anyDuplicated(b$id), !anyDuplicated(t$id),
            all(b$A0 %in% 0:1), all(b$R0 %in% 0:1),
            all(t$E1 %in% 0:1), all(t$R1 %in% 0:1),
            all(is.na(b$Y0) == (b$R0 == 0)),
            all(is.na(t$A1) == (t$E1 == 0)),
            all(is.na(t$Y1) == (t$R1 == 0)),
            all(na.omit(b$Y0) %in% 0:1), all(na.omit(t$Y1) %in% 0:1),
            all(na.omit(t$A1) %in% 0:1))
  eligible <- b$id[which(b$R0 == 1 & b$Y0 == 0)]
  stopifnot(setequal(t$id, eligible))
  # Align by ID, never by row order.
  s <- cbind(b[match(t$id, b$id), ], t[setdiff(names(t), "id")])
  s$O1 <- as.integer(s$E1 == 1 & s$R1 == 1)
  counts <- data.frame(
    stage = c("Baseline", "Year 1 outcome observed", "Year 2 risk set",
              "Year 2 exposure observed", "Year 2 exposure and outcome observed"),
    n = c(nrow(b), sum(b$R0), nrow(s), sum(s$E1), sum(s$O1))
  )
  list(baseline = b, year2 = s, counts = counts)
}

history_vars <- function(vars) {
  # Include baseline and genuinely prior updated information.
  updated <- setdiff(vars, c("age", "region", "program"))
  c(vars, paste0(updated, "_t1"))
}
