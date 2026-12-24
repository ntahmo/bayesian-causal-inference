# Entirely fictional observations. No original study records are used.
simulate_data <- function(n, seed) {
  set.seed(seed)
  binary <- function(eta) rbinom(length(eta), 1, plogis(eta))
  yes_no <- function(eta) ifelse(binary(eta) == 1, "Yes", "No")
  region <- sample(c("Region A", "Region B", "Region C"), n, TRUE)
  program <- sample(paste("Program", LETTERS[1:4]), n, TRUE)
  wave <- sample(1:4, n, TRUE)
  national <- runif(4, .55, .85)
  regional <- matrix(runif(12, .45, .90), nrow = 3)
  b <- data.frame(id = sprintf("SIM%05d", seq_len(n)),
                  region = region, program = program,
                  age = sample(18:65, n, TRUE),
                  national_vs = national[wave],
                  regional_vs = regional[cbind(match(region, c("Region A", "Region B", "Region C")), wave)])
  b$sti <- yes_no(rep(-1.2, n))
  b$testing_frequency <- ifelse(binary(rep(.4, n)), "Repeat", "Initial")
  b$peer_education <- yes_no(rep(.2, n))
  b$counselling <- yes_no(rep(.1, n))
  b$sti_treatment <- yes_no(-1 + 1.3 * (b$sti == "Yes"))
  b$prep <- yes_no(-.9 + .7 * (b$peer_education == "Yes"))
  age <- (b$age - 35) / 10
  b$A0 <- binary(-.3 - .3 * age + .6 * (b$sti == "Yes") +
                   .4 * (b$region == "Region B") + .4 * (b$testing_frequency == "Repeat"))
  y0 <- binary(-2.2 + .5 * b$A0 + .6 * (b$sti == "Yes") - .4 * (b$prep == "Yes"))
  b$R0 <- binary(1.7 - .5 * b$A0 + .5 * (b$counselling == "Yes"))
  b$Y0 <- ifelse(b$R0 == 1, y0, NA_integer_)

  # Year 2 starts strictly among observed, event-free Year 1 participants.
  t <- b[which(b$R0 == 1 & b$Y0 == 0), c("id", "A0")]
  m <- match(t$id, b$id)
  t$sti_t1 <- yes_no(-1 + .7 * t$A0 + .5 * (b$sti[m] == "Yes"))
  t$testing_frequency_t1 <- ifelse(binary(.3 + .5 * t$A0), "Repeat", "Initial")
  t$peer_education_t1 <- yes_no(.3 + .4 * t$A0)
  t$counselling_t1 <- yes_no(.2 + .3 * t$A0)
  t$sti_treatment_t1 <- yes_no(-1 + 1.2 * (t$sti_t1 == "Yes"))
  t$prep_t1 <- yes_no(-.7 + .6 * t$A0)
  t$national_vs_t1 <- pmin(.98, b$national_vs[m] + .03)
  t$regional_vs_t1 <- pmin(.98, b$regional_vs[m] + .04)
  a1 <- binary(-.5 + 1.2 * t$A0 + .6 * (t$sti_t1 == "Yes"))
  y1 <- binary(-2.3 + .5 * a1 + .4 * t$A0 + .6 * (t$sti_t1 == "Yes") -
                 .4 * (t$prep_t1 == "Yes"))
  t$E1 <- binary(1.8 - .4 * t$A0 + .4 * (t$counselling_t1 == "Yes"))
  t$R1 <- binary(1.5 - .3 * a1 + .5 * (t$peer_education_t1 == "Yes"))
  t$A1 <- ifelse(t$E1 == 1, a1, NA_integer_)
  t$Y1 <- ifelse(t$R1 == 1, y1, NA_integer_)
  t$A0 <- NULL
  list(baseline = b, followup = t)
}
