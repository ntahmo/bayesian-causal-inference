# Change settings here; the remaining scripts need no editing.
profile <- Sys.getenv("BMSM_PROFILE", "demo")
stopifnot(profile %in% c("demo", "full"))
config <- list(
  seed = 2026L, n = 1200L,
  chains = 4L, iterations = if (profile == "full") 75000L else 8000L,
  burn = if (profile == "full") 25000L else 3000L,
  thin = if (profile == "full") 10L else 5L,
  bootstrap = if (profile == "full") 4000L else 500L,
  cap = 0.99, strict = profile == "full"
)

# Contextual variables enter exposure models; PrEP enters observation models.
core <- list(A = c("age", "sti", "region", "program", "national_vs", "regional_vs"),
             R = c("age", "sti", "region", "program"))
extra <- c("testing_frequency", "peer_education", "counselling", "sti_treatment")
specifications <- list(
  core = core,
  expanded = list(A = c(core$A, extra), R = c(core$R, extra, "prep"))
)
