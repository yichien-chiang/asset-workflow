# ==============================================================================
# The ASSET workflow, step by step: training load and game-day perceived stress
# ==============================================================================
# Companion to: Rethinking Statistics in Sports Medicine and Exercise Science:
# The ASSET Workflow and a Tutorial in R (Chiang et al.), Section 4.6.
#
# Research question: how does training load causally affect game-day
# perceived stress?
#
# This script runs the same 12 steps as the CMJ script (asset_script("cmj")),
# line for line, for a second outcome. Comparing the two shows what changes
# when the outcome changes (the DAG's outcome, the priors, the ROPE) and what
# stays the same. Copy and edit it in the same way for your own outcome.
# The teaching demos are in the CMJ script only.
#
#   ASSUME     1 Define the analysis task      2 Draw the DAG
#   STATE      3 State the estimand
#   SPECIFY    4 Model the clustering          5 Write the generative model
#              6 Set and check the priors      7 Plan the sample size
#   ESTIMATE   8 Fit the model                 9 Check the model fit
#              10 Summarise the posterior
#   TRANSLATE  11 Decide with HDI + ROPE       12 Share the analysis
#
# The models are already fitted and shipped with the package, so every step
# runs in seconds. To fit a model yourself, delete its `file = ` line (this
# needs a working Stan installation; see the README).
# ==============================================================================

# Install once (uncomment the two lines below):
# install.packages("remotes")
# remotes::install_github("andre-chiang-0305/asset-workflow")

library(assetflow)
library(brms)
library(ggdag)

# ------------------------------------------------------------------------------
# STEP 0. Load the data
# ------------------------------------------------------------------------------
dat <- football_load
dat$team_id <- factor(dat$team_id) # team is a grouping, not a number
dat$load_100 <- dat$training_load / 100 # so the slope reads "per 100 AU"
dat$capacity_c <- (dat$baseline_capacity - 100) / 10 # centred, per 10 kg
head(dat)

# ==============================================================================
# ASSUME
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 1. Define the analysis task (Section 2.1)
# ------------------------------------------------------------------------------
#   Research question: how does training load affect game-day stress?
#   Task: causal inference.
#   Exposure: training load. Outcome: game-day perceived stress (0 to 6 score).
#   Approach: Bayesian.

# ------------------------------------------------------------------------------
# STEP 2. Draw the DAG (Sections 2.2, 2.4 and 2.5)
# ------------------------------------------------------------------------------
# The same scientific model as for CMJ; only the outcome changes.
dag <- dagify(
  Performance ~ Load + Strength + Metabolic + Team,
  Load ~ Strength,
  Strength ~ Team,
  Metabolic ~ Load,
  Starting ~ Load + Performance,
  Stress ~ Load + Metabolic + Team,
  exposure = "Load",
  outcome = "Stress", # <- the only change from the CMJ script
  coords = list(
    x = c(Strength = 0.3, Load = 0.5, Metabolic = 1, Performance = 1.5,
          Starting = 1, Stress = 1.5, Team = 0.9),
    y = c(Strength = 1.3, Load = 1, Metabolic = 0.6, Performance = 1,
          Starting = 0.2, Stress = 0.6, Team = 1.5)
  )
)

asset_plot_dag(
  dag,
  roles = c(Team = "Random effect"),
  labels = c(Metabolic = "Metabolic\nresponse")
)

asset_adjustment(dag)
# -> Two valid adjustment sets: { Strength } or { Team }. Either closes the
#    backdoor path Load <- Strength <- Team -> Stress. We adjust for strength,
#    as for CMJ, and keep team as clustering (Step 4). Metabolic is a mediator
#    and is not adjusted for.

# ==============================================================================
# STATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 3. State the estimand (Section 2.3)
# ------------------------------------------------------------------------------
# The total causal effect of a 100 AU increase in training load on game-day
# perceived stress (score units), for football players like these, holding
# strength fixed and accounting for team.

# ==============================================================================
# SPECIFY
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 4. Model the clustering (Section 3.1)
# ------------------------------------------------------------------------------
table(dat$team_id) # athletes nested in teams -> random intercept (1 | team_id)

# ------------------------------------------------------------------------------
# STEP 5. Write the generative model (Section 3.2)
# ------------------------------------------------------------------------------
#   Stress_i  ~ Normal(mu_i, sigma)
#   mu_i      = alpha_team[i] + b_load * load_i + b_strength * strength_i
#   alpha_j   ~ Normal(alpha_bar, sigma_team), for teams j = 1 to 10
stress_formula <- bf(arss_stress ~ 1 + load_100 + capacity_c + (1 | team_id))

# ------------------------------------------------------------------------------
# STEP 6. Set and check the priors (Section 3.3)
# ------------------------------------------------------------------------------
# Rescaled to the 0 to 6 stress score.
stress_priors <- c(
  prior(normal(2.5, 1), class = "Intercept"), # baseline stress (0 to 6)
  prior(normal(0, 1), class = "b", coef = "load_100"), # units per 100 AU
  prior(normal(0, 1), class = "b", coef = "capacity_c"), # units per 10 kg
  prior(exponential(1), class = "sd"), # between-team SD
  prior(exponential(1), class = "sigma") # residual SD
)

stress_prior <- brm(
  stress_formula, data = dat, prior = stress_priors, family = gaussian(),
  sample_prior = "only", chains = 2, iter = 1000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("stress_prior") # loads the shipped fit; delete to refit
)
asset_prior_check(stress_prior, plausible = c(0, 6))

# ------------------------------------------------------------------------------
# STEP 7. Plan the sample size (Section 3.4)
# ------------------------------------------------------------------------------
# As for CMJ: simulate from the generative model across sample sizes for a new
# study. Not run here.

# ==============================================================================
# ESTIMATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 8. Fit the model (Section 4.1)
# ------------------------------------------------------------------------------
stress_model <- brm(
  stress_formula, data = dat, prior = stress_priors, family = gaussian(),
  chains = 4, cores = 4, iter = 2000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("stress_model") # loads the shipped fit; delete to refit
)
summary(stress_model)
asset_check_fit(stress_model)
plot(stress_model)

# ------------------------------------------------------------------------------
# STEP 9. Check the model fit
# ------------------------------------------------------------------------------
pp_check(stress_model, ndraws = 100)

# ------------------------------------------------------------------------------
# STEP 10. Summarise the posterior (Section 4.2)
# ------------------------------------------------------------------------------
asset_summarise(stress_model, "load_100", unit = "stress units per 100 AU")

# ==============================================================================
# TRANSLATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 11. Decide with HDI + ROPE (Section 4.6; Fig. 11)
# ------------------------------------------------------------------------------
# ROPE widths on the stress scale.
stress_rope <- asset_rope(stress_model, "load_100", rope = c(0.1, 0.3, 0.5),
                          unit = "stress units per 100 AU")
stress_rope
asset_plot_rope(stress_rope)

# ------------------------------------------------------------------------------
# STEP 12. Share the analysis (Section 5.2)
# ------------------------------------------------------------------------------
sessionInfo()
