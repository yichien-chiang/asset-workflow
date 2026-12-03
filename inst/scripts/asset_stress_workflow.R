# ==============================================================================
# The ASSET workflow in R: training load and game-day perceived stress
# ==============================================================================
# Companion script to Chiang et al., "Rethinking Statistics in Sports Medicine
# and Exercise Science: The ASSET Workflow and a Tutorial in R" (Section 4.6).
#
# Question: what is the causal effect of training load on game-day perceived
# stress?
#
# The same 12 steps as the CMJ script (asset_script("cmj")), applied to a
# second outcome. What changes is the outcome in the DAG, its scale, the priors
# and the ROPE; every other step is identical. Annotations that repeat the CMJ
# script are shortened here.
#
#   ASSUME     1 Define the analysis task    2 Draw the DAG
#   STATE      3 State the estimand
#   SPECIFY    4 Model the clustering        5 Write the generative model
#              6 Set and check the priors    7 Plan the sample size
#   ESTIMATE   8 Fit the model               9 Check the model fit
#              10 Summarise the posterior
#   TRANSLATE  11 Decide with HDI + ROPE     12 Share the analysis
# ==============================================================================

# Install once:
# install.packages("remotes")
# remotes::install_github("yichien-chiang/asset-workflow")

library(assetflow) # asset_*() helpers and the football_load data
library(brms)      # bf(), prior(), brm(), pp_check()
library(ggdag)     # dagify()

# ------------------------------------------------------------------------------
# Load and explore the data
# ------------------------------------------------------------------------------
dat <- football_load
summary(dat$arss_stress) # perceived stress, a composite score on a 0 to 6 scale
asset_explore(dat, outcome = "arss_stress", exposure = "training_load",
              cluster = "team_id")

dat$team_id    <- factor(dat$team_id)                # team as a grouping factor
dat$load_100   <- dat$training_load / 100            # training load per 100 AU
dat$capacity_c <- (dat$baseline_capacity - 100) / 10 # strength per 10 kg, centred at 100 kg

# ==============================================================================
# ASSUME
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 1. Define the analysis task (Section 2.1)
# ------------------------------------------------------------------------------
# Question:  the causal effect of training load on game-day perceived stress.
# Task:      causal inference.
# Exposure:  training load (AU). Outcome: perceived stress (0 to 6 score).
# Approach:  Bayesian.

# ------------------------------------------------------------------------------
# STEP 2. Draw the DAG (Sections 2.2, 2.4 and 2.5)
# ------------------------------------------------------------------------------
# The same causal assumptions as for CMJ; only the outcome changes.
dag <- dagify(
  Performance ~ Load + Strength + Metabolic + Team,
  Load ~ Strength,
  Strength ~ Team,
  Metabolic ~ Load,
  Starting ~ Load + Performance,
  Stress ~ Load + Metabolic + Team,
  exposure = "Load",
  outcome = "Stress", # the only change from the CMJ script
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
# Two adjustment sets are valid, { Strength } or { Team }: either blocks the
# backdoor path Load <- Strength <- Team -> Stress. As for CMJ, the model
# adjusts for strength and includes team as clustering (Step 4). Metabolic is
# a mediator and is not adjusted for.

# ==============================================================================
# STATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 3. State the estimand (Section 2.3)
# ------------------------------------------------------------------------------
# The total causal effect of a 100 AU increase in training load on game-day
# perceived stress (score units) in football players, adjusted for baseline
# strength and accounting for team.

# ==============================================================================
# SPECIFY
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 4. Model the clustering (Section 3.1)
# ------------------------------------------------------------------------------
table(dat$team_id) # athletes nested in teams: random intercept (1 | team_id)

# ------------------------------------------------------------------------------
# STEP 5. Write the generative model (Section 3.2)
# ------------------------------------------------------------------------------
#   Y_i     ~ Normal(mu_i, sigma)                         stress of athlete i
#   mu_i    = alpha_team[i] + beta_X * X_i + beta_C * C_i
#   alpha_j ~ Normal(g_bar, sigma_team)                   teams j = 1, ..., 10
stress_formula <- bf(arss_stress ~ 1 + load_100 + capacity_c + (1 | team_id))

# ------------------------------------------------------------------------------
# STEP 6. Set and check the priors (Section 3.3)
# ------------------------------------------------------------------------------
# Weakly informative priors on the scale of the 0 to 6 stress score. Plausible
# effects and standard deviations are fractions of one scale unit, so these
# priors are narrower than those for CMJ (in cm).
stress_priors <- c(
  prior(normal(2.5, 1), class = "Intercept"),              # stress at average load and strength; 95% within 0.5 to 4.5
  prior(normal(0, 0.5), class = "b", coef = "load_100"),   # 95% within -1 to 1 unit per 100 AU
  prior(normal(0, 0.5), class = "b", coef = "capacity_c"), # 95% within -1 to 1 unit per 10 kg
  prior(exponential(2), class = "sd"),                     # between-team SD (units), mean 0.5
  prior(exponential(2), class = "sigma")                   # residual SD (units), mean 0.5
)

stress_prior <- brm(
  stress_formula, data = dat, prior = stress_priors, family = gaussian(),
  sample_prior = "only", chains = 2, iter = 1000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("stress_prior") # loads the shipped fit; delete this line to refit
)
asset_prior_check(stress_prior, plausible = c(0, 6))
# A Normal model of a bounded score places some predictions beyond 0 and 6;
# the check confirms that most predictions fall within the scale.

# ------------------------------------------------------------------------------
# STEP 7. Plan the sample size (Section 3.4)
# ------------------------------------------------------------------------------
# As for CMJ: for a new study, simulate from the generative model across a
# range of sample sizes. Not applicable here.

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
  file = asset_fit("stress_model") # loads the shipped fit; delete this line to refit
)
summary(stress_model)
asset_check_fit(stress_model)
plot(stress_model)

# ------------------------------------------------------------------------------
# STEP 9. Check the model fit (Table 4)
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
# Three ROPE widths on the 0 to 6 stress scale. In an applied analysis, set one
# width from the smallest worthwhile effect for perceived stress and
# pre-register it.
stress_rope <- asset_rope(stress_model, "load_100", rope = c(0.1, 0.3, 0.5),
                          unit = "stress units per 100 AU")
stress_rope
asset_plot_rope(stress_rope)

# ------------------------------------------------------------------------------
# STEP 12. Share the analysis (Section 5.2)
# ------------------------------------------------------------------------------
sessionInfo()
