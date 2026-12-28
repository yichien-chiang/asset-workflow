# ==============================================================================
# The ASSET workflow in R: training load and game-day CMJ
# ==============================================================================
# Companion script to Chiang et al., "Rethinking Statistics in Sports Medicine
# and Exercise Science: The ASSET Workflow and a Tutorial in R".
#
# Question: what is the causal effect of training load on game-day
# countermovement jump (CMJ) height?
#
# The script follows the review's 12-step checklist (Table 4); each step names
# the section of the review that explains it. Run it line by line (Ctrl + Enter
# in RStudio). The models are shipped already fitted, so each step runs in
# seconds.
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
# football_load: simulated data on 364 football players in 10 teams, one row
# per athlete. Column definitions: ?football_load
dat <- football_load
head(dat)
summary(dat)

# The outcome, the exposure and the team structure at a glance.
asset_explore(dat, outcome = "game_day_cmj", exposure = "training_load",
              cluster = "team_id")

# Rescale the variables so that each coefficient has a practical unit.
dat$team_id    <- factor(dat$team_id)                # team as a grouping factor
dat$load_100   <- dat$training_load / 100            # training load per 100 AU
dat$capacity_c <- (dat$baseline_capacity - 100) / 10 # strength per 10 kg, centred at 100 kg

# ==============================================================================
# ASSUME
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 1. Define the analysis task (Section 2.1)
# ------------------------------------------------------------------------------
# Question:  the causal effect of training load on game-day CMJ height.
# Task:      causal inference (not description or prediction).
# Exposure:  training load (AU). Outcome: game-day CMJ height (cm).
# Approach:  Bayesian, which returns a posterior distribution of the effect
#            for the decision rule in Step 11.

# ------------------------------------------------------------------------------
# STEP 2. Draw the DAG (Sections 2.2, 2.4 and 2.5)
# ------------------------------------------------------------------------------
# Each line "A ~ B + C" states that A is caused by B and C.
dag <- dagify(
  Performance ~ Load + Strength + Metabolic + Team,
  Load ~ Strength,
  Strength ~ Team,
  Metabolic ~ Load,
  Starting ~ Load + Performance,
  Stress ~ Load + Metabolic + Team, # the second outcome (stress script)
  exposure = "Load",
  outcome = "Performance",
  coords = list(
    x = c(Strength = 0.3, Load = 0.5, Metabolic = 1, Performance = 1.5,
          Starting = 1, Stress = 1.5, Team = 0.9),
    y = c(Strength = 1.3, Load = 1, Metabolic = 0.6, Performance = 1,
          Starting = 0.2, Stress = 0.6, Team = 1.5)
  )
)
asset_plot_dag(
  dag,
  roles = c(Team = "Random effect", Stress = "Secondary outcome"),
  labels = c(Metabolic = "Metabolic\nresponse")
)

# The adjustment set: the variables that block every backdoor path from load
# to CMJ, and the variables that must not be adjusted for.
asset_adjustment(dag)
# Adjust for Strength. Do not adjust for Metabolic (a mediator) or Starting
# (a collider). Team enters the model as clustering (Step 4).
# Related demonstrations (see vignette("assetflow")):
# asset_demo_adjustment() # load effect under correct and incorrect adjustment
# asset_demo_collider()   # selecting starters reverses the slope (Section 2.5)

# ==============================================================================
# STATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 3. State the estimand (Section 2.3)
# ------------------------------------------------------------------------------
# The total causal effect of a 100 AU increase in training load on game-day
# CMJ height (cm) in football players, adjusted for baseline strength and
# accounting for team. "Total" leaves the path through the metabolic response
# open.

# ==============================================================================
# SPECIFY
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 4. Model the clustering (Section 3.1)
# ------------------------------------------------------------------------------
# Athletes are nested in teams, so observations within a team are not
# independent. A random intercept for team, (1 | team_id), models this.
table(dat$team_id)
# Related demonstration:
# asset_demo_simpson() # ignoring teams reverses the sign of the slope (Section 3.1)

# ------------------------------------------------------------------------------
# STEP 5. Write the generative model (Section 3.2)
# ------------------------------------------------------------------------------
#   Y_i     ~ Normal(mu_i, sigma)                         CMJ of athlete i
#   mu_i    = alpha_team[i] + beta_X * X_i + beta_C * C_i
#   alpha_j ~ Normal(g_bar, sigma_team)                   teams j = 1, ..., 10
# X = training load (per 100 AU), C = baseline strength (per 10 kg).
cmj_formula <- bf(game_day_cmj ~ 1 + load_100 + capacity_c + (1 | team_id))

# ------------------------------------------------------------------------------
# STEP 6. Set and check the priors (Section 3.3)
# ------------------------------------------------------------------------------
# Weakly informative priors (Table 1): centred on plausible values and wide
# enough for the data to dominate. The coefficients are centred on zero, so the
# data determine their direction; the standard deviations are positive only.
cmj_priors <- c(
  prior(normal(35, 5), class = "Intercept"),            # CMJ at average load and strength; 95% within 25 to 45 cm
  prior(normal(0, 5), class = "b", coef = "load_100"),   # 95% within -10 to 10 cm per 100 AU
  prior(normal(0, 5), class = "b", coef = "capacity_c"), # 95% within -10 to 10 cm per 10 kg
  prior(exponential(0.2), class = "sd"),                 # between-team SD (cm); mean 5, 95% below 15
  prior(exponential(0.2), class = "sigma")               # residual SD (cm); mean 5, 95% below 15
)

# Prior predictive check: simulate CMJ heights from the priors alone (no data)
# and compare them with a plausible range of 0 to 80 cm.
cmj_prior <- brm(
  cmj_formula, data = dat, prior = cmj_priors, family = gaussian(),
  sample_prior = "only", chains = 2, iter = 1000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("cmj_prior") # loads the shipped fit; delete this line to refit
)
asset_prior_check(cmj_prior, plausible = c(0, 80))

# ------------------------------------------------------------------------------
# STEP 7. Plan the sample size (Section 3.4)
# ------------------------------------------------------------------------------
# For a new study: set the target precision from the smallest worthwhile
# effect, simulate datasets from the generative model across a range of sample
# sizes, and choose the size that reaches the target precision. Not applicable
# here, because the example data already exist.

# ==============================================================================
# ESTIMATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 8. Fit the model (Section 4.1)
# ------------------------------------------------------------------------------
cmj_model <- brm(
  cmj_formula, data = dat, prior = cmj_priors, family = gaussian(),
  chains = 4, cores = 4, iter = 2000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("cmj_model") # loads the shipped fit; delete this line to refit
)
summary(cmj_model)

# Convergence diagnostics, checked before any estimate is interpreted.
asset_check_fit(cmj_model)
plot(cmj_model) # trace plots: the four chains should overlap, with no trend

# ------------------------------------------------------------------------------
# STEP 9. Check the model fit (Table 4)
# ------------------------------------------------------------------------------
# Posterior predictive check: datasets simulated from the fitted model (light
# lines) should resemble the observed data (dark line).
pp_check(cmj_model, ndraws = 100)

# ------------------------------------------------------------------------------
# STEP 10. Summarise the posterior (Section 4.2)
# ------------------------------------------------------------------------------
# Posterior median, 89% highest density interval (HDI) and probability of
# direction of the load effect.
asset_summarise(cmj_model, "load_100", unit = "cm per 100 AU")
# The data were simulated with an inverted-U relationship; we fit a straight
# line for demonstration, so this estimate is an average slope over the
# observed loads.

# Sensitivity analysis (Section 4.3; Table 2): the same estimand under four
# modelling decisions, from complete pooling to the within-between (Mundlak)
# model.
asset_demo_models()

# ==============================================================================
# TRANSLATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 11. Decide with HDI + ROPE (Sections 4.4 and 4.5)
# ------------------------------------------------------------------------------
# The region of practical equivalence (ROPE) spans minus to plus the smallest
# worthwhile effect: values inside it are practically equivalent to no effect.
# Three widths show how the verdict depends on this choice. In an applied
# analysis, set one width from a field-specific smallest worthwhile effect
# (Table 3) and pre-register it.
cmj_rope <- asset_rope(cmj_model, "load_100", rope = c(1, 2, 3),
                       rope_unit = "cm", unit = "cm per 100 AU")
cmj_rope
asset_plot_rope(cmj_rope)

# ------------------------------------------------------------------------------
# STEP 12. Share the analysis (Section 5.2)
# ------------------------------------------------------------------------------
# Make the script, data and fitted models public (as this package does) and
# record the software versions.
sessionInfo()
