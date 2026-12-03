# ==============================================================================
# The ASSET workflow, step by step: training load and game-day CMJ
# ==============================================================================
# Companion to: Rethinking Statistics in Sports Medicine and Exercise Science:
# The ASSET Workflow and a Tutorial in R (Chiang et al.).
#
# Research question: how does training load causally affect game-day
# neuromuscular performance (countermovement jump, CMJ, height)?
#
# This script follows the 12 steps of the review's checklist (Table 4). Each
# step starts with a banner naming the step and the section of the review that
# explains it. Run it line by line (Ctrl + Enter in RStudio) next to the paper.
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
#
# Functions starting with asset_ come from the assetflow package; brm(), prior()
# and pp_check() come from brms; dagify() comes from ggdag.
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
# football_load is a simulated dataset of 364 football players in 10 teams;
# see ?football_load for what each column means.
dat <- football_load
dat$team_id <- factor(dat$team_id) # team is a grouping, not a number
dat$load_100 <- dat$training_load / 100 # so the slope reads "cm per 100 AU"
dat$capacity_c <- (dat$baseline_capacity - 100) / 10 # centred, per 10 kg
head(dat)

# ==============================================================================
# ASSUME
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 1. Define the analysis task (Section 2.1)
# ------------------------------------------------------------------------------
# Write down, before touching the data:
#   Research question: how does training load affect game-day CMJ?
#   Task: causal inference (not description, not prediction).
#   Exposure: training load. Outcome: game-day CMJ height (cm).
#   Approach: Bayesian, so the result is a probability distribution for the
#   effect, which supports a practical decision (Step 11).

# ------------------------------------------------------------------------------
# STEP 2. Draw the DAG (Sections 2.2, 2.4 and 2.5; Fig. 5)
# ------------------------------------------------------------------------------
# Each line "A ~ B + C" reads "A is caused by B and C".
dag <- dagify(
  Performance ~ Load + Strength + Metabolic + Team,
  Load ~ Strength,
  Strength ~ Team, # better-resourced teams have stronger athletes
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

# Plot it, with each variable coloured by its causal role.
asset_plot_dag(
  dag,
  roles = c(Team = "Random effect", Stress = "Secondary outcome"),
  labels = c(Metabolic = "Metabolic\nresponse")
)

# Read off what to adjust for, and what NOT to adjust for.
asset_adjustment(dag)
# -> Adjust for { Strength }. Do not adjust for Metabolic (a mediator) or
#    Starting (a collider). Team enters the model as clustering (Step 4).

# Demo (Section 2.5, Fig. 6): what goes wrong if you ignore this advice.
asset_demo_adjustment()
asset_demo_collider()

# ==============================================================================
# STATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 3. State the estimand (Section 2.3)
# ------------------------------------------------------------------------------
# The total causal effect of a 100 AU increase in training load on game-day
# CMJ height (cm), for football players like these, holding strength fixed and
# accounting for team. "Total" means we keep the path through the metabolic
# response open (we do not adjust for lactate).

# ==============================================================================
# SPECIFY
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 4. Model the clustering (Section 3.1)
# ------------------------------------------------------------------------------
# Athletes are nested in 10 teams, so athletes of the same team are not
# independent. A random intercept for team, (1 | team_id), accounts for this.
table(dat$team_id)

# Demo (Fig. 7): ignoring teams reverses the sign of the effect.
asset_demo_simpson()

# ------------------------------------------------------------------------------
# STEP 5. Write the generative model (Section 3.2; Fig. 8)
# ------------------------------------------------------------------------------
# In mathematical notation:
#   CMJ_i     ~ Normal(mu_i, sigma)
#   mu_i      = alpha_team[i] + b_load * load_i + b_strength * strength_i
#   alpha_j   ~ Normal(alpha_bar, sigma_team), for teams j = 1 to 10
#
# The same model as a brms formula:
cmj_formula <- bf(game_day_cmj ~ 1 + load_100 + capacity_c + (1 | team_id))
#   1            the baseline (intercept)
#   load_100     the exposure, training load (per 100 AU)
#   capacity_c   the adjustment set from the DAG, strength (per 10 kg)
#   (1|team_id)  a separate baseline for each team (the clustering)
#
# For readers who use the rethinking package, the same model in ulam() style:
#   alist(
#     cmj ~ dnorm(mu, sigma),
#     mu <- a[team] + b_load * load_100 + b_strength * capacity_c,
#     a[team] ~ dnorm(a_bar, sigma_team),
#     a_bar ~ dnorm(35, 5), sigma_team ~ dexp(1),
#     b_load ~ dnorm(0, 5), b_strength ~ dnorm(0, 5), sigma ~ dexp(1)
#   )

# ------------------------------------------------------------------------------
# STEP 6. Set and check the priors (Section 3.3)
# ------------------------------------------------------------------------------
# One prior per parameter. Centres are physiological (a typical CMJ is about
# 35 cm); the slopes allow modest effects in either direction.
cmj_priors <- c(
  prior(normal(35, 5), class = "Intercept"), # baseline CMJ (cm)
  prior(normal(0, 5), class = "b", coef = "load_100"), # cm per 100 AU
  prior(normal(0, 5), class = "b", coef = "capacity_c"), # cm per 10 kg
  prior(exponential(1), class = "sd"), # between-team SD
  prior(exponential(1), class = "sigma") # residual SD
)

# Demo: the regression lines these priors imply, simulated by hand.
asset_demo_prior_lines()

# Prior predictive check: fit the model to the priors only (no data used) and
# see whether the CMJ values it predicts are plausible (0 to 80 cm).
cmj_prior <- brm(
  cmj_formula, data = dat, prior = cmj_priors, family = gaussian(),
  sample_prior = "only", chains = 2, iter = 1000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("cmj_prior") # loads the shipped fit; delete to refit
)
asset_prior_check(cmj_prior, plausible = c(0, 80))

# ------------------------------------------------------------------------------
# STEP 7. Plan the sample size (Section 3.4; Fig. 9)
# ------------------------------------------------------------------------------
# For a new study, simulate datasets from the generative model across a range
# of sample sizes and choose the size that estimates the effect with the
# target precision (set from the smallest worthwhile effect). Not run here:
# this dataset is a teaching example.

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
  file = asset_fit("cmj_model") # loads the shipped fit; delete to refit
)
summary(cmj_model)

# Check convergence before interpreting anything.
asset_check_fit(cmj_model)
plot(cmj_model) # trace plots: the chains should overlap like "hairy caterpillars"

# ------------------------------------------------------------------------------
# STEP 9. Check the model fit
# ------------------------------------------------------------------------------
# Posterior predictive check: do data simulated from the fitted model look
# like the observed data (dark line)?
pp_check(cmj_model, ndraws = 100)

# ------------------------------------------------------------------------------
# STEP 10. Summarise the posterior (Section 4.2)
# ------------------------------------------------------------------------------
asset_summarise(cmj_model, "load_100", unit = "cm per 100 AU")
# (The data were simulated with a true effect of about -1.85 cm per 100 AU.)

# Demo (Section 4.3, Table 2): how modelling decisions change the estimate.
asset_demo_models()

# ==============================================================================
# TRANSLATE
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 11. Decide with HDI + ROPE (Sections 4.4 and 4.5; Fig. 10)
# ------------------------------------------------------------------------------
# The ROPE is the range of effects too small to matter in practice. Here we
# try three widths to show that the verdict depends on this choice, which is
# why the ROPE must be justified (Table 3) and pre-registered.
cmj_rope <- asset_rope(cmj_model, "load_100", rope = c(1, 2, 3),
                       rope_unit = "cm", unit = "cm per 100 AU")
cmj_rope
asset_plot_rope(cmj_rope)

# ------------------------------------------------------------------------------
# STEP 12. Share the analysis (Section 5.2)
# ------------------------------------------------------------------------------
# Make the script, data and fitted models public (as this package does), and
# record the software versions used:
sessionInfo()
