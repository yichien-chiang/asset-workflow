## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7,
                      fig.height = 4.5, dpi = 96)


## ----eval = FALSE-------------------------------------------------------------
# install.packages("remotes")
# remotes::install_github("andre-chiang-0305/asset-workflow")


## ----eval = FALSE-------------------------------------------------------------
# library(assetflow)
# asset_script("cmj") # copies asset_cmj_workflow.R into your folder and opens it


## ----message = FALSE----------------------------------------------------------
library(assetflow)
library(brms)
library(ggdag)

dat <- football_load
dat$team_id <- factor(dat$team_id) # team is a grouping, not a number
dat$load_100 <- dat$training_load / 100 # slope reads "cm per 100 AU"
dat$capacity_c <- (dat$baseline_capacity - 100) / 10 # centred, per 10 kg


## -----------------------------------------------------------------------------
dag <- dagify(
  Performance ~ Load + Strength + Metabolic + Team,
  Load ~ Strength,
  Strength ~ Team,
  Metabolic ~ Load,
  Starting ~ Load + Performance,
  exposure = "Load", outcome = "Performance"
)
asset_plot_dag(dag, roles = c(Team = "Random effect"))
asset_adjustment(dag)


## -----------------------------------------------------------------------------
cmj_formula <- bf(game_day_cmj ~ 1 + load_100 + capacity_c + (1 | team_id))
cmj_priors <- c(
  prior(normal(35, 5), class = "Intercept"),
  prior(normal(0, 5), class = "b", coef = "load_100"),
  prior(normal(0, 5), class = "b", coef = "capacity_c"),
  prior(exponential(1), class = "sd"),
  prior(exponential(1), class = "sigma")
)
cmj_prior <- brm(
  cmj_formula, data = dat, prior = cmj_priors, family = gaussian(),
  sample_prior = "only", chains = 2, iter = 1000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("cmj_prior") # loads the shipped fit; delete to refit
)
asset_prior_check(cmj_prior, plausible = c(0, 80))


## -----------------------------------------------------------------------------
cmj_model <- brm(
  cmj_formula, data = dat, prior = cmj_priors, family = gaussian(),
  chains = 4, cores = 4, iter = 2000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("cmj_model")
)
asset_check_fit(cmj_model)


## -----------------------------------------------------------------------------
pp_check(cmj_model, ndraws = 100)


## -----------------------------------------------------------------------------
asset_summarise(cmj_model, "load_100", unit = "cm per 100 AU")


## ----fig.width = 10, fig.height = 4-------------------------------------------
cmj_rope <- asset_rope(cmj_model, "load_100", rope = c(1, 2, 3),
                       rope_unit = "cm", unit = "cm per 100 AU")
cmj_rope
asset_plot_rope(cmj_rope)


## -----------------------------------------------------------------------------
asset_demo_models()

