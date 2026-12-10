## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7,
                      fig.height = 4.5, dpi = 96)


## ----echo = FALSE, out.width = "85%", fig.align = "center", fig.cap = "Figure 1. The ASSET workflow (Fig. 4 of the review)."----
knitr::include_graphics("asset-workflow.png")


## ----eval = FALSE-------------------------------------------------------------
# install.packages("remotes")
# remotes::install_github("yichien-chiang/asset-workflow")


## ----eval = FALSE-------------------------------------------------------------
# library(assetflow)
# asset_script("cmj")    # game-day countermovement jump (Sections 2 to 4)
# asset_script("stress") # game-day perceived stress (Section 4.6)


## ----message = FALSE----------------------------------------------------------
library(assetflow)
library(brms)
library(ggdag)

dat <- football_load
head(dat)


## ----fig.height = 6-----------------------------------------------------------
asset_explore(dat, outcome = "game_day_cmj", exposure = "training_load",
              cluster = "team_id")


## -----------------------------------------------------------------------------
dat$team_id    <- factor(dat$team_id)     # team as a grouping factor
dat$load_100   <- dat$training_load / 100 # training load per 100 AU
# baseline strength per 10 kg, centred at 100 kg
dat$capacity_c <- (dat$baseline_capacity - 100) / 10


## -----------------------------------------------------------------------------
dag <- dagify(
  Performance ~ Load + Strength + Metabolic + Team,
  Load ~ Strength,
  Strength ~ Team,
  Metabolic ~ Load,
  Starting ~ Load + Performance,
  exposure = "Load", outcome = "Performance",
  coords = list(
    x = c(Strength = 0.3, Load = 0.5, Metabolic = 1, Performance = 1.5,
          Starting = 1, Team = 0.9),
    y = c(Strength = 1.3, Load = 1, Metabolic = 0.6, Performance = 1,
          Starting = 0.2, Team = 1.5)
  )
)
asset_plot_dag(dag, roles = c(Team = "Random effect"),
               labels = c(Metabolic = "Metabolic\nresponse"))
asset_adjustment(dag)


## -----------------------------------------------------------------------------
cmj_formula <- bf(game_day_cmj ~ 1 + load_100 + capacity_c + (1 | team_id))


## -----------------------------------------------------------------------------
cmj_priors <- c(
  prior(normal(35, 5), class = "Intercept"),
  prior(normal(0, 5), class = "b", coef = "load_100"),
  prior(normal(0, 5), class = "b", coef = "capacity_c"),
  prior(exponential(0.2), class = "sd"),
  prior(exponential(0.2), class = "sigma")
)
cmj_prior <- brm(
  cmj_formula, data = dat, prior = cmj_priors, family = gaussian(),
  sample_prior = "only", chains = 2, iter = 1000, seed = 2026,
  backend = "rstan", refresh = 0,
  file = asset_fit("cmj_prior") # loads the shipped fit; delete this line to refit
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


## -----------------------------------------------------------------------------
asset_demo_models()


## ----fig.width = 10, fig.height = 4-------------------------------------------
cmj_rope <- asset_rope(cmj_model, "load_100", rope = c(1, 2, 3),
                       rope_unit = "cm", unit = "cm per 100 AU")
cmj_rope
asset_plot_rope(cmj_rope)


## -----------------------------------------------------------------------------
stress_formula <- bf(arss_stress ~ 1 + load_100 + capacity_c + (1 | team_id))
stress_priors <- c(
  prior(normal(2.5, 1), class = "Intercept"),
  prior(normal(0, 0.5), class = "b", coef = "load_100"),
  prior(normal(0, 0.5), class = "b", coef = "capacity_c"),
  prior(exponential(2), class = "sd"),
  prior(exponential(2), class = "sigma")
)
stress_prior <- brm(
  stress_formula, data = dat, prior = stress_priors, family = gaussian(),
  sample_prior = "only", chains = 2, iter = 1000, seed = 2026,
  backend = "rstan", refresh = 0, file = asset_fit("stress_prior")
)
asset_prior_check(stress_prior, plausible = c(0, 6))


## ----fig.width = 10, fig.height = 4-------------------------------------------
stress_model <- brm(
  stress_formula, data = dat, prior = stress_priors, family = gaussian(),
  chains = 4, cores = 4, iter = 2000, seed = 2026,
  backend = "rstan", refresh = 0, file = asset_fit("stress_model")
)
asset_check_fit(stress_model)
asset_summarise(stress_model, "load_100", unit = "stress units per 100 AU")
stress_rope <- asset_rope(stress_model, "load_100", rope = c(0.1, 0.3, 0.5),
                          unit = "stress units per 100 AU")
asset_plot_rope(stress_rope)


## -----------------------------------------------------------------------------
asset_demo_adjustment()


## -----------------------------------------------------------------------------
asset_demo_collider()


## ----fig.width = 9, fig.height = 4--------------------------------------------
asset_demo_simpson()

