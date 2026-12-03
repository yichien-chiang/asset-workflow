# The same preparation as Step 0 of the workflow scripts.
prepare_football <- function(data = assetflow::football_load) {
  data$team_id <- factor(data$team_id)
  data$load_100 <- data$training_load / 100 # slope reads as cm per 100 AU
  data$capacity_c <- (data$baseline_capacity - 100) / 10 # centred, per 10 kg
  data$team_mean_load <- stats::ave(data$load_100, data$team_id)
  data
}

#' Demo: Simpson's paradox in clustered data
#'
#' Reproduces the review's Fig. 7. The same data give a positive load effect
#' when team membership is ignored (complete pooling) and a negative effect
#' within every team, because stronger teams both train more and jump higher.
#' Relates to checklist Step 4 (Model the clustering).
#'
#' @param data The football data; defaults to [football_load].
#' @return A patchwork (ggplot) object with two panels; the pooled and
#'   within-team slopes are printed.
#' @examples
#' asset_demo_simpson()
#' @export
asset_demo_simpson <- function(data = assetflow::football_load) {
  dat <- prepare_football(data)
  pooled <- stats::coef(stats::lm(game_day_cmj ~ load_100, dat))[["load_100"]]
  within <- stats::coef(stats::lm(game_day_cmj ~ load_100 + team_id, dat))[["load_100"]]
  cat(sprintf("Pooled slope: %+.2f cm per 100 AU | within-team slope: %+.2f cm per 100 AU\n",
              pooled, within))
  y_range <- range(dat$game_day_cmj)
  p_pooled <- ggplot2::ggplot(dat, ggplot2::aes(load_100, game_day_cmj)) +
    ggplot2::geom_point(alpha = 0.45, size = 1.6, color = asset_cols$other) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                         color = asset_cols$ink, linewidth = 1.2) +
    ggplot2::coord_cartesian(ylim = y_range) +
    ggplot2::labs(x = "training load (100 AU)", y = "game-day CMJ (cm)",
                  title = "(A) Total-data pooling") +
    theme_asset()
  p_team <- ggplot2::ggplot(dat, ggplot2::aes(load_100, game_day_cmj, color = team_id)) +
    ggplot2::geom_point(alpha = 0.55, size = 1.6, show.legend = FALSE) +
    ggplot2::geom_smooth(ggplot2::aes(group = team_id), method = "lm",
                         formula = y ~ x, se = FALSE, linewidth = 0.7,
                         show.legend = FALSE) +
    ggplot2::coord_cartesian(ylim = y_range) +
    ggplot2::labs(x = "training load (100 AU)", y = NULL, title = "(B) Team pooling") +
    theme_asset() +
    ggplot2::theme(axis.text.y = ggplot2::element_blank())
  patchwork::wrap_plots(p_pooled, p_team, nrow = 1)
}

#' Demo: the generative model, simulated by hand from the priors
#'
#' Relates to checklist Steps 5 and 6. Before any data are used, each prior is
#' a statement, and together they imply a set of regression lines. This draws
#' those lines for the CMJ model (team intercept from a Normal(35, 5)
#' population mean and an Exponential(1) between-team SD; load slope from
#' Normal(0, 5)), so you can see whether the priors encode "modest and
#' plausible" effects. The same model in `rethinking::ulam()` style is shown in
#' the CMJ workflow script.
#'
#' @param n_lines Number of prior draws (lines).
#' @param intercept Mean and SD of the Normal prior on the average CMJ (cm).
#' @param slope_sd SD of the Normal(0, SD) prior on the load slope.
#' @param seed Random seed.
#' @param data The football data (used for the range of training load).
#' @return A ggplot object.
#' @examples
#' asset_demo_prior_lines()
#' @export
asset_demo_prior_lines <- function(n_lines = 60, intercept = c(35, 5),
                                   slope_sd = 5, seed = 2026,
                                   data = assetflow::football_load) {
  set.seed(seed)
  dat <- prepare_football(data)
  grid <- seq(min(dat$load_100), max(dat$load_100), length.out = 50)
  lines <- do.call(rbind, lapply(seq_len(n_lines), function(i) {
    gbar <- stats::rnorm(1, intercept[1], intercept[2]) # population mean CMJ
    sigma_team <- stats::rexp(1, 1) # between-team SD
    a_team <- stats::rnorm(1, gbar, sigma_team) # one team's intercept
    b_load <- stats::rnorm(1, 0, slope_sd) # load slope
    data.frame(draw = i, load_100 = grid, cmj = a_team + b_load * grid)
  }))
  ggplot2::ggplot(lines, ggplot2::aes(load_100, cmj, group = draw)) +
    ggplot2::geom_line(alpha = 0.25, color = asset_cols$exposure) +
    ggplot2::geom_hline(yintercept = c(0, 70), linetype = "dotted", color = asset_cols$other) +
    ggplot2::coord_cartesian(ylim = c(-10, 80)) +
    ggplot2::labs(x = "training load (100 AU)", y = "implied game-day CMJ (cm)",
                  title = "Prior predictive: lines implied by the priors",
                  subtitle = "Each line is one draw from the generative model (no data yet)") +
    theme_asset()
}

#' Demo: how modelling decisions change the estimate
#'
#' Reproduces the review's Table 2 (Section 4.3). Four models of the same data
#' estimate the same effect of training load on game-day CMJ:
#' 1. complete pooling (ignores teams and strength);
#' 2. a random intercept for team (accounts for statistical dependence);
#' 3. random intercept + strength (also closes the backdoor path
#'    Load <- Strength -> Performance; the main model);
#' 4. random intercept + strength + team-mean load (the within-between, or
#'    Mundlak, decomposition, which also removes between-team confounding).
#'
#' @param refit If `FALSE` (default), load the shipped fits (instant). If
#'   `TRUE`, fit all four models (several minutes; needs a working Stan
#'   installation).
#' @param data The football data; defaults to [football_load].
#' @return A data frame: model, what it accounts for, posterior median and
#'   89% HDI of the load effect (cm per 100 AU).
#' @examples
#' asset_demo_models()
#' @export
asset_demo_models <- function(refit = FALSE, data = assetflow::football_load) {
  dat <- prepare_football(data)
  p_int <- brms::prior(normal(35, 5), class = "Intercept")
  p_load <- brms::prior(normal(0, 5), class = "b", coef = "load_100")
  p_cap <- brms::prior(normal(0, 5), class = "b", coef = "capacity_c")
  p_sd <- brms::prior(exponential(1), class = "sd")
  p_sigma <- brms::prior(exponential(1), class = "sigma")
  # Team means of load span about 1 unit (100 AU) while team CMJ means differ
  # by several cm, so the team-mean coefficient gets a wider prior.
  p_tm <- brms::prior(normal(0, 15), class = "b", coef = "team_mean_load")
  specs <- list(
    list("cmj_pooled", "1. Complete pooling",
         "Neither statistical dependence nor confounding",
         game_day_cmj ~ 1 + load_100, c(p_int, p_load, p_sigma)),
    list("cmj_ri", "2. Random intercept", "Statistical dependence within teams",
         game_day_cmj ~ 1 + load_100 + (1 | team_id),
         c(p_int, p_load, p_sd, p_sigma)),
    list("cmj_model", "3. Random intercept + strength",
         "Statistical dependence; confounding by strength (DAG adjustment set)",
         game_day_cmj ~ 1 + load_100 + capacity_c + (1 | team_id),
         c(p_int, p_load, p_cap, p_sd, p_sigma)),
    list("cmj_mundlak", "4. Random intercept + strength + team-mean load (Mundlak)",
         "Statistical dependence; confounding by strength; between-team confounding",
         game_day_cmj ~ 1 + load_100 + capacity_c + team_mean_load + (1 | team_id),
         c(p_int, p_load, p_cap, p_tm, p_sd, p_sigma))
  )
  out <- do.call(rbind, lapply(specs, function(s) {
    m <- fit_or_load(s[[1]], s[[4]], dat, s[[5]], refit = refit)
    b <- coef_draws(m, "load_100")
    h <- bayestestR::hdi(b, ci = 0.89)
    data.frame(model = s[[2]], accounts_for = s[[3]], median = stats::median(b),
               hdi_low = h$CI_low, hdi_high = h$CI_high)
  }))
  tibble::as_tibble(out)
}

#' Demo: what goes wrong when you adjust for the wrong variables
#'
#' Relates to checklist Step 2 and the review's Sections 2.4 and 2.5. The DAG
#' says to adjust only for strength (plus the team clustering). This fits the
#' same linear model four ways and shows the load effect each gives: adjusting
#' for nothing, the correct adjustment, also adjusting for the lactate mediator
#' (over-control bias) and analysing starters only (conditioning on a
#' collider; selection bias). Uses `lm()` for speed; the conclusions transfer
#' directly to the Bayesian model.
#'
#' @param data The football data; defaults to [football_load].
#' @return A data frame of load effects (cm per 100 AU).
#' @examples
#' asset_demo_adjustment()
#' @export
asset_demo_adjustment <- function(data = assetflow::football_load) {
  dat <- prepare_football(data)
  est <- function(f, d) unname(stats::coef(stats::lm(f, d))["load_100"])
  correct <- game_day_cmj ~ load_100 + capacity_c + team_id
  tibble::tibble(
    analysis = c("Naive (adjust nothing, pooled)",
                 "Correct (adjust strength + team)",
                 "Over-control (also adjust lactate: mediator)",
                 "Selection bias (starters only: collider)"),
    dag_role = c("ignores confounding and clustering",
                 "closes the backdoor path, respects clusters",
                 "blocks the mediated pathway",
                 "conditions on a collider"),
    load_effect = round(c(
      est(game_day_cmj ~ load_100, dat),
      est(correct, dat),
      est(stats::update(correct, . ~ . + session_lactate), dat),
      est(correct, dat[dat$starting == 1, ])
    ), 2)
  )
}

#' Demo: a collider flips the sign within one team
#'
#' Reproduces the review's Fig. 6. Within one team, the relationship between
#' training load and game-day CMJ among all athletes is compared with the
#' relationship among starters only. Selection into the starting team depends
#' on both load and performance (a collider), so analysing starters only
#' distorts, here reverses, the relationship.
#'
#' @param team Team to show; the review uses team 5.
#' @param data The football data; defaults to [football_load].
#' @return A ggplot object; the two standardised slopes are printed.
#' @examples
#' asset_demo_collider()
#' @export
asset_demo_collider <- function(team = 5, data = assetflow::football_load) {
  dat <- prepare_football(data)
  td <- dat[as.integer(as.character(dat$team_id)) == team, ]
  td$vol_z <- as.numeric(scale(td$load_100))
  td$perf_z <- as.numeric(scale(td$game_day_cmj))
  td$status <- ifelse(td$starting == 1, "Starting players", "Non-starters")
  starters <- td[td$starting == 1, ]
  s_all <- stats::coef(stats::lm(perf_z ~ vol_z, td))[["vol_z"]]
  s_sel <- stats::coef(stats::lm(perf_z ~ vol_z, starters))[["vol_z"]]
  cat(sprintf("Team %d (n = %d, %d starters)\n  all athletes slope:  %+.2f\n  starters-only slope: %+.2f\n",
              team, nrow(td), nrow(starters), s_all, s_sel))
  ggplot2::ggplot(td, ggplot2::aes(vol_z, perf_z)) +
    ggplot2::geom_point(data = td[td$starting == 0, ], shape = 1, size = 2.6,
                        stroke = 0.9, color = asset_cols$ink) +
    ggplot2::geom_point(data = starters, shape = 16, size = 2.6,
                        color = asset_cols$exposure) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                         color = asset_cols$ink, linewidth = 0.9,
                         linetype = "dashed", fullrange = TRUE) +
    ggplot2::geom_smooth(data = starters, method = "lm", formula = y ~ x,
                         se = FALSE, color = asset_cols$exposure,
                         linewidth = 0.9, fullrange = TRUE) +
    ggplot2::annotate("label", x = 1.6, y = max(td$perf_z) - 0.2,
                      label = "starting players", color = asset_cols$exposure,
                      fill = "white", alpha = 0.85, size = 4.5) +
    ggplot2::annotate("label", x = -1.6, y = min(td$perf_z) + 0.2,
                      label = "all athletes", color = asset_cols$ink,
                      fill = "white", alpha = 0.85, size = 4.5) +
    ggplot2::labs(x = "training load (z-score)", y = "game-day CMJ (z-score)") +
    theme_asset()
}
