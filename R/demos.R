# The same variable preparation as in the workflow scripts.
prepare_football <- function(data = assetflow::football_load) {
  data$team_id <- factor(data$team_id)
  data$load_100 <- data$training_load / 100 # slope reads as cm per 100 AU
  data$capacity_c <- (data$baseline_capacity - 100) / 10 # centred, per 10 kg
  data$team_mean_load <- stats::ave(data$load_100, data$team_id)
  data
}

#' Demo: Simpson's paradox in clustered data
#'
#' Reproduces the review's Simpson's paradox figure (Section 3.1). The same data give a positive load effect
#' when team membership is ignored (complete pooling) and a negative overall
#' effect within teams, because stronger teams both train more and jump higher.
#' Fitted separately, eight of the ten team slopes are negative.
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
                  title = "(a) Total-data pooling") +
    theme_asset()
  p_team <- ggplot2::ggplot(dat, ggplot2::aes(load_100, game_day_cmj, color = team_id)) +
    ggplot2::geom_point(alpha = 0.55, size = 1.6, show.legend = FALSE) +
    ggplot2::geom_smooth(ggplot2::aes(group = team_id), method = "lm",
                         formula = y ~ x, se = FALSE, linewidth = 0.7,
                         show.legend = FALSE) +
    ggplot2::coord_cartesian(ylim = y_range) +
    ggplot2::labs(x = "training load (100 AU)", y = NULL, title = "(b) Team pooling") +
    theme_asset() +
    ggplot2::theme(axis.text.y = ggplot2::element_blank())
  patchwork::wrap_plots(p_pooled, p_team, nrow = 1)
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
#'    Mundlak, decomposition, which separates within-team from between-team
#'    variation in load).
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
  p_sd <- brms::prior(exponential(0.2), class = "sd")
  p_sigma <- brms::prior(exponential(0.2), class = "sigma")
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
         "Statistical dependence; confounding by strength; within- and between-team load separated",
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
#' Reproduces the review's selection bias figure (Section 2.5). Within one team, the relationship between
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
