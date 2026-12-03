# Folder that holds the fitted models. The option lets the data-raw script
# write freshly fitted models into the package source.
fit_dir <- function() {
  getOption("assetflow.fit_dir", system.file("fits", package = "assetflow"))
}

#' Path to a fitted model shipped with the package
#'
#' Checklist Step 8 (Fit the model). The package ships every model fitted in
#' the review, so the workflow scripts run in seconds and without a C++
#' toolchain. Pass the result to the `file` argument of [brms::brm()]: if the
#' shipped fit exists, `brm()` loads it instead of sampling. To fit the model
#' yourself, delete the `file = ` line (fitting then needs a working Stan
#' installation; see the README).
#'
#' @param name Name of a shipped fit. Call `asset_fit()` with no argument to
#'   list them.
#' @return The file path without its `.rds` extension, as [brms::brm()]
#'   expects; with no argument, the names of the shipped fits.
#' @examples
#' asset_fit()
#' asset_fit("cmj_model")
#' @export
asset_fit <- function(name = NULL) {
  available <- sub("\\.rds$", "", list.files(fit_dir(), pattern = "\\.rds$"))
  if (is.null(name)) return(available)
  if (!getOption("assetflow.write_fits", FALSE) && !name %in% available) {
    stop(sprintf("No shipped fit called '%s'. Available: %s.",
                 name, paste(available, collapse = ", ")), call. = FALSE)
  }
  file.path(fit_dir(), name)
}

# Load a shipped fit, or fit the model (and, inside data-raw, save it).
fit_or_load <- function(name, formula, data, prior, refit = FALSE, ...) {
  path <- file.path(fit_dir(), paste0(name, ".rds"))
  if (!refit && file.exists(path)) return(readRDS(path))
  brms::brm(
    formula = formula, data = data, prior = prior, family = stats::gaussian(),
    chains = 4, cores = 4, iter = 2000, seed = 2026, refresh = 0,
    backend = getOption("assetflow.backend", "rstan"),
    file = if (getOption("assetflow.write_fits", FALSE)) file.path(fit_dir(), name),
    ...
  )
}

#' Prior predictive check: do the priors imply plausible data?
#'
#' Checklist Step 6 (Set and check the priors). Takes a model fitted with
#' `sample_prior = "only"` (the priors alone, no data), plots the outcome
#' values the priors predict against the observed data, and compares the
#' predictions with the range you consider plausible for the outcome.
#' Weakly informative priors keep most predictions inside that range while
#' allowing some beyond it; predictions far outside it indicate priors that
#' should be revised, with a justification.
#'
#' @param prior_fit A `brmsfit` fitted with `sample_prior = "only"`.
#' @param plausible Numeric vector of length 2: the lowest and highest values
#'   of the outcome you consider plausible, in the outcome's units.
#' @param ndraws Number of prior draws to plot.
#' @param seed Random seed for the draws.
#' @return Invisibly, a list with the plot (`$plot`), the middle 95% of the
#'   prior-predicted values (`$middle_95`) and the percentage outside the
#'   plausible range (`$pct_outside`).
#' @examples
#' prior_fit <- readRDS(paste0(asset_fit("cmj_prior"), ".rds"))
#' asset_prior_check(prior_fit, plausible = c(0, 80))
#' @export
asset_prior_check <- function(prior_fit, plausible, ndraws = 100, seed = 2026) {
  stopifnot(inherits(prior_fit, "brmsfit"), length(plausible) == 2)
  set.seed(seed)
  p <- brms::pp_check(prior_fit, ndraws = ndraws) + theme_asset()
  draws <- brms::posterior_predict(prior_fit, ndraws = 200)
  pct <- mean(draws < plausible[1] | draws > plausible[2]) * 100
  q <- stats::quantile(draws, c(0.025, 0.975), names = FALSE)
  cat("Prior predictive check (outcome values simulated from the priors alone)\n")
  cat(sprintf("  Plausible range:                %g to %g\n", plausible[1], plausible[2]))
  cat(sprintf("  Middle 95%% of predictions:      %.1f to %.1f\n", q[1], q[2]))
  cat(sprintf("  Predictions outside the range:  %.1f%%\n", pct))
  cat("  Most predictions should fall inside the plausible range; predictions far\n",
      "  outside it indicate priors to revise, with a justification.\n", sep = "")
  print(p)
  invisible(list(plot = p, middle_95 = q, pct_outside = pct))
}

#' Check that a Bayesian model has converged
#'
#' Checklist Step 8 (Fit the model). Before interpreting any estimate, check
#' that the sampler converged. Reports the largest R-hat (should be below
#' 1.01), the smallest bulk and tail effective sample sizes (should be above
#' 400) and the number of divergent transitions (should be 0), following
#' Vehtari et al. (2021). Look at the trace plots too, with `plot(fit)`.
#'
#' @param fit A `brmsfit`.
#' @return Invisibly, a data frame with one row per check.
#' @examples
#' fit <- readRDS(paste0(asset_fit("cmj_model"), ".rds"))
#' asset_check_fit(fit)
#' @export
asset_check_fit <- function(fit) {
  stopifnot(inherits(fit, "brmsfit"))
  draws <- posterior::as_draws_df(fit)
  draws <- posterior::subset_draws(
    draws, variable = setdiff(posterior::variables(draws), c("lp__", "lprior"))
  )
  s <- posterior::summarise_draws(draws, "rhat", "ess_bulk", "ess_tail")
  np <- brms::nuts_params(fit)
  n_div <- sum(np$Value[np$Parameter == "divergent__"])
  checks <- data.frame(
    check = c("Largest R-hat", "Smallest bulk ESS", "Smallest tail ESS",
              "Divergent transitions"),
    value = c(max(s$rhat, na.rm = TRUE), min(s$ess_bulk, na.rm = TRUE),
              min(s$ess_tail, na.rm = TRUE), n_div),
    target = c("< 1.01", "> 400", "> 400", "0")
  )
  checks$ok <- c(checks$value[1] < 1.01, checks$value[2] > 400,
                 checks$value[3] > 400, checks$value[4] == 0)
  cat("Convergence check (thresholds from Vehtari et al., 2021)\n")
  for (i in seq_len(nrow(checks))) {
    v <- if (i == 1) sprintf("%.3f", checks$value[i]) else
      sprintf("%.0f", checks$value[i])
    cat(sprintf("  %-22s %8s  target %-7s %s\n", checks$check[i], v,
                checks$target[i], if (checks$ok[i]) "OK" else "CHECK"))
  }
  cat(if (all(checks$ok)) {
    "  No convergence problems detected. Also inspect the trace plots: plot(fit).\n"
  } else {
    "  Possible convergence problem: run longer chains, revisit the priors or reparameterise before interpreting.\n"
  })
  invisible(checks)
}
