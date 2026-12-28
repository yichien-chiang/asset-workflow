# Posterior draws of one coefficient, from a brmsfit or a numeric vector.
coef_draws <- function(fit, parameter) {
  if (is.numeric(fit)) return(fit)
  stopifnot(inherits(fit, "brmsfit"))
  draws <- posterior::as_draws_df(fit)
  name <- if (parameter %in% names(draws)) parameter else paste0("b_", parameter)
  if (!name %in% names(draws)) {
    stop(sprintf("No parameter '%s' in the model. Coefficients: %s.", parameter,
                 paste(sub("^b_", "", grep("^b_", names(draws), value = TRUE)),
                       collapse = ", ")), call. = FALSE)
  }
  as.numeric(draws[[name]])
}

#' Summarise the posterior of an effect
#'
#' Checklist Step 10 (Summarise the posterior). Reports the posterior median,
#' the highest density interval (HDI, 89% by default) and the probability that
#' the effect has the sign of its median (the probability of direction).
#' Report these alongside a plot of the full posterior.
#'
#' @param fit A `brmsfit`, or a numeric vector of posterior draws.
#' @param parameter Name of the coefficient, e.g. `"load_100"` (the `b_`
#'   prefix is optional).
#' @param ci Width of the HDI.
#' @param unit Optional unit label for printing, e.g. `"cm per 100 AU"`.
#' @return A one-row data frame (printed in plain words).
#' @examples
#' fit <- readRDS(paste0(asset_fit("cmj_model"), ".rds"))
#' asset_summarise(fit, "load_100", unit = "cm per 100 AU")
#' @export
asset_summarise <- function(fit, parameter = "load_100", ci = 0.89, unit = "") {
  b <- coef_draws(fit, parameter)
  h <- bayestestR::hdi(b, ci = ci)
  med <- stats::median(b)
  pd <- if (med < 0) mean(b < 0) else mean(b > 0)
  out <- data.frame(parameter = parameter, median = med, hdi_low = h$CI_low,
                    hdi_high = h$CI_high, ci = ci, prob_direction = pd)
  attr(out, "unit") <- unit
  class(out) <- c("asset_summary", class(out))
  out
}

#' @export
print.asset_summary <- function(x, ...) {
  u <- attr(x, "unit")
  cat(sprintf("Posterior of %s%s\n", x$parameter, if (nzchar(u)) paste0(" (", u, ")") else ""))
  cat(sprintf("  Median %.2f; %g%% HDI %.2f to %.2f\n", x$median, x$ci * 100,
              x$hdi_low, x$hdi_high))
  cat(sprintf("  Probability the effect is %s: %.1f%%\n",
              if (x$median < 0) "negative" else "positive", x$prob_direction * 100))
  invisible(x)
}

#' Decide with the HDI and a region of practical equivalence (ROPE)
#'
#' Checklist Step 11 (Decide with HDI + ROPE). Compares the highest density
#' interval (HDI) of an effect with one or more ROPEs: ranges of effects too
#' small to matter in practice, set from a field-specific smallest worthwhile
#' effect (the review's Table 3). For each ROPE the verdict is
#' * **Reject equivalence**: the HDI lies entirely outside the ROPE (the
#'   effect is large enough to matter);
#' * **Accept equivalence**: the HDI lies entirely inside the ROPE (the effect
#'   is too small to matter);
#' * **Undecided**: the HDI and ROPE overlap.
#'
#' Giving several ROPE widths shows how much the verdict depends on that
#' choice, which is why the ROPE should be justified and pre-registered.
#'
#' @inheritParams asset_summarise
#' @param rope Either a numeric vector of half-widths (each gives a ROPE of
#'   minus to plus that value around zero) or a list of `c(low, high)` pairs.
#' @param rope_unit Optional unit added to the ROPE labels, e.g. `"cm"`.
#' @return A data frame with one row per ROPE: its limits, the share of the
#'   posterior inside it and the verdict. Pass it to [asset_plot_rope()].
#' @examples
#' fit <- readRDS(paste0(asset_fit("cmj_model"), ".rds"))
#' asset_rope(fit, "load_100", rope = c(1, 2, 3), rope_unit = "cm",
#'            unit = "cm per 100 AU")
#' @export
asset_rope <- function(fit, parameter = "load_100", rope, ci = 0.89,
                       unit = "", rope_unit = "") {
  b <- coef_draws(fit, parameter)
  if (is.numeric(rope)) {
    widths <- rope
    rope <- lapply(rope, function(w) c(-w, w))
    labels <- vapply(widths, function(w) format(w, nsmall = 1), character(1))
  } else {
    labels <- vapply(rope, function(r) sprintf("%g to %g", r[1], r[2]), character(1))
  }
  labels <- paste0("ROPE: ", labels, if (nzchar(rope_unit)) paste0(" ", rope_unit))
  h <- bayestestR::hdi(b, ci = ci)
  lo <- vapply(rope, `[`, numeric(1), 1)
  hi <- vapply(rope, `[`, numeric(1), 2)
  pct <- mapply(function(l, u) {
    bayestestR::rope(b, range = c(l, u), ci = ci)$ROPE_Percentage
  }, lo, hi)
  verdict <- ifelse(h$CI_low > hi | h$CI_high < lo, "Reject equivalence",
                    ifelse(h$CI_low >= lo & h$CI_high <= hi, "Accept equivalence",
                           "Undecided"))
  out <- data.frame(label = labels, rope_lo = lo, rope_hi = hi,
                    pct_in_rope = pct, verdict = verdict)
  attr(out, "draws") <- b
  attr(out, "hdi") <- c(h$CI_low, h$CI_high)
  attr(out, "ci") <- ci
  attr(out, "unit") <- unit
  class(out) <- c("asset_rope", class(out))
  out
}

#' @export
print.asset_rope <- function(x, ...) {
  h <- attr(x, "hdi")
  cat(sprintf("%g%% HDI: %.2f to %.2f %s\n", attr(x, "ci") * 100, h[1], h[2],
              attr(x, "unit")))
  for (i in seq_len(nrow(x))) {
    cat(sprintf("  %-14s [%+.2f, %+.2f]  %5.1f%% inside  ->  %s\n",
                x$label[i], x$rope_lo[i], x$rope_hi[i], x$pct_in_rope[i] * 100,
                x$verdict[i]))
  }
  invisible(x)
}

#' Plot the posterior against each ROPE
#'
#' Checklist Step 11. One panel per ROPE: the posterior distribution with its
#' median and HDI, the ROPE as a shaded band and the verdict as the subtitle,
#' as in the review's HDI + ROPE figures (Sections 4.4 and 4.6).
#'
#' @param rope_result The output of [asset_rope()].
#' @return A patchwork (ggplot) object.
#' @examples
#' fit <- readRDS(paste0(asset_fit("cmj_model"), ".rds"))
#' r <- asset_rope(fit, "load_100", rope = c(1, 2, 3), rope_unit = "cm",
#'                 unit = "cm per 100 AU")
#' asset_plot_rope(r)
#' @export
asset_plot_rope <- function(rope_result) {
  stopifnot(inherits(rope_result, "asset_rope"))
  b <- attr(rope_result, "draws")
  ci <- attr(rope_result, "ci")
  unit <- attr(rope_result, "unit")
  panels <- lapply(seq_len(nrow(rope_result)), function(i) {
    ggplot2::ggplot(data.frame(beta = b), ggplot2::aes(beta)) +
      tidybayes::stat_halfeye(point_interval = tidybayes::median_hdi, .width = ci,
                           fill = asset_cols$exposure, alpha = 0.75) +
      ggplot2::annotate("rect", xmin = rope_result$rope_lo[i],
                        xmax = rope_result$rope_hi[i], ymin = 0, ymax = Inf,
                        alpha = 0.18, fill = asset_cols$outcome) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = asset_cols$ink) +
      ggplot2::labs(x = unit, y = NULL, title = rope_result$label[i],
                    subtitle = rope_result$verdict[i]) +
      theme_asset() +
      ggplot2::theme(axis.text.y = ggplot2::element_blank())
  })
  patchwork::wrap_plots(panels, nrow = 1)
}
