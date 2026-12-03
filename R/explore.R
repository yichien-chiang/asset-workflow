#' Explore a dataset before modelling
#'
#' Run before checklist Step 1, to become familiar with the data. Prints the
#' number of observations, the cluster sizes and any missing values, then plots
#' (A) the outcome, (B) the exposure, (C) the outcome by cluster and (D) the
#' exposure against the outcome, coloured by cluster. The plots show the scale
#' of each variable, which informs the priors (Step 6), and whether outcomes
#' differ between clusters, which informs the multilevel structure (Step 4).
#'
#' @param data A data frame with one row per observation.
#' @param outcome,exposure Names of the outcome and exposure columns.
#' @param cluster Optional name of the grouping column, e.g. `"team_id"`.
#' @return A patchwork (ggplot) object.
#' @examples
#' asset_explore(football_load, outcome = "game_day_cmj",
#'               exposure = "training_load", cluster = "team_id")
#' @export
asset_explore <- function(data, outcome, exposure, cluster = NULL) {
  stopifnot(is.data.frame(data))
  missing_cols <- setdiff(c(outcome, exposure, cluster), names(data))
  if (length(missing_cols) > 0) {
    stop(sprintf("Column(s) not found: %s.", paste(missing_cols, collapse = ", ")),
         call. = FALSE)
  }
  d <- as.data.frame(data)

  cat(sprintf("%d observations of %d variables\n", nrow(d), ncol(d)))
  if (!is.null(cluster)) {
    sizes <- table(d[[cluster]])
    cat(sprintf("%d clusters (%s), %d to %d observations each\n", length(sizes),
                cluster, min(sizes), max(sizes)))
  }
  n_missing <- colSums(is.na(d))
  cat(if (any(n_missing > 0)) {
    paste0("Missing values: ", paste(names(n_missing)[n_missing > 0],
                                     n_missing[n_missing > 0], sep = " = ",
                                     collapse = ", "), "\n")
  } else {
    "No missing values\n"
  })

  histogram <- function(v, title) {
    ggplot2::ggplot(d, ggplot2::aes(x = .data[[v]])) +
      ggplot2::geom_histogram(bins = 30, fill = asset_cols$other, color = "white") +
      ggplot2::labs(x = v, y = "count", title = title) +
      theme_asset()
  }
  panels <- list(histogram(outcome, "(A) Outcome"), histogram(exposure, "(B) Exposure"))

  if (is.null(cluster)) {
    scatter <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[exposure]], y = .data[[outcome]])) +
      ggplot2::geom_point(alpha = 0.5, color = asset_cols$other)
  } else {
    d[[cluster]] <- factor(d[[cluster]])
    panels[[3]] <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[cluster]], y = .data[[outcome]])) +
      ggplot2::geom_boxplot(fill = asset_cols$other, alpha = 0.25, outlier.shape = NA) +
      ggplot2::geom_jitter(width = 0.15, alpha = 0.35, size = 0.8, color = asset_cols$ink) +
      ggplot2::labs(title = "(C) Outcome by cluster") +
      theme_asset()
    scatter <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[exposure]], y = .data[[outcome]],
                                               color = .data[[cluster]])) +
      ggplot2::geom_point(alpha = 0.6, size = 1.2, show.legend = FALSE)
  }
  panels[[length(panels) + 1]] <- scatter +
    ggplot2::labs(title = paste0("(", LETTERS[length(panels) + 1], ") Exposure and outcome")) +
    theme_asset()
  patchwork::wrap_plots(panels, ncol = 2)
}
