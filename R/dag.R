# Classify every node of a DAG by its role relative to the exposure and outcome.
dag_roles <- function(dag, exposure, outcome) {
  nodes <- names(dag)
  strict <- function(f, v) setdiff(f(dag, v), v)
  desc_x <- strict(dagitty::descendants, exposure)
  anc_x <- strict(dagitty::ancestors, exposure)
  desc_y <- strict(dagitty::descendants, outcome)
  anc_y <- strict(dagitty::ancestors, outcome)
  roles <- vapply(nodes, function(v) {
    if (v == exposure) return("Exposure")
    if (v == outcome) return("Outcome")
    if (v %in% desc_x && v %in% desc_y) return("Collider")
    if (v %in% desc_x && v %in% anc_y) return("Mediator")
    if (v %in% anc_x && v %in% anc_y) return("Confounder")
    "Other"
  }, character(1))
  stats::setNames(roles, nodes)
}

dag_exposure <- function(dag, exposure) {
  if (is.null(exposure)) exposure <- dagitty::exposures(dag)
  if (length(exposure) != 1) {
    stop("Give exactly one exposure, either in dagify(exposure = ) or here.", call. = FALSE)
  }
  exposure
}

dag_outcome <- function(dag, outcome) {
  if (is.null(outcome)) outcome <- dagitty::outcomes(dag)
  if (length(outcome) != 1) {
    stop("Give exactly one outcome, either in dagify(outcome = ) or here.", call. = FALSE)
  }
  outcome
}

#' Plot a DAG with each variable coloured by its causal role
#'
#' Checklist Step 2 (Draw the DAG). Draws a directed acyclic graph made with
#' [ggdag::dagify()] or [dagitty::dagitty()] and colours each variable by its
#' role relative to the exposure and outcome: exposure, outcome, confounder
#' (a common cause of both), mediator (on the causal path) or collider (caused
#' by both). Roles are worked out from the graph; override any of them with
#' `roles`.
#'
#' @param dag A DAG with an exposure and an outcome set.
#' @param roles Optional named character vector that overrides the automatic
#'   role of some variables, e.g. `c(Team = "Random effect")`.
#' @param labels Optional named character vector of display labels, e.g.
#'   `c(Metabolic = "Metabolic\nresponse")`.
#' @param exposure,outcome Variable names. By default, taken from the DAG.
#' @return A ggplot object; add layers or save it with [ggplot2::ggsave()].
#' @examples
#' dag <- ggdag::dagify(
#'   Performance ~ Load + Strength,
#'   Load ~ Strength,
#'   exposure = "Load", outcome = "Performance"
#' )
#' asset_plot_dag(dag)
#' @export
asset_plot_dag <- function(dag, roles = NULL, labels = NULL,
                           exposure = NULL, outcome = NULL) {
  exposure <- dag_exposure(dag, exposure)
  outcome <- dag_outcome(dag, outcome)
  role_map <- dag_roles(dag, exposure, outcome)
  role_map[names(roles)] <- roles

  tidy <- ggdag::tidy_dagitty(dag)
  tidy$data$node_type <- unname(role_map[tidy$data$name])
  tidy$data$label <- tidy$data$name
  has_label <- tidy$data$name %in% names(labels)
  tidy$data$label[has_label] <- unname(labels[tidy$data$name[has_label]])

  palette <- c(
    "Exposure" = asset_cols$exposure,
    "Outcome" = asset_cols$outcome,
    "Confounder" = asset_cols$other,
    "Mediator" = asset_cols$mediator,
    "Collider" = asset_cols$collider,
    "Random effect" = asset_cols$team,
    "Secondary outcome" = asset_cols$secondary,
    "Other" = "#9E9E9E"
  )
  used <- unique(tidy$data$node_type)
  extra <- setdiff(used, names(palette))
  palette <- c(palette, stats::setNames(rep("#9E9E9E", length(extra)), extra))

  ggplot2::ggplot(tidy, ggplot2::aes(x = x, y = y, xend = xend, yend = yend)) +
    ggdag::geom_dag_edges() +
    ggdag::geom_dag_node(ggplot2::aes(color = node_type)) +
    ggdag::geom_dag_text(ggplot2::aes(label = label), colour = "white", size = 1.6) +
    ggplot2::scale_color_manual(values = palette[names(palette) %in% used]) +
    ggdag::theme_dag_blank() +
    ggplot2::theme(
      legend.position = "bottom",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 8)
    ) +
    ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(size = 3)))
}

#' Read the adjustment set off a DAG, in plain words
#'
#' Checklist Step 2 (Draw the DAG). Finds which variables to adjust for to
#' estimate the causal effect of the exposure on the outcome (via
#' [dagitty::adjustmentSets()]), and lists the variables that must *not* be
#' adjusted for, with the reason: mediators (adjusting removes part of the
#' effect, over-control bias), colliders (adjusting opens a non-causal path,
#' selection bias) and other descendants of the exposure.
#'
#' @inheritParams asset_plot_dag
#' @param effect `"total"` (default) or `"direct"`.
#' @return An `asset_adjustment` object (a list), printed in plain words.
#'   `$sets` holds the minimal adjustment sets and `$avoid` the variables not
#'   to adjust for.
#' @examples
#' dag <- ggdag::dagify(
#'   Performance ~ Load + Strength + Metabolic,
#'   Load ~ Strength,
#'   Metabolic ~ Load,
#'   Starting ~ Load + Performance,
#'   exposure = "Load", outcome = "Performance"
#' )
#' asset_adjustment(dag)
#' @export
asset_adjustment <- function(dag, exposure = NULL, outcome = NULL,
                             effect = c("total", "direct")) {
  effect <- match.arg(effect)
  exposure <- dag_exposure(dag, exposure)
  outcome <- dag_outcome(dag, outcome)
  sets <- dagitty::adjustmentSets(dag, exposure = exposure, outcome = outcome,
                                  effect = effect)
  sets <- lapply(sets, as.character)

  roles <- dag_roles(dag, exposure, outcome)
  desc_x <- setdiff(dagitty::descendants(dag, exposure), c(exposure, outcome))
  reason <- vapply(desc_x, function(v) {
    switch(roles[[v]],
      Mediator = sprintf("mediator: on the causal path from %s to %s; adjusting removes part of the effect (over-control bias)", exposure, outcome),
      Collider = sprintf("collider: caused by both %s and %s; adjusting or selecting on it opens a non-causal path (selection bias)", exposure, outcome),
      sprintf("descendant of %s: adjusting for it can bias the effect", exposure)
    )
  }, character(1))
  if (effect == "direct") reason <- reason[roles[names(reason)] != "Mediator"]
  # Mediators first, then colliders, then other descendants.
  rank <- match(roles[names(reason)], c("Mediator", "Collider"), nomatch = 3)
  reason <- reason[order(rank, names(reason))]

  structure(
    list(exposure = exposure, outcome = outcome, effect = effect,
         sets = sets, avoid = reason),
    class = "asset_adjustment"
  )
}

#' @export
print.asset_adjustment <- function(x, ...) {
  cat(sprintf("%s causal effect of %s on %s\n",
              if (x$effect == "total") "Total" else "Direct",
              x$exposure, x$outcome))
  fmt_set <- function(s) {
    if (length(s) == 0) "nothing (no open backdoor paths)" else
      paste0("{ ", paste(s, collapse = ", "), " }")
  }
  if (length(x$sets) == 0) {
    cat("  Adjust for: no adjustment set can identify this effect from the DAG.\n")
  } else if (length(x$sets) == 1) {
    cat("  Adjust for: ", fmt_set(x$sets[[1]]), "\n", sep = "")
  } else {
    cat("  Adjust for any ONE of: ",
        paste(vapply(x$sets, fmt_set, character(1)), collapse = "  or  "),
        "\n", sep = "")
  }
  if (length(x$avoid) > 0) {
    cat("  Do NOT adjust for:\n")
    for (v in names(x$avoid)) {
      cat(strwrap(paste0(v, ", ", x$avoid[[v]]), width = 72, indent = 4, exdent = 6),
          sep = "\n")
    }
  }
  invisible(x)
}
