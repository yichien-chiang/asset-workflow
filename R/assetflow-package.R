#' assetflow: the ASSET workflow for Bayesian data analysis in sport science
#'
#' A learning companion to the review "Rethinking Statistics in Sports Medicine
#' and Exercise Science: The ASSET Workflow and a Tutorial in R". ASSET stands
#' for Assume, State, Specify, Estimate and Translate. The review's 12-step
#' checklist (Table 4) is the index for everything in the package.
#'
#' @section Where to start:
#' * `vignette("assetflow")` walks through the 12 steps with the football example.
#' * [asset_script()] copies an annotated workflow script into your project.
#' * [football_load] is the simulated dataset used throughout.
#'
#' @section Helpers, by checklist step:
#' * Before Step 1, explore the data: [asset_explore()]
#' * Step 2 Draw the DAG: [asset_plot_dag()], [asset_adjustment()]
#' * Step 6 Set and check the priors: [asset_prior_check()]
#' * Step 8 Fit the model: [asset_fit()], [asset_check_fit()]
#' * Step 10 Summarise the posterior: [asset_summarise()]
#' * Step 11 Decide with HDI + ROPE: [asset_rope()], [asset_plot_rope()]
#'
#' @section Demonstrations accompanying the review:
#' [asset_demo_adjustment()] (Section 2.5), [asset_demo_collider()]
#' (Section 2.5),
#' [asset_demo_simpson()] (Section 3.1) and [asset_demo_models()] (Table 2).
#'
#' @keywords internal
#' @importFrom ggplot2 .data
"_PACKAGE"

# Column names used inside ggplot2 aes() calls, and the prior families that
# brms::prior() reads unevaluated.
utils::globalVariables(c(
  "beta", "exponential", "normal", "game_day_cmj", "label",
  "load_100", "name",
  "node_type", "perf_z", "status", "team_id", "vol_z", "x", "xend", "y", "yend"
))
