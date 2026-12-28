#' Simulated football training-load data (the review's running example)
#'
#' A simulated cross-sectional dataset of 364 football players in 10 teams, used
#' throughout the review to answer one question: *how does training load
#' causally affect game-day neuromuscular performance and perceived stress?*
#' Each row is one athlete. The data were simulated so that load has a
#' negative overall effect
#' on game-day countermovement jump (CMJ) height. The simulated relationship is
#' an inverted U rather than a straight line; the linear model adjusted for
#' strength and team summarises it as an average slope of about -1.85 cm per
#' 100 arbitrary units (AU).
#'
#' The variables play the roles drawn in the review's directed acyclic graph
#' (DAG, Section 2.2): training load is the exposure, baseline capacity a
#' confounder (Strength), session lactate a mediator (Metabolic response),
#' `starting` a collider and team a grouping (cluster) variable.
#'
#' @format A data frame with 364 rows and 8 variables:
#' \describe{
#'   \item{athlete_id}{Unique athlete identifier (one observation each).}
#'   \item{team_id}{Team, 10 levels with 33 to 40 athletes each. Convert to a
#'     factor before modelling.}
#'   \item{baseline_capacity}{Baseline muscular capacity, kg (confounder,
#'     Strength).}
#'   \item{training_load}{Session training load, AU (exposure, Load).}
#'   \item{session_lactate}{End-of-session blood lactate, mmol/L (mediator,
#'     Metabolic response).}
#'   \item{starting}{1 = named to start the game, 0 = not (collider: caused by
#'     both Load and Performance).}
#'   \item{game_day_cmj}{Game-day CMJ height, cm (primary outcome,
#'     Performance).}
#'   \item{arss_stress}{Game-day perceived stress, a composite score on a 0 to 6
#'     scale, higher = more stressed (secondary outcome, Stress).}
#' }
#' @source Simulated for the review. The same data are available as a CSV file
#'   for spreadsheet users: `system.file("extdata", "football_load.csv",
#'   package = "assetflow")`. Licence: CC BY 4.0.
#' @examples
#' head(football_load)
#' table(football_load$team_id)
"football_load"
