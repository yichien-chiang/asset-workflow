# Shared colours, as used in the review's figures.
asset_cols <- list(
  exposure = "#0066BC",
  outcome = "#a44d00",
  team = "#528500",
  ink = "#3E352E",
  other = "#616161",
  mediator = "#9A6FB0",
  collider = "#C0392B",
  secondary = "#7B8FA1"
)

#' The ggplot2 theme used in the review's figures
#'
#' A minimal theme with dark axis lines. Add it to any ggplot with `+`.
#'
#' @param base_size Base font size, in points.
#' @return A ggplot2 theme.
#' @examples
#' library(ggplot2)
#' ggplot(football_load, aes(training_load, game_day_cmj)) +
#'   geom_point() +
#'   theme_asset()
#' @export
theme_asset <- function(base_size = 13) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(color = asset_cols$ink, linewidth = 0.6),
      axis.ticks = ggplot2::element_line(color = asset_cols$ink),
      axis.title = ggplot2::element_text(color = asset_cols$ink),
      axis.text = ggplot2::element_text(color = asset_cols$ink)
    )
}
