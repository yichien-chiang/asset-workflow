#' Copy an annotated workflow script into your project
#'
#' The package includes two scripts that run the review's 12-step checklist
#' from start to finish: one for game-day CMJ (the outcome worked through in
#' the review) and one for perceived stress (Section 4.6, the same workflow run
#' again). This copies a script into a folder of your choice and opens it, so
#' you can run it step by step next to the paper, then edit a copy for your
#' own data.
#'
#' @param outcome `"cmj"` or `"stress"`.
#' @param dir Folder to copy the script into; the current working directory by
#'   default.
#' @param open Open the script after copying (in RStudio, if available).
#' @param overwrite Replace an existing file of the same name?
#' @return Invisibly, the path of the copied script.
#' @examples
#' \dontrun{
#' asset_script("cmj")
#' }
#' @export
asset_script <- function(outcome = c("cmj", "stress"), dir = ".",
                         open = interactive(), overwrite = FALSE) {
  outcome <- match.arg(outcome)
  file <- sprintf("asset_%s_workflow.R", outcome)
  src <- system.file("scripts", file, package = "assetflow")
  dest <- file.path(dir, file)
  if (file.exists(dest) && !overwrite) {
    stop(sprintf("'%s' already exists. Use overwrite = TRUE to replace it.", dest),
         call. = FALSE)
  }
  file.copy(src, dest, overwrite = overwrite)
  message("Copied the ", outcome, " workflow script to ", normalizePath(dest))
  if (open) utils::file.edit(dest)
  invisible(dest)
}
