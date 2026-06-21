#' Run the MarkerTable Shiny Application
#'
#' @description Launches the interactive Shiny application for marker table analysis.
#' The app provides a comprehensive interface for loading, preprocessing, analyzing,
#' and visualizing marker table data from various sources.
#'
#' @export
#' @examples
#' \dontrun{
#' run_markertable_app()
#' }
run_markertable_app <- function() {
  appDir <- system.file("shiny-app", package = "msmarkr")
  if (appDir == "") {
    stop("Could not find shiny-app directory. Try re-installing msmarkr.", call. = FALSE)
  }
  shiny::runApp(appDir)
}

#' @rdname run_markertable_app
#' @export
markertableApp <- run_markertable_app
