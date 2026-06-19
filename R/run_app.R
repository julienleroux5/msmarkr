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
run_markertable_app <- function(host = "0.0.0.0",
                                port = 3838) {
  appDir <- system.file("shiny-app", package = "msmarkr")
  if (appDir == "") {
    stop("Could not find shiny-app directory. Try re-installing msmarkr.", call. = FALSE)
  }

  if (!file.exists(file.path(appDir, "ui.R"))) {
    stop("Could not find ui.R. Please reinstall the package.", call. = FALSE)
  }

  shiny::runApp(appDir = appDir, host = host, port = port)
}

#' @rdname run_markertable_app
#' @export
markertableApp <- run_markertable_app
