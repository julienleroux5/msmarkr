#' Run the MarkerTable Shiny Application
#'
#' @description Launches the interactive Shiny application for marker table analysis.
#' The app provides a comprehensive interface for loading, preprocessing, analyzing,
#' and visualizing marker table data from various sources.
#'
#' @export
#' @examples
#' # Launch the MarkerTable application
#' run_markertable_app()
run_markertable_app <- function(complete = FALSE) {
  appDir <- system.file("shiny-app", package = "msmarkr")
  if (appDir == "") {
    stop("Could not find shiny-app directory. Try re-installing msmarkr.", call. = FALSE)
  }

  # Choix de l'application à lancer
  if (complete) {
    cat("test")
    appFile <- file.path(appDir, "app_complete.R")
    if (!file.exists(appFile)) {
      stop("Could not find app_complete.R. Please reinstall the package.", call. = FALSE)
    }
  } else {
    appFile <- file.path(appDir, "app_simple.R")
    if (!file.exists(appFile)) {
      stop("Could not find app_simple.R. Please reinstall the package.", call. = FALSE)
    }
  }

  shiny::runApp(appFile)
}

#' @rdname run_markertable_app
#' @export
markertableApp <- run_markertable_app

#' Run the complete MarkerTable Shiny Application
#'
#' @description Launches the complete interactive Shiny application with all features.
#'
#' @export
#' @examples
#' # Launch the complete MarkerTable application
#' run_markertable_app_complete()
run_markertable_app_complete <- function() {
  run_markertable_app(complete = TRUE)
}

#' @rdname run_markertable_app
#' @export
markertableApp <- run_markertable_app