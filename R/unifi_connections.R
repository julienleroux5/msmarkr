#' Load UNIFI Connection Profiles
#'
#' Loads named connection profiles from the package defaults
#' (\code{inst/extdata/unifi_connections.json}) and merges any user-defined
#' profiles from \code{~/.msmarkr/unifi_connections.json}. User profiles are
#' prepended and take priority, so they appear first in the UI dropdown.
#'
#' To add a custom profile, create \code{~/.msmarkr/unifi_connections.json}
#' with the same structure as the bundled file. Required fields per profile:
#' \describe{
#'   \item{name}{Display name shown in the UI dropdown.}
#'   \item{description}{Short description shown below the dropdown.}
#'   \item{api_url}{Base URL for the UNIFI/Waters Connect API.}
#'   \item{auth_url}{Identity/token URL for authentication.}
#'   \item{script}{Filename of an SSH tunnel script in \code{inst/scripts/},
#'     or \code{null} if no tunnel is needed.}
#' }
#'
#' @return A list of connection profile lists.
#'
#' @export
load_unifi_connections <- function() {
  default_path <- system.file("extdata", "unifi_connections.json", package = "msmarkr")
  connections  <- jsonlite::fromJSON(default_path, simplifyDataFrame = FALSE)

  user_path <- file.path(path.expand("~"), ".msmarkr", "unifi_connections.json")
  if (file.exists(user_path)) {
    user_connections <- tryCatch(
      jsonlite::fromJSON(user_path, simplifyDataFrame = FALSE),
      error = function(e) {
        warning("Could not parse ~/.msmarkr/unifi_connections.json: ", conditionMessage(e))
        list()
      }
    )
    connections <- c(user_connections, connections)
  }

  connections
}
