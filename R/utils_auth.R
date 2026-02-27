# utils_auth.R
# Connect session user detection and admin privilege check.
#
# Admin access is granted when EITHER:
#   (a) The app is running locally / in test mode (no CONNECT_SERVER env var), OR
#   (b) The authenticated Connect user is ADMIN_CONNECT_USER ("q2uscs")

ADMIN_CONNECT_USER <- "q2uscs"

#' Get the current session user
#'
#' On Posit Connect, session$user is populated by the Connect authentication layer.
#' Locally, it returns NULL — we treat local as the "local-dev" pseudo-user.
#'
#' @param session  Shiny session object
#' @return Character username, or "local-dev" if not on Connect
get_session_user <- function(session = NULL) {
  # Posit Connect populates session$user
  if (!is.null(session) && !is.null(session$user) && nzchar(session$user)) {
    return(session$user)
  }
  "local-dev"
}

#' Determine if the current session has admin privileges
#'
#' @param session_user Character: result of get_session_user()
#' @return Logical
is_admin <- function(session_user) {
  # No CONNECT_SERVER env var means we're running locally — always admin
  on_connect <- nzchar(Sys.getenv("CONNECT_SERVER", ""))
  if (!on_connect) return(TRUE)
  # On Connect: check for the designated admin username
  identical(session_user, ADMIN_CONNECT_USER)
}

#' Format a username for display
#' @param session_user Character
display_user <- function(session_user) {
  if (identical(session_user, "local-dev")) return("Local Dev")
  session_user
}
