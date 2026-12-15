#' Create a Posit Connect client from an environment variable
#'
#' Reads the API key from the environment variable named by `api_key_env` and
#' builds a \code{connectapi} Connect object. No request is sent to the server.
#' Tasks call this each time they talk to Connect, so the key is never stored
#' in a task, a DAG or a pin.
#'
#' @param server The URL of the Posit Connect server.
#' @param api_key_env The name of the environment variable that holds the API
#'   key for `server`.
#'
#' @return A Connect R6 object from \code{connectapi}.
#' @noRd

new_connect_client <- function(server, api_key_env) {
  if (length(server) != 1 || is.na(server) || !nzchar(server)) {
    stop(
      "No Posit Connect server URL was given. Pass `server`, or set the ",
      "CONNECT_SERVER environment variable (or the one named by `prefix`).",
      call. = FALSE
    )
  }

  api_key <- Sys.getenv(api_key_env)
  if (!nzchar(api_key)) {
    stop(
      "The environment variable `", api_key_env, "` is not set or is empty. ",
      "It must hold a Posit Connect API key for ", server, ".",
      call. = FALSE
    )
  }

  connectapi::Connect$new(server = server, api_key = api_key) |>
    suppressMessages()
}
