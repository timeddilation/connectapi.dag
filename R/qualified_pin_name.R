#' Complete a pin name with the board's user name
#'
#' On a Posit Connect board, pins looks up a name without a user name across
#' every pin the API key can see. It warns, and it picks or fails on another
#' user's pin of the same name. A name such as "my_dag" is therefore completed
#' to "alice/my_dag", where "alice" is the owner of the board's API key.
#'
#' @param board A pins board.
#' @param pin_name A scalar character pin name.
#'
#' @return The full pin name on a Posit Connect board. Names that already have
#'   a user name, and names on other boards, are returned unchanged.
#' @noRd

qualified_pin_name <- function(board, pin_name) {
  if (!inherits(board, "pins_board_connect") || grepl("/", pin_name, fixed = TRUE)) {
    return(pin_name)
  }

  paste0(board$account, "/", pin_name)
}
