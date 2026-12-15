# Redirects pins::board_connect() to a temporary local board for the calling
# test, so pin writes can be checked without a Posit Connect server.
local_temp_connect_board <- function(env = parent.frame()) {
  board <- pins::board_temp()
  local_mocked_bindings(
    board_connect = function(...) board,
    .package = "pins",
    .env = env
  )
  board
}
