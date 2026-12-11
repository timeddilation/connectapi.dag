#' Run a single ConnectTask
#'
#' Executes a ConnectTask, causing the content on Connect to re-render.
#' This is not normally called directly, the ConnectDAG will use this function instead.
#'
#' @param env a ConnectTask R6 environment created by \link[connectapi.dag]{connect_task}
#' @param verbose A boolean, when TRUE prints messages to console as the task executes
#'
#' @return The ConnectTask \code{env}, invisibly. Its \code{status} field holds the outcome:
#'   Succeeded, Failed, or Skipped.
#'
#' @examples
#' task0 <- connect_task("task0", simulated = TRUE)
#' task_run(task0)
#' task0
#' @export

task_run <- function(env, verbose = FALSE) {
  stopifnot(inherits(env, "ConnectTask"), is.logical(verbose))
  env$execute(verbose)
}
