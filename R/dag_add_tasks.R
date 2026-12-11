#' Add Tasks to a DAG
#'
#' Adds ConnectTask environments to an existing ConnectDAG
#'
#' @param env A ConnectDAG R6 environment created by \link[connectapi.dag]{connect_dag}
#' @param ... Any number of ConnectTask R6 environments created by \link[connectapi.dag]{connect_task}
#'
#' @return The ConnectDAG \code{env}, invisibly. It is modified in place, so calls can be chained with the pipe.
#'
#' @examples
#' task0 <- connect_task("task0", simulated = TRUE)
#' task1 <- connect_task("task1", simulated = TRUE)
#' task0 |> set_downstream(task1)
#'
#' my_dag <-
#'   connect_dag() |>
#'   dag_add_tasks(task0, task1)
#'
#' my_dag
#' @export

dag_add_tasks <- function(env, ...) {
  stopifnot(inherits(env, "ConnectDAG"))

  env$add_tasks(...)
}
