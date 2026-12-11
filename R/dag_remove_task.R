#' Remove a task from a DAG
#'
#' Removes a specified ConnectTask environment from a ConnectDAG environment.
#'
#' @param env A ConnectDAG R6 environment created by \link[connectapi.dag]{connect_dag}
#' @param task A ConnectTask R6 environment created by \link[connectapi.dag]{connect_task}
#'
#' @return The ConnectDAG \code{env}, invisibly. It is modified in place, so calls can be chained with the pipe.
#'   A warning is raised if \code{task} is not part of the DAG.
#'
#' @examples
#' task0 <- connect_task("task0", simulated = TRUE)
#' task1 <- connect_task("task1", simulated = TRUE)
#'
#' my_dag <-
#'   connect_dag() |>
#'   dag_add_tasks(task0, task1)
#'
#' my_dag |> dag_remove_task(task1)
#' my_dag$tasks
#' @export

dag_remove_task <- function(env, task) {
  stopifnot(inherits(env, "ConnectDAG"))
  env$remove_task(task)
}
