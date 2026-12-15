#' Set the name of a DAG
#'
#' DAG names are used as identifiers for the DAG when using pins.
#'
#' @param env A ConnectDAG R6 environment created by \link[connectapi.dag]{connect_dag}
#' @param name A scalar character of the name you want to set for the DAG
#'
#' @return The ConnectDAG \code{env}, invisibly. It is modified in place, so calls can be chained with the pipe.
#'
#' @examples
#' my_dag <-
#'   connect_dag() |>
#'   dag_set_name("My Awesome DAG")
#'
#' my_dag
#' @export

dag_set_name <- function(env, name) {
  stopifnot(inherits(env, "ConnectDAG"))
  env$set_name(name)
}
