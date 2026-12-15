#' Save a DAG as a Pin to Posit Connect
#'
#' @description
#' Uses the `pins` package to save the DAG to a Connect Board.
#' Pinned DAGs can be easily loaded and run by scheduled jobs.
#'
#' @details
#' Once you have created a DAG in a local R environment, you will need
#' to save the ConnectDAG R6 environment in a deployed environment (Posit Connect)
#' if you want to schedule it in Posit Connect to run.
#'
#' Once the dag is saved, you can quickly create a deploy-able and schedule-able
#' Rmd file using \link[connectapi.dag]{dag_write_rmd}.
#'
#' After the DAG runs, it can be saved again using this function.
#' By default, this function versions the pin that is written.
#' This allows you to load specific instances of DAG runs, and evaluate how it ran.
#' The versions of the pin serve as an effective log of all DAG run attempts.
#'
#' The pin is written under its full name, including the user name of the
#' API key's owner, for example \code{"alice/my_dag"}. With a short name, pins would
#' look for a pin of that name owned by any user.
#'
#' Since the DAG contains the ConnectTask environments as well,
#' you can see a full snapshot of a DAG run, and all of the task statuses
#' that resulted at the end of the DAG execution.
#'
#' @param env A ConnectDAG R6 environment created by \link[connectapi.dag]{connect_dag}
#' @param additional_tags A character vector of tags to include on the pin.
#'   "DAG" is always applied. Missing and duplicate tags are dropped.
#' @param pin_title The title of the pin, passed to \link[pins]{pin_write}.
#'   Defaults to the DAG's name followed by "connectapi.dag".
#' @param pin_description A description of the pin, passed to
#'   \link[pins]{pin_write}.
#' @param ... arguments passed to \link[pins]{board_connect}
#'
#' @return The full name of the new pin version, invisibly, as returned by
#'   \link[pins]{pin_write}. Called for its side effect of writing the DAG to a
#'   pin board on Posit Connect.
#'
#' @examples
#' task0 <- connect_task("task0", simulated = TRUE)
#' task1 <- connect_task("task1", simulated = TRUE)
#' task0 |> set_downstream(task1)
#'
#' my_dag <- connect_dag(name = "my_dag", task0, task1)
#'
#' # Writing the pin needs a Posit Connect server and an API key, read from the
#' # CONNECT_SERVER and CONNECT_API_KEY environment variables.
#' \dontrun{
#' dag_write_connect_pin(my_dag)
#' }
#'
#' @importFrom pins board_connect
#' @importFrom pins pin_write
#' @export

dag_write_connect_pin <- function(
    env,
    additional_tags = NA_character_,
    pin_title = paste(env$name, "connectapi.dag"),
    pin_description = NA_character_,
    ...
) {
  stopifnot(
    inherits(env, "ConnectDAG"),
    is.character(additional_tags),
    is.character(pin_title),
    length(pin_title) == 1,
    is.character(pin_description),
    length(pin_description) == 1
  )

  dag_tags <- unique(c("DAG", additional_tags[!is.na(additional_tags)]))

  connect_board <- pins::board_connect(...)

  pins::pin_write(
    connect_board,
    env,
    name = qualified_pin_name(connect_board, env$pin_name),
    type = "rds",
    title = pin_title,
    description = pin_description,
    versioned = TRUE,
    tags = dag_tags
  )
}
