#' Creates a new ConnectTask object
#'
#' @description
#' This function generates an R6 class for a ConnectTask object.
#' The object then has methods to add dependency and dependent tasks.
#' Once tasks are added to a ConnectDAG they may be executed.
#'
#' @details
#' You can make other tasks dependency tasks by using \link[connectapi.dag]{set_upstream}.
#' To make other tasks dependents, use \link[connectapi.dag]{set_downstream}.
#'
#' Trigger rules allow you to define conditions of upstream tasks required in order to execute the task.
#' By default, `all_success` is used, requiring all upstream tasks to complete evaluation successfully in order to execute.
#' If a task does not meet its trigger rule requirement, the task will be skipped.
#'
#' All task trigger rules evaluate their immediate upstream tasks.
#' For tasks further upstream of the immediate upstream tasks and their statuses are not considered.
#'
#' The following trigger rules are available:
#' \describe{
#'  \item{\code{all_success}}{All upstream tasks executed successfully.}
#'  \item{\code{all_failed}}{All upstream tasks failed during execution.}
#'  \item{\code{all_skipped}}{All upstream tasks skipped execution.}
#'  \item{\code{all_done}}{All upstream tasks completed evaluation. This includes skipped tasks.}
#'  \item{\code{one_success}}{At least one upstream task executed successfully.}
#'  \item{\code{one_failed}}{At least one upstream task failed during execution.}
#'  \item{\code{one_done}}{At least one upstream task completed evaluation. This includes skipped tasks.}
#'  \item{\code{none_failed}}{No upstream tasks failed. All other upstream tasks completed evaluation.}
#'  \item{\code{none_skipped}}{No upstream tasks skipped. All other upstream tasks completed evaluation.}
#'  \item{\code{always}}{Task will always run regardless of upstream task statuses.}
#' }
#'
#' The content must be something Posit Connect renders: an R Markdown,
#' Quarto or Jupyter document. \code{connect_task()} stops with an error for
#' other content, such as an API, a Shiny app or static HTML, so it can never
#' be added to a DAG.
#'
#' The task stores \code{server} and the name in \code{api_key_env}, never the API key.
#' The key is read from that environment variable each time the task calls
#' Posit Connect, so a task saved with \link[base]{saveRDS} or
#' \link[connectapi.dag]{dag_write_connect_pin} holds no credentials. The
#' variable must be set in every session that runs the task.
#'
#' @param guid A scalar character of the guid for the content deployed to Posit Connect
#' @param trigger_rule A scalar character that defines state of dependency (upstream) tasks must be in to execute. See details.
#' @param server The URL for accessing Posit Connect. Defaults to environment variable CONNECT_SERVER
#' @param api_key_env The name of the environment variable that holds the API
#'   key for \code{server}. Defaults to "CONNECT_API_KEY". Give the name, not the key.
#' @param prefix The prefix used to determine the default \code{server} and
#'   \code{api_key_env}. With \code{prefix = "CONNECT_STAGING"}, the server is read from
#'   CONNECT_STAGING_SERVER and the key from CONNECT_STAGING_API_KEY.
#' @param simulated A simulated connect task does not validate with a connect server nor executes any connect jobs
#'
#' @return A ConnectTask R6 Environment
#'
#' @examples
#' task0 <- connect_task("task1", trigger_rule = "all_done", simulated = TRUE)
#' task0
#'
#' @export

connect_task <- function(
    guid,
    trigger_rule = trigger_options,
    server = Sys.getenv(paste0(prefix, "_SERVER"), NA_character_),
    api_key_env = paste0(prefix, "_API_KEY"),
    prefix = "CONNECT",
    simulated = FALSE
) {
  # validate params
  stopifnot(
    is.character(guid),
    is.character(trigger_rule),
    is.character(api_key_env),
    length(api_key_env) == 1,
    !is.na(api_key_env),
    nzchar(api_key_env),
    is.logical(simulated)
  )
  trigger_rule <- match.arg(trigger_rule, trigger_options)
  # if simulating, do not create a connection to the server
  if (simulated) return(SimTask$new(guid, trigger_rule, fail_prob = 0))
  # create task
  return(ConnectTask$new(guid, trigger_rule, server, api_key_env))
}
