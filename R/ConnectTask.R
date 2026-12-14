#' Class representing a Task published to Connect
#'
#' @name ConnectTask
#'
#' @section Usage:
#' \preformatted{
#' task <- ConnectTask$new(
#'   guid = "1f6c9a82-0177-47fa-a27c-be090b39dca7",
#'   trigger_rule = "always",
#'   server = Sys.getenv("CONNECT_SERVER"),
#'   api_key_env = "CONNECT_API_KEY"
#' )
#' task$execute()
#' }
#'
#' @section Details:
#'
#' This class validates a published content item on Posit Connect,
#' and allows the user to render the item programmatically.
#' Additionally, other tasks may be set as dependencies or dependents
#' for the purposes of creating a DAG.
#'
#' The task stores the server URL and the name of the environment variable
#' that holds the API key, never the key itself. Each call to Connect reads the
#' key from that variable, so a task that is saved or pinned holds no
#' credentials, and the variable must be set wherever the task runs.
#'
#' @return An \link[R6]{R6Class} generator. \code{ConnectTask$new()} returns a new
#'   ConnectTask object. Most users create one with \link[connectapi.dag]{connect_task} instead.
#'
#' @importFrom R6 R6Class
#' @importFrom connectapi content_item
#' @importFrom connectapi Connect
#' @importFrom connectapi get_variant_default
#' @importFrom connectapi variant_render
#' @importFrom igraph graph_from_data_frame
#' @importFrom igraph layout_as_tree
#' @importFrom purrr pluck
#'
#' @family R6 classes
#' @export

ConnectTask <- R6::R6Class(
  "ConnectTask",
  public = list(
    #' @field guid The guid of the content item published to Connect
    guid = NA_character_,
    #' @field name The name of the ContentItem on Connect
    name = NA_character_,
    #' @field status The status of this task. Possible statuses: Pending, Running, Succeeded, Failed, Skipped
    status = NA_character_,
    #' @field trigger_rule The rule for when to run this task. See \link[connectapi.dag]{connect_task} for details
    trigger_rule = NA_character_,
    #' @field upstream_tasks A list of ConnectTask R6 envs that are dependencies for this task
    upstream_tasks = list(),
    #' @field downstream_tasks A list of ConnectTask R6 envs that are dependents of this task
    downstream_tasks = list(),
    #' @field task_graph An igraph object of this task, and its immediate upstream and downstream tasks
    task_graph = NULL,
    #' @field server The URL of the Posit Connect server that hosts the content
    server = NA_character_,
    #' @field api_key_env The name of the environment variable that holds the API key for \code{server}
    api_key_env = NA_character_,
    #' @field app_mode The type of content being rendered on Posit Connect
    app_mode = NA_character_,
    #' @field poll_task_id The task id of the active rendering, cached when the task is dispatched
    poll_task_id = NA_character_,
    #' @field poll_first The log cursor used for incremental render output when polling
    poll_first = 0L,
    #' @field poll_output The accumulated render log output collected while polling
    poll_output = NA_character_,
    #' @field poll_error_count The count of consecutive transient errors encountered while polling
    poll_error_count = 0L,
    #' @field dispatch_time The time the task's render was dispatched, used to enforce task timeouts
    dispatch_time = NA,

    #' @description Initializes a new ConnectTask
    #' @param guid A scalar character of the guid for the content deployed to Posit Connect
    #' @param trigger_rule A scalar character that defines state of dependency (upstream) tasks must be in to execute
    #' @param server The URL of the Posit Connect server
    #' @param api_key_env The name of the environment variable that holds the API key for \code{server}
    initialize = function(guid, trigger_rule = "all_success", server, api_key_env = "CONNECT_API_KEY") {
      trigger_rule <- match.arg(trigger_rule, trigger_options)

      self$guid <- guid
      self$status <- "Pending"
      self$trigger_rule <- trigger_rule
      self$server <- server
      self$api_key_env <- api_key_env

      client <- self$connect_client()
      content_item <- tryCatch(
        connectapi::content_item(client, self$guid),
        error = function(e) stop(paste(
          "Could not locate a content with guid", self$guid,
          "on server", self$server,
          "\n", e
        ))
      )

      self$app_mode <- content_item$content$app_mode
      known_valid_app_modes <- c("jupyter-static", "rmd-static", "quarto-static")

      if (!self$app_mode %in% known_valid_app_modes) {
        warning(paste0(
          "This content's app_mode `", self$app_mode, "` ",
          "is not in the known list of apps that can be rendered. ",
          "You may not be able to run this task. ",
          "If this warning is being raised in a valid scenario, ",
          "please submit an issue on github. ",
          "https://github.com/timeddilation/connectapi.dag/issues", "\n"
        ))
      }

      self$name <- content_item$content$title
    },

    #' @description
        #' Creates a \code{connectapi} Connect client for this task's server.
        #'
        #' The API key is read from the environment variable named by
        #' \code{api_key_env} on every call, and the client is not kept, so the
        #' task never holds the key. Creating the client sends no request.
        #' An error is raised if the variable is not set.
    #' @return A Connect R6 object from \code{connectapi}
    connect_client = function() {
      new_connect_client(self$server, self$api_key_env)
    },

    #' @description Displays summary of environment in console.
    print = function() {
      cat("ConnectTask: \n")
      cat("  GUID:", self$guid, "\n")
      cat("  Name:", self$name, "\n")
      cat("  Trigger Rule:", self$trigger_rule, "\n")
      cat("  App Mode:", self$app_mode, "\n")
      cat("  Status:", self$status, "\n")
      cat("  Upstream Tasks:", length(self$upstream_tasks), "\n")
      cat("  Downstream Tasks:", length(self$downstream_tasks), "\n")

      invisible(self)
    },

    #' @description Resets the task to an initial state, read to be executed
    reset = function() {
      self$status <- "Pending"
      self$poll_task_id <- NA_character_
      self$poll_first <- 0L
      self$poll_output <- NA_character_
      self$poll_error_count <- 0L
      self$dispatch_time <- NA

      invisible(self)
    },

    #' @description
        #' Makes a single-row data.frame of this Task's details.
        #' Used by the ConnectDAG to create a data.frame of all linked tasks.
    df_row = function() {
      data.frame(
        guid = self$guid,
        name = self$name,
        status = self$status,
        trigger_rule = self$trigger_rule
      )
    },

    #' @description Sets dependent tasks on this task
    #' @param ... Any number of ConnectTask R6 environments
    set_downstream = function(...) {
      for (task in list(...)) {
        self$link_task(task, "downstream_tasks")
      }

      invisible(self)
    },

    #' @description Sets dependency tasks on this task
    #' @param ... Any number of ConnectTask R6 environments
    set_upstream = function(...) {
      for (task in list(...)) {
        self$link_task(task, "upstream_tasks")
      }

      invisible(self)
    },

    #' @description
        #' Adds a single ConnectTask link either upstream or downstream.
        #' Should not be used directly.
        #' Called internally by the set_upstream and set_downstream methods.
    #' @param task A ConnectTask R6 environment
    #' @param link The type of link to create
    link_task = function(task, link = c("upstream_tasks", "downstream_tasks")) {
      stopifnot(inherits(task, "ConnectTask"))
      link <- match.arg(link)

      if (task$guid %in% self$linked_tasks_attrs("both", "guid")) {
        # Task already linked, cannot link task again
        return(invisible(NULL))
      }

      if (task$guid == self$guid) {
        warning("Cannot reference self as an upstream or downstream task.")
        return(invisible(NULL))
      }

      if (link == "upstream_tasks") {
        self$upstream_tasks <- append(self$upstream_tasks, task)
        task$set_downstream(self)
      } else {
        self$downstream_tasks <- append(self$downstream_tasks, task)
        task$set_upstream(self)
      }

      self$update_task_graph()
    },

    #' @description Re-generates this task's `task_graph` after a task is linked
    update_task_graph = function() {
      downstream_task_guids <-
        self$linked_tasks_attrs("downstream_tasks", "guid") |>
        unlist()

      downstream_tasks_df <-
        if(!is.null(downstream_task_guids)) {
          data.frame(
            source = self$guid,
            target = downstream_task_guids
          )
        } else NULL

      upstream_task_guids <-
        self$linked_tasks_attrs("upstream_tasks", "guid") |>
        unlist()

      upstream_tasks_df <-
        if(!is.null(upstream_task_guids)) {
          data.frame(
            source = upstream_task_guids,
            target = self$guid
          )
        } else NULL

      graph_df <- rbind(downstream_tasks_df, upstream_tasks_df)

      self$task_graph <- igraph::graph_from_data_frame(graph_df)
    },

    #' @description Visualizes this task's `task_graph`
    plot = function() {
      if (inherits(self$task_graph, "igraph"))
        plot(
          self$task_graph,
          layout = igraph::layout_as_tree(self$task_graph),
          vertex.label = graph_vertex_labels(
            self$task_graph,
            c(list(self), self$upstream_tasks, self$downstream_tasks)
          )
        )
      else {
        message("No upstream or downstream tasks to plot")
        return(invisible(NULL))
      }
    },

    #' @description Returns a list of the linked tasks' attributes
    #' @param link They type of link to use to search for tasks
    #' @param task_attr The name of the attribute to return
    linked_tasks_attrs = function(
      link = c("both", "upstream_tasks", "downstream_tasks"),
      task_attr = c("guid", "name", "status")
    ) {
      link <- match.arg(link)
      task_attr <- match.arg(task_attr)

      if (link == "both") {
        task_attrs <- c(
          self$linked_tasks_attrs("upstream_tasks", task_attr),
          self$linked_tasks_attrs("downstream_tasks", task_attr)
        )
      } else {
        task_attrs <-
          lapply(get(link, envir = self), {\(task) purrr::pluck(task, task_attr)})
      }

      return(task_attrs)
    },

    #' @description
        #' Starts the content render on Connect without waiting for it to finish.
        #'
        #' This is the non-blocking half of executing a task. It requests the
        #' default variant and kicks off a render, transitioning the task to the
        #' "Running" status and caching the task id so the render can be polled
        #' later with \code{poll_once()}. Unlike a direct \code{execute()} call,
        #' a render that cannot be started does not raise an error; the task is
        #' marked "Failed" and the error message is captured in \code{poll_output}.
        #' This lets the DAG scheduler dispatch many tasks without one failure
        #' aborting the whole run.
    #' @param verbose Should the task print messages as it executes?
    dispatch = function(verbose = FALSE) {
      if (verbose) message(paste("Starting task", self$name))

      content_item <- connectapi::content_item(self$connect_client(), self$guid)
      variant <-
        connectapi::get_variant_default(content_item) |>
        suppressWarnings()

      tryCatch({
        rendering <- connectapi::variant_render(variant)
        self$poll_task_id <- rendering$get_task()$task_id
        self$dispatch_time <- Sys.time()
        self$status <- "Running"
      }, error = function(e) {
        self$status <- "Failed"
        self$poll_output <- paste(
          self$guid,
          "is not a content item that can render.",
          "Make sure you do not specify an API, Application, or other content item without a render call.",
          conditionMessage(e)
        )
        if (verbose) message(paste("[", self$name, "] Task Failed to dispatch"))
      })

      invisible(self)
    },

    #' @description
        #' Polls the active render once, without blocking on completion.
        #'
        #' Reads the current state of the render directly from Connect, advancing
        #' the log cursor and collecting any new output. When the render finishes,
        #' the task transitions to "Succeeded" (exit code 0) or "Failed".
        #' A render failure reported by Connect is terminal. A thrown error
        #' (e.g. a transient network issue) is not immediately fatal: it
        #' increments \code{poll_error_count}, and the task is only marked "Failed"
        #' after \code{error_threshold} consecutive errors.
    #' @param wait The seconds Connect should hold the request waiting for progress. Defaults to 0 (return immediately).
    #' @param verbose Should the task print render output as it polls?
    #' @param error_threshold Consecutive transient poll errors tolerated before the task is failed.
    poll_once = function(wait = 0, verbose = FALSE, error_threshold = 3L) {
      task_data <- tryCatch(
        self$connect_client()$task(
          self$poll_task_id,
          first = self$poll_first,
          wait = wait
        ),
        error = function(e) e
      )

      if (inherits(task_data, "error")) {
        self$poll_error_count <- self$poll_error_count + 1L
        if (self$poll_error_count >= error_threshold) {
          self$status <- "Failed"
          self$poll_output <- paste(
            c(self$poll_output, conditionMessage(task_data)),
            collapse = "\n"
          )
          if (verbose) message(paste0("[", self$name, "] Task Failed"))
        }
        return(invisible(self))
      }

      self$poll_error_count <- 0L
      self$poll_first <- task_data[["last"]]

      new_output <- unlist(task_data[["output"]])
      if (length(new_output) > 0) {
        self$poll_output <- paste(
          c(if (!is.na(self$poll_output)) self$poll_output, new_output),
          collapse = "\n"
        )
        if (verbose) {
          for (line in new_output) message(paste0("[", self$name, "] ", line))
        }
      }

      if (isTRUE(task_data[["finished"]])) {
        if (task_data[["code"]] == 0) {
          self$status <- "Succeeded"
          if (verbose) message(paste0("[", self$name, "] Task Succeeded"))
        } else {
          self$status <- "Failed"
          if (verbose) message(paste0("[", self$name, "] Task Failed"))
        }
      }

      invisible(self)
    },

    #' @description
        #' Executes a ConnectTask on a remote Connect Server, blocking until it finishes.
        #'
        #' This is a convenience wrapper used for running a single task on its own
        #' (e.g. via \link[connectapi.dag]{task_run}). It evaluates the trigger
        #' rule, dispatches the render, then polls until the task reaches a
        #' terminal status. The DAG scheduler does not use this method; it drives
        #' \code{dispatch()} and \code{poll_once()} directly so independent tasks
        #' can run concurrently.
    #' @param verbose Should the task print messages as it executes?
    execute = function(verbose = FALSE) {
      if (!self$can_run()) {
        self$status <- "Skipped"
        if (verbose) message("Task Skipped")
        return(invisible(self))
      }

      self$dispatch(verbose)

      while (!self$status %in% terminal_statuses) {
        self$poll_once(wait = 1, verbose = verbose)
      }

      invisible(self)
    },

    #' @description Returns a logical indicating if this task can run based on the `trigger_rule`
    can_run = function() {
      if (length(self$upstream_tasks) == 0) return(TRUE)

      upstream_statuses <-
        self$linked_tasks_attrs("upstream_tasks", "status") |>
        unlist()

      switch (self$trigger_rule,
        all_success = all(upstream_statuses == "Succeeded"),
        all_failed = all(upstream_statuses == "Failed"),
        all_done = all(upstream_statuses %in% terminal_statuses),
        all_skipped = all(upstream_statuses == "Skipped"),

        one_success = any(upstream_statuses == "Succeeded"),
        one_failed = any(upstream_statuses == "Failed"),
        one_done = any(upstream_statuses %in% terminal_statuses),

        none_failed = all(upstream_statuses %in% c("Succeeded", "Skipped")),
        none_skipped = all(upstream_statuses %in% c("Succeeded", "Failed")),
        always = TRUE
      )
    }
  )
)
