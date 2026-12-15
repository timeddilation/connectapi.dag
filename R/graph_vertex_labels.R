#' Label graph vertices with task names
#'
#' Task graphs use task GUIDs as vertex names, which are unreadable as plot
#' labels. This maps each vertex to the name of the matching task.
#'
#' @param graph An igraph object whose vertex names are task GUIDs.
#' @param tasks A list of ConnectTask R6 objects to take names from.
#'
#' @return A character vector of labels, one per vertex in vertex order. A
#'   vertex with no matching task in \code{tasks}, or whose task has no name,
#'   is labelled with its GUID.
#' @noRd
graph_vertex_labels <- function(graph, tasks) {
  guids <- names(igraph::V(graph))
  task_names <- vapply(tasks, function(task) task$name, character(1))
  names(task_names) <- vapply(tasks, function(task) task$guid, character(1))

  labels <- unname(task_names[guids])
  ifelse(is.na(labels), guids, labels)
}
