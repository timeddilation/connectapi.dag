test_that("labels are task names in vertex order", {
  task0 <- sim_task("extract", fail_prob = 0)
  task1 <- sim_task("transform", fail_prob = 0)
  task2 <- sim_task("load", fail_prob = 0)
  task1 |>
    set_upstream(task0) |>
    set_downstream(task2)

  dag0 <- connect_dag(task2, task0, task1) |> dag_validate(verbose = FALSE)
  graph_guids <- names(igraph::V(dag0$dag_graph))

  labels <- graph_vertex_labels(dag0$dag_graph, dag0$tasks)

  expect_length(labels, 3)
  expect_equal(labels, sub("^simulated_", "", graph_guids))
})

test_that("a vertex with no matching task is labelled with its GUID", {
  task0 <- sim_task("task0", fail_prob = 0)
  task1 <- sim_task("task1", fail_prob = 0)
  task0 |> set_downstream(task1)

  labels <- graph_vertex_labels(task0$task_graph, list(task0))

  expect_setequal(labels, c("task0", "simulated_task1"))
})

test_that("a task with no name is labelled with its GUID", {
  task0 <- sim_task("task0", fail_prob = 0)
  task1 <- sim_task("task1", fail_prob = 0)
  task0 |> set_downstream(task1)
  task1$name <- NA_character_

  labels <- graph_vertex_labels(task0$task_graph, list(task0, task1))

  expect_setequal(labels, c("task0", "simulated_task1"))
})

test_that("an empty task list labels every vertex with its GUID", {
  task0 <- sim_task("task0", fail_prob = 0)
  task1 <- sim_task("task1", fail_prob = 0)
  task0 |> set_downstream(task1)

  labels <- graph_vertex_labels(task0$task_graph, list())

  expect_setequal(labels, c("simulated_task0", "simulated_task1"))
})

test_that("static DAG and task plots draw with task names", {
  task0 <- sim_task("task0", fail_prob = 0)
  task1 <- sim_task("task1", fail_prob = 0)
  task0 |> set_downstream(task1)
  dag0 <- connect_dag(task0, task1)

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_no_error(plot(dag0, plotly = FALSE))
  expect_no_error(plot(task0))
})
