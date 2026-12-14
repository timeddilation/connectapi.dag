test_that("each setter changes its field and returns the DAG invisibly", {
  dag0 <- connect_dag(name = "settings")

  expect_invisible(out <- dag_set_max_concurrent(dag0, 3))
  expect_identical(out, dag0)
  expect_identical(dag0$max_concurrent, 3L)

  expect_invisible(out <- dag_set_task_timeout(dag0, 600))
  expect_identical(out, dag0)
  expect_identical(dag0$task_timeout, 600)

  expect_invisible(out <- dag_set_dag_timeout(dag0, 3600))
  expect_identical(out, dag0)
  expect_identical(dag0$dag_timeout, 3600)

  expect_invisible(out <- dag_set_poll_interval(dag0, 0.5))
  expect_identical(out, dag0)
  expect_identical(dag0$poll_interval, 0.5)
})

test_that("setters chain with the pipe", {
  dag0 <-
    connect_dag(name = "chained") |>
    dag_set_max_concurrent(2) |>
    dag_set_task_timeout(60) |>
    dag_set_dag_timeout(120) |>
    dag_set_poll_interval(2)

  expect_identical(dag0$max_concurrent, 2L)
  expect_identical(dag0$task_timeout, 60)
  expect_identical(dag0$dag_timeout, 120)
  expect_identical(dag0$poll_interval, 2)
})

test_that("NA turns off the task and DAG timeouts", {
  dag0 <-
    connect_dag(name = "no_timeouts") |>
    dag_set_task_timeout(60) |>
    dag_set_dag_timeout(120)

  dag_set_task_timeout(dag0, NA)
  dag_set_dag_timeout(dag0, NA_real_)

  expect_identical(dag0$task_timeout, NA_real_)
  expect_identical(dag0$dag_timeout, NA_real_)
})

test_that("every setter needs a ConnectDAG", {
  task0 <- sim_task("task0")

  expect_error(dag_set_max_concurrent(task0, 2))
  expect_error(dag_set_task_timeout("dag", 60))
  expect_error(dag_set_dag_timeout(list(), 60))
  expect_error(dag_set_poll_interval(NULL, 1))
})

test_that("max_concurrent must be a single number of at least 1", {
  dag0 <- connect_dag(name = "bad_concurrency")

  expect_error(dag_set_max_concurrent(dag0, 0))
  expect_error(dag_set_max_concurrent(dag0, -1))
  expect_error(dag_set_max_concurrent(dag0, "2"))
  expect_error(dag_set_max_concurrent(dag0, c(1, 2)))
  expect_identical(dag0$max_concurrent, 1L)
})

test_that("timeouts must be a single positive number or NA", {
  dag0 <- connect_dag(name = "bad_timeouts")

  for (setter in list(dag_set_task_timeout, dag_set_dag_timeout)) {
    expect_error(setter(dag0, 0))
    expect_error(setter(dag0, -5))
    expect_error(setter(dag0, "60"))
    expect_error(setter(dag0, c(60, 120)))
  }

  expect_identical(dag0$task_timeout, NA_real_)
  expect_identical(dag0$dag_timeout, NA_real_)
})

test_that("the poll interval must be a single positive number", {
  dag0 <- connect_dag(name = "bad_interval")

  expect_error(dag_set_poll_interval(dag0, 0))
  expect_error(dag_set_poll_interval(dag0, -1))
  expect_error(dag_set_poll_interval(dag0, NA))
  expect_error(dag_set_poll_interval(dag0, "1"))
  expect_error(dag_set_poll_interval(dag0, c(1, 2)))
  expect_identical(dag0$poll_interval, 1)
})

test_that("the DAG timeout set through the wrapper stops a long run", {
  task0 <- sim_task("task0", fail_prob = 0, sim_duration = 1000)
  task1 <- sim_task("task1", fail_prob = 0)
  task0 |> set_downstream(task1)

  dag0 <-
    connect_dag(task0, task1, name = "dag_timeout") |>
    dag_set_poll_interval(0.01) |>
    dag_set_dag_timeout(0.2)
  dag_run(dag0)

  expect_equal(task0$status, "Failed")
  expect_equal(task1$status, "Pending")
})
