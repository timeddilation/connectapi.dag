simple_dag <- function(name = "nightly") {
  task0 <- sim_task("task0", fail_prob = 0)
  task1 <- sim_task("task1", fail_prob = 0)
  task0 |> set_downstream(task1)
  connect_dag(task0, task1, name = name)
}

test_that("the DAG is written to the board under its pin name", {
  board <- local_temp_connect_board()
  dag0 <- simple_dag()

  suppressMessages(dag_write_connect_pin(dag0))

  restored <- pins::pin_read(board, "nightly")
  expect_true(inherits(restored, "ConnectDAG"))
  expect_equal(restored$name, "nightly")
  expect_length(restored$tasks, 2)
})

test_that("pin_title sets the pin's title", {
  board <- local_temp_connect_board()

  suppressMessages(dag_write_connect_pin(simple_dag(), pin_title = "Nightly pipeline"))

  expect_equal(pins::pin_meta(board, "nightly")$title, "Nightly pipeline")
})

test_that("the default title uses the DAG's name, not its pin name", {
  board <- local_temp_connect_board()
  dag0 <- simple_dag(name = "nightly pipeline") |> suppressWarnings()

  suppressMessages(dag_write_connect_pin(dag0))

  expect_equal(dag0$pin_name, "nightly-pipeline")
  expect_equal(
    pins::pin_meta(board, "nightly-pipeline")$title,
    "nightly pipeline connectapi.dag"
  )
})

test_that("pin_description sets the pin's description", {
  board <- local_temp_connect_board()

  suppressMessages(dag_write_connect_pin(simple_dag(), pin_description = "Runs at 2am"))

  expect_equal(pins::pin_meta(board, "nightly")$description, "Runs at 2am")
})

test_that("only the DAG tag is applied by default", {
  board <- local_temp_connect_board()

  suppressMessages(dag_write_connect_pin(simple_dag()))

  expect_equal(pins::pin_meta(board, "nightly")$tags, "DAG")
})

test_that("one additional tag is added after the DAG tag", {
  board <- local_temp_connect_board()

  suppressMessages(dag_write_connect_pin(simple_dag(), additional_tags = "etl"))

  expect_equal(pins::pin_meta(board, "nightly")$tags, c("DAG", "etl"))
})

test_that("several additional tags are all added", {
  board <- local_temp_connect_board()

  suppressMessages(
    dag_write_connect_pin(simple_dag(), additional_tags = c("etl", "nightly", "finance"))
  )

  expect_equal(
    pins::pin_meta(board, "nightly")$tags,
    c("DAG", "etl", "nightly", "finance")
  )
})

test_that("missing and duplicate tags are dropped", {
  board <- local_temp_connect_board()

  suppressMessages(
    dag_write_connect_pin(simple_dag(), additional_tags = c("etl", NA, "DAG", "etl"))
  )

  expect_equal(pins::pin_meta(board, "nightly")$tags, c("DAG", "etl"))
})

test_that("arguments are validated before anything is written", {
  local_temp_connect_board()
  dag0 <- simple_dag()

  expect_error(dag_write_connect_pin("dag0"))
  expect_error(dag_write_connect_pin(dag0, additional_tags = 1))
  expect_error(dag_write_connect_pin(dag0, pin_title = c("a", "b")))
  expect_error(dag_write_connect_pin(dag0, pin_title = 1))
  expect_error(dag_write_connect_pin(dag0, pin_description = c("a", "b")))
})

test_that("a DAG survives an RDS round-trip with its concurrency settings", {
  task0 <- sim_task("task0", fail_prob = 0)
  task1 <- sim_task("task1", fail_prob = 0)
  task0 |> set_downstream(task1)

  dag0 <- connect_dag(task0, task1, name = "round_trip", max_concurrent = 3)
  dag0$set_task_timeout(120)
  dag_run(dag0)

  rds_path <- tempfile(fileext = ".rds")
  on.exit(unlink(rds_path), add = TRUE)
  saveRDS(dag0, rds_path)
  restored <- readRDS(rds_path)

  expect_equal(restored$max_concurrent, 3L)
  expect_equal(restored$task_timeout, 120)
  expect_true(restored$is_complete)

  # a restored DAG resets cleanly and can run again
  dag_reset(restored)
  expect_false(restored$is_complete)
  expect_equal(restored$max_concurrent, 3L)
  expect_true(all(vapply(restored$tasks, {\(task) task$poll_first}, integer(1)) == 0L))

  dag_run(restored)
  statuses <- vapply(restored$tasks, {\(task) task$status}, character(1))
  expect_true(all(statuses == "Succeeded"))
})

test_that("the pin is written under its full name on a Connect board", {
  task0 <- sim_task("task0")
  task1 <- sim_task("task1")
  task0 |> set_downstream(task1)
  dag0 <- connect_dag(task0, task1, name = "full_name")

  written_name <- NULL
  local_mocked_bindings(
    board_connect = function(...) {
      structure(list(account = "alice"), class = c("pins_board_connect", "pins_board"))
    },
    pin_write = function(board, x, name, ...) written_name <<- name,
    .package = "pins"
  )

  dag_write_connect_pin(dag0)

  expect_equal(written_name, "alice/full_name")
})
