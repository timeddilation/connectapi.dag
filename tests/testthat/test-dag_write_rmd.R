test_that("file has no default, so nothing is written to the working directory", {
  dag0 <- connect_dag(name = "foo")

  expect_error(dag_write_rmd(dag0), "file")
})

test_that("file must be a single path", {
  dag0 <- connect_dag(name = "foo")

  expect_error(dag_write_rmd(dag0, file = c("a.Rmd", "b.Rmd")))
  expect_error(dag_write_rmd(dag0, file = 1))
})

test_that("env must be a ConnectDAG", {
  expect_error(dag_write_rmd("foo", file = tempfile(fileext = ".Rmd")))
})

test_that("the Rmd reads the pin named by pin_name", {
  board <- local_temp_connect_board()
  task0 <- sim_task("task0")
  task1 <- sim_task("task1")
  task0 |> set_downstream(task1)
  pinned <- connect_dag(task0, task1, name = "pinned_dag")
  suppressMessages(dag_write_connect_pin(pinned))

  other <- connect_dag(name = "other_dag")
  file <- tempfile(fileext = ".Rmd")
  on.exit(unlink(file), add = TRUE)
  dag_write_rmd(other, pin_name = "pinned_dag", file = file)

  rmd <- readLines(file)
  expect_true(any(grepl('name = "pinned_dag"', rmd, fixed = TRUE)))
  expect_false(any(grepl('name = "other_dag"', rmd, fixed = TRUE)))
})

test_that("the Rmd reads the pin by its full name on a Connect board", {
  local_mocked_bindings(
    board_connect = function(...) {
      structure(list(account = "alice"), class = c("pins_board_connect", "pins_board"))
    },
    pin_exists = function(board, name, ...) name == "alice/my_dag",
    .package = "pins"
  )
  dag0 <- connect_dag(name = "my_dag")
  file <- tempfile(fileext = ".Rmd")
  on.exit(unlink(file), add = TRUE)

  dag_write_rmd(dag0, file = file)

  expect_true(any(grepl('name = "alice/my_dag"', readLines(file), fixed = TRUE)))
})

test_that("dag_write_rmd stops when the pin does not exist", {
  local_temp_connect_board()
  dag0 <- connect_dag(name = "never_pinned")

  expect_error(
    dag_write_rmd(dag0, file = tempfile(fileext = ".Rmd")),
    "No pin found"
  )
})
