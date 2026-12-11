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
