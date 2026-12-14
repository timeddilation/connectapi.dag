test_that("a DAG pinned to Connect has its metadata, holds no key, and runs after reading", {
  first <- connect_task(probe_guids$ok)
  second <- connect_task(probe_guids$ok2)
  first |> set_downstream(second)
  dag <- connect_dag(first, second, name = "integration_pin")

  dag_write_connect_pin(
    dag,
    additional_tags = c("integration", "test"),
    pin_description = "Written by the integration tests"
  ) |>
    suppressMessages()

  board <- pins::board_connect() |> suppressMessages()
  meta <- pins::pin_meta(board, dag$pin_name)
  expect_equal(meta$title, "integration_pin connectapi.dag")
  expect_equal(meta$description, "Written by the integration tests")
  expect_setequal(meta$tags, c("DAG", "integration", "test"))

  pin_file <- pins::pin_download(board, dag$pin_name)
  key <- Sys.getenv("CONNECT_API_KEY")
  expect_length(grepRaw(key, uncompressed_file_bytes(pin_file), fixed = TRUE), 0)

  restored <- pins::pin_read(board, dag$pin_name)
  restored |> dag_reset() |> dag_run()
  expect_true(all(dag_as_df(restored)$status == "Succeeded"))
})

test_that("dag_write_rmd writes the orchestrator for a pinned DAG", {
  first <- connect_task(probe_guids$ok)
  second <- connect_task(probe_guids$ok2)
  first |> set_downstream(second)
  dag <- connect_dag(first, second, name = "integration_rmd")
  dag_write_connect_pin(dag) |> suppressMessages()

  file <- withr::local_tempfile(fileext = ".Rmd")
  dag_write_rmd(dag, file = file) |> suppressMessages()

  rmd <- readLines(file)
  expect_true(any(grepl(dag$pin_name, rmd, fixed = TRUE)))
  expect_true(any(grepl("dag_run()", rmd, fixed = TRUE)))
})

test_that("dag_write_rmd stops when the DAG has no pin", {
  first <- connect_task(probe_guids$ok)
  second <- connect_task(probe_guids$ok2)
  first |> set_downstream(second)
  dag <- connect_dag(first, second, name = "integration_unpinned")

  expect_error(
    dag_write_rmd(dag, file = tempfile(fileext = ".Rmd")) |> suppressMessages(),
    "No pin found"
  )
})
