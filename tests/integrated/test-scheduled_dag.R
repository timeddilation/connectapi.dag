test_that("Connect runs a pinned DAG from its dag_write_rmd() document and pins each run", {
  first <- connect_task(probe_guids$ok)
  second <- connect_task(probe_guids$ok2)
  first |> set_downstream(second)
  dag <- connect_dag(first, second, name = "integration_scheduled")
  use_container_address(dag)
  dag_write_connect_pin(dag) |> suppressMessages()

  board <- pins::board_connect() |> suppressMessages()
  pin_name <- paste0(board$account, "/", dag$pin_name)
  expect_equal(nrow(pins::pin_versions(board, pin_name)), 1)

  orchestrator <- deploy_orchestrator(client, dag, "orchestrator_scheduled")

  expect_equal(nrow(pins::pin_versions(board, pin_name)), 2)
  first_run <- pins::pin_read(board, pin_name)
  expect_true(first_run$is_complete)
  expect_true(all(dag_as_df(first_run)$status == "Succeeded"))

  rerender(client, orchestrator)

  expect_equal(nrow(pins::pin_versions(board, pin_name)), 3)
  second_run <- pins::pin_read(board, pin_name)
  expect_true(second_run$is_complete)
  expect_true(all(dag_as_df(second_run)$status == "Succeeded"))
  expect_false(identical(second_run$run_id, first_run$run_id))

  pin_file <- pins::pin_download(board, pin_name)
  key <- Sys.getenv("CONNECT_API_KEY")
  expect_length(grepRaw(key, uncompressed_file_bytes(pin_file), fixed = TRUE), 0)
})

test_that("a scheduled run records failed and skipped tasks in the pin", {
  extract <- connect_task(probe_guids$ok3)
  transform <- connect_task(probe_guids$fail)
  report <- connect_task(probe_guids$ok2)
  extract |> set_downstream(transform)
  transform |> set_downstream(report)
  dag <- connect_dag(extract, transform, report, name = "integration_scheduled_failure")
  use_container_address(dag)
  dag_write_connect_pin(dag) |> suppressMessages()

  deploy_orchestrator(client, dag, "orchestrator_failure")

  board <- pins::board_connect() |> suppressMessages()
  run <- pins::pin_read(board, paste0(board$account, "/", dag$pin_name))
  statuses <- stats::setNames(dag_as_df(run)$status, dag_as_df(run)$name)
  expect_equal(statuses[["probe_ok3"]], "Succeeded")
  expect_equal(statuses[["probe_fail"]], "Failed")
  expect_equal(statuses[["probe_ok2"]], "Skipped")
})
