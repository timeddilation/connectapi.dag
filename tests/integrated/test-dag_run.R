test_that("a DAG skips after a failure and runs its one_failed alert", {
  extract <- connect_task(probe_guids$ok)
  transform <- connect_task(probe_guids$fail)
  report <- connect_task(probe_guids$ok2)
  alert <- connect_task(probe_guids$ok3, trigger_rule = "one_failed")

  extract |> set_downstream(transform)
  transform |> set_downstream(report, alert)

  dag <- connect_dag(extract, transform, report, alert, name = "integration_failure")
  expect_no_warning(dag_run(dag))

  statuses <- stats::setNames(dag_as_df(dag)$status, dag_as_df(dag)$name)
  expect_equal(statuses[["probe_ok"]], "Succeeded")
  expect_equal(statuses[["probe_fail"]], "Failed")
  expect_equal(statuses[["probe_ok2"]], "Skipped")
  expect_equal(statuses[["probe_ok3"]], "Succeeded")
  expect_true(dag$is_complete)
})

test_that("independent tasks render on Connect at the same time", {
  start <- connect_task(probe_guids$ok)
  slow_a <- connect_task(probe_guids$slow_a)
  slow_b <- connect_task(probe_guids$slow_b)
  start |> set_downstream(slow_a, slow_b)

  dag <- connect_dag(start, slow_a, slow_b, name = "integration_concurrency", max_concurrent = 2L)
  dag_run(dag)

  expect_equal(slow_a$status, "Succeeded")
  expect_equal(slow_b$status, "Succeeded")

  dispatch_gap <- abs(as.numeric(difftime(slow_a$dispatch_time, slow_b$dispatch_time, units = "secs")))
  expect_lt(dispatch_gap, 3)

  # Each slow task sleeps 8 seconds. Run one after the other, they need at least 16.
  slow_elapsed <- as.numeric(difftime(dag$run_end, min(slow_a$dispatch_time, slow_b$dispatch_time), units = "secs"))
  expect_lt(slow_elapsed, 16)
})

test_that("a task that runs past the task timeout is failed", {
  start <- connect_task(probe_guids$ok)
  stuck <- connect_task(probe_guids$stuck)
  start |> set_downstream(stuck)

  dag <- connect_dag(start, stuck, name = "integration_timeout")
  dag_set_task_timeout(dag, 5)

  dag_run(dag)

  expect_equal(start$status, "Succeeded")
  expect_equal(stuck$status, "Failed")
  stuck_elapsed <- as.numeric(difftime(dag$run_end, stuck$dispatch_time, units = "secs"))
  expect_lt(stuck_elapsed, 30)
})
