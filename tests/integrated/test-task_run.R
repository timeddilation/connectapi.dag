test_that("task_run renders the content", {
  task <- connect_task(probe_guids$ok)
  task_run(task)

  expect_equal(task$status, "Succeeded")
  expect_match(task$poll_output, "Job completed")
})

test_that("task_run marks a failed render as Failed and keeps its log", {
  task <- connect_task(probe_guids$fail)
  task_run(task)

  expect_equal(task$status, "Failed")
  expect_match(task$poll_output, "rendering exited abnormally")
})

test_that("a task uses the key in the variable named by api_key_env", {
  withr::local_envvar(CONNECTAPI_DAG_OTHER_KEY = Sys.getenv("CONNECT_API_KEY"))
  task <- connect_task(probe_guids$ok, api_key_env = "CONNECTAPI_DAG_OTHER_KEY")

  withr::local_envvar(CONNECT_API_KEY = NA)
  task_run(task)

  expect_equal(task$status, "Succeeded")
})

test_that("task_run stops with the variable's name when the key is not set", {
  task <- connect_task(probe_guids$ok)

  withr::local_envvar(CONNECT_API_KEY = NA)

  expect_error(task_run(task), "CONNECT_API_KEY")
  expect_equal(task$status, "Pending")
})
