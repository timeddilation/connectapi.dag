test_that("connect_task reads the content's title and mode from Connect", {
  task <- connect_task(probe_guids$ok)

  expect_equal(task$name, "probe_ok")
  expect_equal(task$app_mode, "quarto-static")
  expect_equal(task$server, Sys.getenv("CONNECT_SERVER"))
  expect_equal(task$api_key_env, "CONNECT_API_KEY")
})

test_that("connect_task stops when the guid is not on the server", {
  expect_error(connect_task(uuid::UUIDgenerate()), "Could not locate a content")
})

test_that("connect_task stops when the key is not valid", {
  withr::local_envvar(CONNECTAPI_DAG_BAD_KEY = "not-a-valid-key")

  expect_error(
    connect_task(probe_guids$ok, api_key_env = "CONNECTAPI_DAG_BAD_KEY"),
    "Could not locate a content"
  )
})

test_that("a task holds no API key", {
  task <- connect_task(probe_guids$ok)
  key <- Sys.getenv("CONNECT_API_KEY")

  expect_length(grepRaw(key, serialize(task, NULL), fixed = TRUE), 0)
})
