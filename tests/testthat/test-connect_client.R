fake_content_item <- function(client, guid, app_mode = "rmd-static") {
  force(client)
  connectapi::Content$new(
    suppressMessages(connectapi::Connect$new("http://connect.invalid", "fake-key")),
    list(guid = guid, title = paste("Title of", guid), app_mode = app_mode)
  )
}

uncompressed_file_bytes <- function(path) {
  con <- gzfile(path, "rb")
  on.exit(close(con), add = TRUE)
  readBin(con, "raw", 1e7)
}

test_that("new_connect_client reads the key from the named variable", {
  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-one")
  on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)

  client <- new_connect_client("http://connect.invalid", "CONNECTAPI_DAG_TEST_KEY")

  expect_true(inherits(client, "Connect"))
  expect_equal(client$server, "http://connect.invalid")
  expect_equal(client$api_key, "key-one")
})

test_that("new_connect_client names the variable when it is not set", {
  Sys.unsetenv("CONNECTAPI_DAG_TEST_UNSET_KEY")

  expect_error(
    new_connect_client("http://connect.invalid", "CONNECTAPI_DAG_TEST_UNSET_KEY"),
    "CONNECTAPI_DAG_TEST_UNSET_KEY"
  )
})

test_that("new_connect_client needs a server", {
  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-one")
  on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)

  expect_error(new_connect_client(NA_character_, "CONNECTAPI_DAG_TEST_KEY"), "server")
  expect_error(new_connect_client("", "CONNECTAPI_DAG_TEST_KEY"), "server")
})

test_that("connect_task fails before any request when the key variable is unset", {
  Sys.unsetenv("CONNECTAPI_DAG_TEST_UNSET_KEY")
  local_mocked_bindings(
    content_item = function(...) stop("should not be called"),
    .package = "connectapi"
  )

  expect_error(
    connect_task(
      "guid-0",
      server = "http://connect.invalid",
      api_key_env = "CONNECTAPI_DAG_TEST_UNSET_KEY"
    ),
    "CONNECTAPI_DAG_TEST_UNSET_KEY"
  )
})

test_that("a task stores the server and variable name, and takes name and mode from Connect", {
  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-one")
  on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)
  local_mocked_bindings(content_item = fake_content_item, .package = "connectapi")

  task <- connect_task(
    "guid-0",
    server = "http://connect.invalid",
    api_key_env = "CONNECTAPI_DAG_TEST_KEY"
  )

  expect_equal(task$server, "http://connect.invalid")
  expect_equal(task$api_key_env, "CONNECTAPI_DAG_TEST_KEY")
  expect_equal(task$name, "Title of guid-0")
  expect_equal(task$app_mode, "rmd-static")
})

test_that("prefix sets both the default server and the default key variable", {
  Sys.setenv(
    CONNECTAPI_DAG_ALT_SERVER = "http://alt.invalid",
    CONNECTAPI_DAG_ALT_API_KEY = "alt-key"
  )
  on.exit(Sys.unsetenv(c("CONNECTAPI_DAG_ALT_SERVER", "CONNECTAPI_DAG_ALT_API_KEY")), add = TRUE)
  local_mocked_bindings(content_item = fake_content_item, .package = "connectapi")

  task <- connect_task("guid-0", prefix = "CONNECTAPI_DAG_ALT")

  expect_equal(task$server, "http://alt.invalid")
  expect_equal(task$api_key_env, "CONNECTAPI_DAG_ALT_API_KEY")
  expect_equal(task$connect_client()$api_key, "alt-key")
})

test_that("a saved task, DAG and pin contain no API key", {
  secret <- "SECRET-TEST-KEY-9f2c41"
  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = secret)
  on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)
  local_mocked_bindings(content_item = fake_content_item, .package = "connectapi")

  task0 <- connect_task("guid-0", server = "http://connect.invalid", api_key_env = "CONNECTAPI_DAG_TEST_KEY")
  task1 <- connect_task("guid-1", server = "http://connect.invalid", api_key_env = "CONNECTAPI_DAG_TEST_KEY")
  task0 |> set_downstream(task1)
  dag0 <- connect_dag(task0, task1, name = "keyless")

  expect_length(grepRaw(secret, serialize(task0, NULL)), 0)
  expect_length(grepRaw(secret, serialize(dag0, NULL)), 0)

  board <- local_temp_connect_board()
  suppressMessages(dag_write_connect_pin(dag0))
  pin_file <- pins::pin_download(board, "keyless")
  expect_length(grepRaw(secret, uncompressed_file_bytes(pin_file)), 0)
})

test_that("the key is read when the client is needed, including after loading", {
  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-one")
  on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)
  local_mocked_bindings(content_item = fake_content_item, .package = "connectapi")

  task <- connect_task("guid-0", server = "http://connect.invalid", api_key_env = "CONNECTAPI_DAG_TEST_KEY")
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  saveRDS(task, path)

  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-two")
  restored <- readRDS(path)

  expect_equal(task$connect_client()$api_key, "key-two")
  expect_equal(restored$connect_client()$api_key, "key-two")

  Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY")
  expect_error(restored$connect_client(), "CONNECTAPI_DAG_TEST_KEY")
})

test_that("dispatch and poll build a client each time from the variable", {
  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-one")
  on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)
  local_mocked_bindings(
    content_item = fake_content_item,
    content_render = function(content) list(get_task = function() list(task_id = "render-1")),
    .package = "connectapi"
  )

  task <- connect_task("guid-0", server = "http://connect.invalid", api_key_env = "CONNECTAPI_DAG_TEST_KEY")

  keys_used <- character()
  local_mocked_bindings(
    new_connect_client = function(server, api_key_env) {
      keys_used <<- c(keys_used, Sys.getenv(api_key_env))
      list(task = function(task_id, first, wait) {
        list(last = 1L, output = list("rendered"), finished = TRUE, code = 0L)
      })
    }
  )

  task$dispatch()
  expect_equal(task$status, "Running")
  expect_equal(task$poll_task_id, "render-1")

  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-two")
  task$poll_once()

  expect_equal(task$status, "Succeeded")
  expect_equal(task$poll_output, "rendered")
  expect_equal(keys_used, c("key-one", "key-two"))
})

test_that("a render that Connect refuses marks the task Failed instead of stopping", {
  Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-one")
  on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)
  local_mocked_bindings(
    content_item = fake_content_item,
    content_render = function(content) stop("Render not supported for application mode: api."),
    .package = "connectapi"
  )

  task <- connect_task("guid-0", server = "http://connect.invalid", api_key_env = "CONNECTAPI_DAG_TEST_KEY")
  task$dispatch()

  expect_equal(task$status, "Failed")
  expect_match(task$poll_output, "Render not supported")
})

for (app_mode in c("rmd-static", "quarto-static", "jupyter-static")) {
  test_that(paste("content with app mode", app_mode, "can be a task"), {
    Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-one")
    on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)
    local_mocked_bindings(
      content_item = function(client, guid) fake_content_item(client, guid, app_mode),
      .package = "connectapi"
    )

    expect_no_warning(
      task <- connect_task("guid-0", server = "http://connect.invalid", api_key_env = "CONNECTAPI_DAG_TEST_KEY")
    )
    expect_equal(task$app_mode, app_mode)
  })
}

for (app_mode in c("api", "shiny", "static", "quarto-shiny", "python-fastapi", "jupyter-voila")) {
  test_that(paste("content with app mode", app_mode, "cannot be a task"), {
    Sys.setenv(CONNECTAPI_DAG_TEST_KEY = "key-one")
    on.exit(Sys.unsetenv("CONNECTAPI_DAG_TEST_KEY"), add = TRUE)
    local_mocked_bindings(
      content_item = function(client, guid) fake_content_item(client, guid, app_mode),
      .package = "connectapi"
    )

    expect_error(
      connect_task("guid-0", server = "http://connect.invalid", api_key_env = "CONNECTAPI_DAG_TEST_KEY"),
      paste0("has app mode `", app_mode, "`, which Posit Connect cannot render"),
      fixed = TRUE
    )
  })
}
