rendered_fixtures <- list(
  "rmd-static" = c(ok = "rmd_ok", fail = "rmd_fail"),
  "quarto-static" = c(ok = "ok", fail = "fail"),
  "jupyter-static" = c(ok = "jupyter_ok", fail = "jupyter_fail")
)

for (app_mode in names(rendered_fixtures)) {
  fixture <- rendered_fixtures[[app_mode]]

  test_that(paste(app_mode, "content runs as a task, and a failed render fails it"), {
    ok <- connect_task(probe_guids[[fixture[["ok"]]]])
    fail <- connect_task(probe_guids[[fixture[["fail"]]]], trigger_rule = "always")
    expect_equal(ok$app_mode, app_mode)
    expect_equal(fail$app_mode, app_mode)

    ok |> set_downstream(fail)
    dag <- connect_dag(ok, fail, name = paste0("integration_", app_mode))
    expect_no_warning(dag_run(dag))

    expect_equal(ok$status, "Succeeded")
    expect_equal(fail$status, "Failed")
    expect_match(fail$poll_output, "exited abnormally")
  })
}

test_that("content that Connect cannot render cannot be a task", {
  expect_error(
    connect_task(probe_guids$static),
    "has app mode `static`, which Posit Connect cannot render",
    fixed = TRUE
  )
})
