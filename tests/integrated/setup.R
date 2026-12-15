if (!nzchar(Sys.getenv("CONNECT_SERVER")) || !nzchar(Sys.getenv("CONNECT_API_KEY"))) {
  stop(
    "CONNECT_SERVER and CONNECT_API_KEY are not set. Run the integration ",
    "tests with tests/integrated/run.sh, which starts Posit Connect."
  )
}

if (!startsWith(Sys.getenv("CONNECT_SERVER"), "http://localhost:")) {
  stop(
    "CONNECT_SERVER is ", Sys.getenv("CONNECT_SERVER"), ", not a local ",
    "container. The integration tests deploy content, so they run only ",
    "against the container that tests/integrated/run.sh starts."
  )
}

client <- connectapi::connect() |> suppressMessages()

probe_guids <- list(
  ok = deploy_fixture(client, "quarto", "probe_ok"),
  ok2 = deploy_fixture(client, "quarto", "probe_ok2"),
  ok3 = deploy_fixture(client, "quarto", "probe_ok3"),
  fail = deploy_fixture(client, "quarto", "probe_fail", PROBE_FAIL = "1"),
  slow_a = deploy_fixture(client, "quarto", "probe_slow_a", PROBE_SLEEP_SECONDS = "8"),
  slow_b = deploy_fixture(client, "quarto", "probe_slow_b", PROBE_SLEEP_SECONDS = "8"),
  stuck = deploy_fixture(client, "quarto", "probe_stuck", PROBE_SLEEP_SECONDS = "120"),
  rmd_ok = deploy_fixture(client, "rmd", "probe_rmd_ok"),
  rmd_fail = deploy_fixture(client, "rmd", "probe_rmd_fail", PROBE_FAIL = "1"),
  jupyter_ok = deploy_fixture(client, "jupyter", "probe_jupyter_ok"),
  jupyter_fail = deploy_fixture(client, "jupyter", "probe_jupyter_fail", PROBE_FAIL = "1"),
  static = deploy_fixture(client, "static", "static_html")
)
