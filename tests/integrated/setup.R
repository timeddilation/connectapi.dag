if (!nzchar(Sys.getenv("CONNECT_SERVER")) || !nzchar(Sys.getenv("CONNECT_API_KEY"))) {
  stop(
    "CONNECT_SERVER and CONNECT_API_KEY are not set. Run the integration ",
    "tests with tests/integrated/run.sh, which starts Posit Connect."
  )
}

client <- connectapi::connect() |> suppressMessages()

probe_guids <- list(
  ok = deploy_probe(client, "probe_ok"),
  ok2 = deploy_probe(client, "probe_ok2"),
  ok3 = deploy_probe(client, "probe_ok3"),
  fail = deploy_probe(client, "probe_fail", PROBE_FAIL = "1"),
  slow_a = deploy_probe(client, "probe_slow_a", PROBE_SLEEP_SECONDS = "8"),
  slow_b = deploy_probe(client, "probe_slow_b", PROBE_SLEEP_SECONDS = "8"),
  stuck = deploy_probe(client, "probe_stuck", PROBE_SLEEP_SECONDS = "120")
)
