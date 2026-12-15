# connectapi.dag 0.3.0

First release on CRAN.

## Breaking changes

* Tasks no longer store the Posit Connect API key. `connect_task()` replaces
  the `api_key` argument with `api_key_env`, the *name* of the environment
  variable that holds the key (default `"CONNECT_API_KEY"`, or the one named
  by `prefix`). The task reads the key from that variable each time it calls
  Connect, so a saved or pinned DAG holds no credentials. The variable must be
  set in every session that runs the DAG.
  `ConnectTask$new()` takes `server` and `api_key_env` in place of
  `connect_server`, and the `connect_server`, `connect_content_item`,
  `connect_variant` and `connect_rendering` fields are removed.
* DAGs pinned with earlier versions contain the API key of every task, in
  every pin version. Write those pins again with this version, delete the old
  pin versions, and rotate the keys.
* `connect_task()` stops with an error when the content is not something
  Posit Connect renders. Only R Markdown, Quarto and Jupyter documents can be
  tasks, which is what `connectapi` counts as rendered content. It used to warn
  and create the task, which then failed when the DAG ran it.
* `dag_write_rmd()` no longer has a default `file`. Pass the path of the Rmd
  file to write, for example `file = paste0(dag$pin_name, "_job.Rmd")`. CRAN
  policy does not allow functions to write to the working directory unless the
  user asks.

## Bug fixes

* `dag_write_connect_pin()` now uses `pin_title` for the pin's title. It used
  to ignore the argument and build the title from the pin name. The default
  title is now the DAG's name followed by "connectapi.dag", as documented.
* `dag_write_connect_pin()` accepts more than one tag in `additional_tags`. It
  used to fail with "the condition has length > 1".
* `dag_write_connect_pin()` and `dag_write_rmd()` use the pin's full name on
  Posit Connect, with the user name of the API key's owner, for example
  `"alice/my_dag"`. With the short name, pins warned on every call and could
  find another user's pin of the same name.
* The Rmd file from `dag_write_rmd()` reads the pin named by `pin_name`. It used
  to check that pin but read the DAG's own `pin_name`.

## Documentation

* New vignettes: "Connect DAGs" covers building, validating, running and
  plotting DAGs, concurrency, timeouts and common patterns. "Scheduling DAGs
  on Posit Connect" covers running a DAG on a schedule.
* The "Connect Tasks" vignette is rewritten. It now lists all five task
  statuses and describes `fail_prob` correctly: 0 never fails, 1 always fails.
* Every exported function documents its return value. `dag_validate()`,
  `set_upstream()` and `set_downstream()` are now documented as returning their
  input invisibly, which is what they have always done.

## Other changes

* Tasks render with `connectapi::content_render()` in place of the
  experimental `get_variant_default()` and `variant_render()`. The first task
  run in a session no longer warns that `variant_render` is experimental, and a
  render that Connect refuses now fails the task instead of stopping the DAG.
  connectapi 0.5.0 or later is required.
* Static plots, `plot(dag, plotly = FALSE)` and `plot(task)`, label each task
  with its name instead of its GUID.
* DAG validation uses `igraph::is_dag()` and `igraph::is_connected()` in place
  of `is.dag()` and `is.connected()`, which are deprecated in igraph 2.0.0.
  Validating a DAG no longer gives deprecation warnings.
* Fixed a typo in the warning for a linked task that was not added to the DAG.

# connectapi.dag 0.2.0

## New features

* DAGs can now run tasks **concurrently**. Because rendering happens on the
  Posit Connect server, the DAG dispatches independent tasks and polls them
  without blocking, so branches that do not depend on each other render at the
  same time. Concurrency is opt-in: `max_concurrent` defaults to `1`
  (sequential, identical to previous behavior). Raise it with
  `dag_set_max_concurrent()`, the `connect_dag(max_concurrent = )` argument, or
  the new `dag_run(max_concurrent = )` override. The setting is stored on the
  DAG, so it persists through pins and applies to scheduled runs.
* New per-task and global timeouts guarantee a run terminates even if a render
  never finishes on Connect: `dag_set_task_timeout()` and `dag_set_dag_timeout()`.
  A timed-out task is marked `Failed` and the run proceeds. Both are disabled
  (`NA`) by default.
* New `dag_set_poll_interval()` controls how often the scheduler polls running
  tasks (default 1 second).
* `sim_task()` gained a `sim_duration` argument (in scheduler poll cycles) to
  simulate long-running renders when testing concurrent execution.
* Tasks have a new `Running` status, shown in amber when plotting a DAG.

## Behavior changes

* A task whose render cannot be started (e.g. content that cannot render) is now
  marked `Failed` instead of aborting the entire DAG run, so downstream trigger
  rules such as `all_done`/`one_failed` still fire. The error message is captured
  in the task's `poll_output`.
* In verbose mode, render log lines are prefixed with the task name
  (`[task] ...`) so output from concurrently running tasks stays readable.
* `ConnectTask$execute()` has been split into `dispatch()` (start the render,
  non-blocking) and `poll_once()` (check progress, non-blocking). `execute()` is
  retained as a blocking convenience used by `task_run()`.
