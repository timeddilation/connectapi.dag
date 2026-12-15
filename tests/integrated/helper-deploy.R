#' Write a manifest.json that lists every file in a directory
#'
#' rsconnect writes manifests only for content whose tools are installed
#' locally (Quarto, Python with Jupyter), so these fixtures get a minimal
#' manifest written directly.
#'
#' @param dir The directory that holds the content.
#' @param metadata The manifest's metadata, including `appmode`.
#' @param ... Other top-level manifest fields, such as `quarto` or `python`.
#' @return The path of the manifest, invisibly.
write_minimal_manifest <- function(dir, metadata, ...) {
  files <- setdiff(list.files(dir), "manifest.json")
  checksums <- unname(tools::md5sum(file.path(dir, files)))

  manifest <- c(
    list(version = 1L, locale = "en_US.UTF-8", metadata = metadata),
    list(...),
    list(files = stats::setNames(lapply(checksums, \(sum) list(checksum = sum)), files))
  )

  path <- file.path(dir, "manifest.json")
  jsonlite::write_json(manifest, path, auto_unbox = TRUE, pretty = TRUE)
  invisible(path)
}

#' Write the manifest for one of the fixtures
#'
#' - `quarto`: a Quarto document that uses only the markdown engine, so Connect
#'   renders it without R or Python packages.
#' - `rmd`: an R Markdown document. rsconnect records rmarkdown and its
#'   dependencies, which Connect installs on the first deployment.
#' - `jupyter`: a Jupyter notebook, for the newest Python on the server.
#'   Connect installs `requirements.txt` on the first deployment.
#' - `static`: plain HTML, which Connect serves but cannot render.
#'
#' @param dir The directory that holds a copy of the fixture.
#' @param fixture The fixture type, one of "quarto", "rmd", "jupyter", "static".
#' @param client A connectapi Connect client, used to find the server's Python.
#' @return The path of the manifest, invisibly.
write_fixture_manifest <- function(dir, fixture, client) {
  switch(fixture,
    quarto = write_minimal_manifest(
      dir,
      list(appmode = "quarto-static", primary_rmd = "index.qmd", entrypoint = "index.qmd"),
      quarto = list(engines = list("markdown"))
    ),
    rmd = rsconnect::writeManifest(dir, appPrimaryDoc = "index.Rmd", quiet = TRUE),
    jupyter = write_minimal_manifest(
      dir,
      list(appmode = "jupyter-static", entrypoint = "index.ipynb"),
      python = list(
        version = server_python_version(client),
        package_manager = list(name = "pip", package_file = "requirements.txt")
      )
    ),
    static = write_minimal_manifest(
      dir,
      list(appmode = "static", primary_html = "index.html")
    )
  )
}

#' The newest Python version installed on the Connect server
#'
#' @param client A connectapi Connect client.
#' @return A version string such as "3.14.10".
server_python_version <- function(client) {
  versions <- connectapi::get_runtimes(client, runtimes = "python")$version
  as.character(max(numeric_version(versions)))
}

#' Deploy a fixture to Connect and set its environment variables
#'
#' The rendered fixtures sleep for `PROBE_SLEEP_SECONDS` and fail when
#' `PROBE_FAIL` is "1". The variables are set after the first render, so the
#' deployment itself always succeeds.
#'
#' @param client A connectapi Connect client.
#' @param fixture The fixture type, one of "quarto", "rmd", "jupyter", "static".
#' @param name The content name, also used as its title.
#' @param ... Environment variables to set on the content, as name = value.
#' @return The GUID of the deployed content.
deploy_fixture <- function(client, fixture, name, ...) {
  dir <- tempfile(paste0(fixture, "-"))
  dir.create(dir)
  file.copy(list.files(test_path("fixtures", fixture), full.names = TRUE), dir)
  write_fixture_manifest(dir, fixture, client)

  bundle <- connectapi::bundle_dir(dir) |> suppressMessages()
  deployment <- connectapi::deploy(client, bundle, name = name, title = name) |>
    suppressMessages()
  connectapi::poll_task(deployment, callback = NULL)

  env_vars <- list(...)
  if (length(env_vars) > 0) {
    do.call(connectapi::set_environment_new, c(list(deployment), env_vars))
  }

  deployment$content$guid
}

#' Read a file's bytes, decompressing it if it is gzip-compressed
#'
#' @param path The file to read.
#' @return A raw vector.
uncompressed_file_bytes <- function(path) {
  con <- gzfile(path, "rb")
  on.exit(close(con), add = TRUE)
  readBin(con, "raw", 1e7)
}

#' The address of Posit Connect inside its container
#'
#' The container's configuration sets Server.Address to this, and Connect
#' listens on port 3939 there. From this machine, with-connect may publish
#' Connect on another port.
CONTAINER_CONNECT_SERVER <- "http://localhost:3939"

#' Point every task of a DAG at Connect's address inside its container
#'
#' A DAG that Connect runs, from a scheduled document, calls Connect from
#' inside the container. Tasks created on this machine store the address used
#' here, which may have a different port.
#'
#' @param dag A ConnectDAG.
#' @return The DAG, invisibly.
use_container_address <- function(dag) {
  for (task in dag$tasks) task$server <- CONTAINER_CONNECT_SERVER
  invisible(dag)
}

#' The root of the package source, two directories above these tests
package_root <- function() {
  normalizePath(test_path("..", ".."))
}

#' Load connectapi.dag from a bundled source tarball instead of a repository
#'
#' Connect installs the packages of a deployment from package repositories,
#' and this working tree is not in one. The document's
#' `library(connectapi.dag)` line is replaced with code that installs the
#' tarball next to it into a temporary library. The package name is passed as
#' a variable so rsconnect does not try to record connectapi.dag itself.
#'
#' @param rmd The path of the document written by dag_write_rmd().
#' @return The path, invisibly.
use_bundled_package <- function(rmd) {
  lines <- readLines(rmd)
  target <- which(trimws(lines) == "library(connectapi.dag)")
  stopifnot(length(target) == 1)

  install_lines <- c(
    'dag_lib <- file.path(tempdir(), "connectapi.dag-lib")',
    "dir.create(dag_lib, showWarnings = FALSE)",
    'tarball <- list.files(pattern = "^connectapi[.]dag_.*[.]tar[.]gz$")',
    'install.packages(tarball, lib = dag_lib, repos = NULL, type = "source", quiet = TRUE)',
    'dag_package <- "connectapi.dag"',
    "library(dag_package, lib.loc = dag_lib, character.only = TRUE)"
  )
  lines <- append(lines[-target], install_lines, after = target - 1)
  writeLines(lines, rmd)
  invisible(rmd)
}

#' Write a file that loads connectapi.dag's imports, so rsconnect records them
#'
#' @param dir The bundle directory.
#' @return The path of the file, invisibly.
write_dependency_file <- function(dir) {
  imports <- read.dcf(file.path(package_root(), "DESCRIPTION"), fields = "Imports")[1, 1]
  packages <- trimws(sub("[(].*", "", strsplit(imports, ",")[[1]]))
  packages <- setdiff(packages, rownames(installed.packages(priority = "base")))

  path <- file.path(dir, "dependencies.R")
  writeLines(paste0("library(", c(packages, "rmarkdown"), ")"), path)
  invisible(path)
}

#' Deploy the document that dag_write_rmd() writes for a pinned DAG
#'
#' This is the document a user publishes and schedules. Its only change is
#' that it loads connectapi.dag from a tarball of this working tree. The API
#' key is set on the content before its first render, as the scheduling
#' vignette describes, and deploying renders it once.
#'
#' @param client A connectapi Connect client.
#' @param dag A ConnectDAG that is already pinned.
#' @param name The content name, also used as its title.
#' @return The GUID of the deployed document.
deploy_orchestrator <- function(client, dag, name) {
  dir <- tempfile("orchestrator-")
  dir.create(dir)

  rmd <- file.path(dir, "index.Rmd")
  dag_write_rmd(dag, file = rmd) |> suppressMessages()
  use_bundled_package(rmd)
  pkgbuild::build(package_root(), dest_path = dir, vignettes = FALSE, manual = FALSE, quiet = TRUE)
  write_dependency_file(dir)
  rsconnect::writeManifest(dir, appPrimaryDoc = "index.Rmd", quiet = TRUE)

  env_vars <- list(CONNECT_API_KEY = Sys.getenv("CONNECT_API_KEY"))
  bundle <- connectapi::bundle_dir(dir) |> suppressMessages()
  deployment <- connectapi::deploy(
    client, bundle, name = name, title = name,
    .pre_deploy = connectapi::set_environment_new(content, !!!env_vars)
  ) |>
    suppressMessages()
  connectapi::poll_task(deployment, callback = NULL)

  deployment$content$guid
}

#' Render a deployed document again, as its schedule would, and wait for it
#'
#' @param client A connectapi Connect client.
#' @param guid The document's GUID.
#' @return The finished render task, invisibly.
rerender <- function(client, guid) {
  connectapi::content_item(client, guid) |>
    connectapi::content_render() |>
    connectapi::poll_task(callback = NULL) |>
    invisible()
}
