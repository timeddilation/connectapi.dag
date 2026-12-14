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
