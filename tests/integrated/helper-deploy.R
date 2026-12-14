#' Write a manifest for a Quarto document that uses only the markdown engine
#'
#' rsconnect needs a local Quarto installation to write this manifest, so the
#' tests write it directly. The document needs no R or Python packages, so
#' Connect renders it without restoring an environment.
#'
#' @param dir The directory that holds the document.
#' @param entrypoint The document's file name in `dir`.
#' @return The path of the manifest, invisibly.
write_quarto_manifest <- function(dir, entrypoint = "index.qmd") {
  files <- setdiff(list.files(dir), "manifest.json")
  checksums <- unname(tools::md5sum(file.path(dir, files)))

  manifest <- list(
    version = 1L,
    locale = "en_US.UTF-8",
    metadata = list(
      appmode = "quarto-static",
      primary_rmd = entrypoint,
      entrypoint = entrypoint
    ),
    quarto = list(engines = list("markdown")),
    files = stats::setNames(lapply(checksums, \(sum) list(checksum = sum)), files)
  )

  path <- file.path(dir, "manifest.json")
  jsonlite::write_json(manifest, path, auto_unbox = TRUE, pretty = TRUE)
  invisible(path)
}

#' Deploy the probe document to Connect and set its environment variables
#'
#' The probe renders with Quarto alone. Its Lua filter sleeps for
#' `PROBE_SLEEP_SECONDS` and fails when `PROBE_FAIL` is "1". The variables are
#' set after the first render, so the deployment itself always succeeds.
#'
#' @param client A connectapi Connect client.
#' @param name The content name, also used as its title.
#' @param ... Environment variables to set on the content, as name = value.
#' @return The GUID of the deployed content.
deploy_probe <- function(client, name, ...) {
  dir <- tempfile("probe-")
  dir.create(dir)
  file.copy(list.files(test_path("fixtures", "probe"), full.names = TRUE), dir)
  write_quarto_manifest(dir)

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
