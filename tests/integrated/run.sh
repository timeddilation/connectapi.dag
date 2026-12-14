#!/usr/bin/env bash
# Runs the integration tests against a disposable Posit Connect container.
#
# Needs Docker on this machine (the license file is bind-mounted, so a remote
# DOCKER_HOST does not work), uv, the R packages rsconnect and pkgbuild, and a
# Posit Connect license file. Connect installs R and Python packages into the
# container on every run, so it also needs internet access.
#
# The license is read from CONNECT_LICENSE, or from the .lic file in
# connect_license/ by default. Both connect_license/ and *.lic are git- and
# build-ignored.
#
# Usage: tests/integrated/run.sh [with-connect options]
set -euo pipefail

cd "$(dirname "$0")/../.."
license="${CONNECT_LICENSE:-$(ls connect_license/*.lic 2>/dev/null | head -n 1)}"

if [[ -z "$license" || ! -f "$license" ]]; then
  echo "No Posit Connect license. Put one in connect_license/ or set CONNECT_LICENSE." >&2
  exit 1
fi

# R lets ~/.Renviron override the environment, so a CONNECT_SERVER there would
# send every deployment to that server instead of the container.
export R_ENVIRON_USER=/dev/null

# load_package = "source" would load only tests/testthat's helpers, so the
# package is loaded first and the helpers here are sourced by test_dir().
uvx --from git+https://github.com/posit-dev/with-connect.git with-connect \
  --license "$license" --quiet "$@" -- \
  Rscript -e 'pkgload::load_all(quiet = TRUE)' \
    -e 'testthat::test_dir("tests/integrated", package = "connectapi.dag", load_package = "none", stop_on_failure = TRUE)'
