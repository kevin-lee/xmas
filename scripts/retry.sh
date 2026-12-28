#!/usr/bin/env bash
# Runs a command again when it fails, up to a number of attempts.
#
# Usage: retry.sh <attempts> <delay-seconds> -- <command> [args...]
#
# It waits <delay-seconds> between attempts. It exits with 0 when an attempt succeeds,
# with the exit code of the last attempt when all attempts fail, and with 2 when the usage is wrong.
#
# The deploy uses it for publishToGitHubPages. The plugin sends a failed GitHub API request (502, or 422 "request
# timed out") again, but only a few times, and other steps can fail too, for example the download of the libraries.
# A failed attempt does not change the gh-pages branch, because the plugin moves the branch only after it has
# created the commit.
set -u

usage() {
  echo "Usage: retry.sh <attempts> <delay-seconds> -- <command> [args...]" >&2
  exit 2
}

[ $# -ge 4 ] || usage
attempts="$1"
delay="$2"
[ "$3" = "--" ] || usage
shift 3

[[ "$attempts" =~ ^[0-9]+$ ]] && [ "$attempts" -ge 1 ] || usage
[[ "$delay" =~ ^[0-9]+$ ]] || usage

attempt=1
while true; do
  "$@"
  status=$?
  if [ "$status" -eq 0 ]; then
    exit 0
  fi
  echo "Attempt ${attempt}/${attempts} failed with exit code ${status}: $*" >&2
  if [ "$attempt" -ge "$attempts" ]; then
    exit "$status"
  fi
  attempt=$((attempt + 1))
  echo "Waiting ${delay} s before attempt ${attempt}/${attempts}" >&2
  sleep "$delay"
done
