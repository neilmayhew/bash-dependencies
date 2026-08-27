#!/usr/bin/env bash
# Sample script exercising various bash constructs

set -euo pipefail

# A helper function defined in this script — should NOT appear as an external
_log() {
  echo "[$(date '+%Y-%m-%d %H:%M:%S')] $*"
}

# Another helper that calls curl internally
fetch_url() {
  local url="$1"
  curl -fsSL "$url" | jq '.items[]'
}

# Dynamic command — statically unresolvable
run_tool() {
  local tool="$1"
  "$tool" --version
}

main() {
  _log "Starting"

  if ! command -v git &>/dev/null; then
    echo "git not found" >&2
    exit 1
  fi

  local tmp
  tmp=$(mktemp -d)
  trap 'rm -rf "$tmp"' EXIT

  git clone https://example.com/repo "$tmp/repo"
  cd "$tmp/repo"

  # jq used directly here too
  jq -r '.version' package.json

  # sed and awk
  sed 's/foo/bar/g' input.txt | awk '{ print $1 }'

  fetch_url "https://api.example.com/data"

  case "$1" in
    build)
      make -j"$(nproc)"
      ;;
    test)
      pytest -q
      ;;
    *)
      echo "Unknown command: $1"
      ;;
  esac

  _log "Done"
}

main "$@"

exec ls -l
