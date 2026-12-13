#!/usr/bin/env bash
set -euo pipefail

# Optional: REPO_ROOT, OUTDIR, GIT_SHA, URI_BASE, PUBLISH_DRY_RUN, BOSATSU_JAR and
# JAVA can be passed via env. Reasonable defaults for local use:
#
# BOSATSU_JAR selects the exact compiler jar for every fetch and publish below,
# run with $JAVA (default: java). Release and CI set it so the core library is
# built by the jar they qualify and ship. Without it, ./bosatsuj picks the
# newest local assembly.

if [[ -n "${REPO_ROOT:-}" ]]; then
  REPO_ROOT="${REPO_ROOT%/}"
else
  REPO_ROOT="$(git rev-parse --show-toplevel)"
fi

OUTDIR="${OUTDIR:-"$REPO_ROOT/.bosatsu_lib_publish"}"
GIT_SHA="${GIT_SHA:-"$(git rev-parse HEAD)"}"
PUBLISH_DRY_RUN="${PUBLISH_DRY_RUN:-0}"

PUBLISH_ARGS=()
if [[ "$PUBLISH_DRY_RUN" == "1" || "$PUBLISH_DRY_RUN" == "true" ]]; then
  PUBLISH_ARGS+=(--dry-run)
fi

if [[ -z "${URI_BASE:-}" ]]; then
  echo "ERROR: URI_BASE must be set (e.g. https://github.com/OWNER/REPO/releases/download/TAG/)" >&2
  exit 1
fi

if [[ -n "${BOSATSU_JAR:-}" ]]; then
  if [[ ! -f "$BOSATSU_JAR" ]]; then
    echo "ERROR: BOSATSU_JAR does not exist: $BOSATSU_JAR" >&2
    exit 1
  fi
  BOSATSU_JAR="$(cd "$(dirname "$BOSATSU_JAR")" && pwd)/$(basename "$BOSATSU_JAR")"
  bosatsu() { "${JAVA:-java}" -jar "$BOSATSU_JAR" "$@"; }
else
  bosatsu() { ./bosatsuj "$@"; }
fi

mkdir -p "$OUTDIR"

echo "bosatsu publish:"
echo "  repo_root = $REPO_ROOT"
echo "  outdir    = $OUTDIR"
echo "  git_sha   = $GIT_SHA"
echo "  uri-base  = $URI_BASE"
echo "  dry-run   = $PUBLISH_DRY_RUN"
echo "  jar       = ${BOSATSU_JAR:-./bosatsuj}"

cd "$REPO_ROOT"

# Pre-populate CAS so publish can validate semver against previous versions.
echo "bosatsu fetch:"
LIB_NAMES=()
LIBS_JSON="$REPO_ROOT/bosatsu_libs.json"
if [[ -f "$LIBS_JSON" ]]; then
  if command -v python3 >/dev/null 2>&1; then
    PYTHON=python3
  elif command -v python >/dev/null 2>&1; then
    PYTHON=python
  else
    PYTHON=""
  fi

  if [[ -n "$PYTHON" ]]; then
    while IFS= read -r name; do
      LIB_NAMES+=("$name")
    done < <(
      "$PYTHON" - "$LIBS_JSON" <<'PY'
import json,sys
with open(sys.argv[1]) as f:
    data = json.load(f)
for name in sorted(data.keys()):
    print(name)
PY
    )
  else
    echo "WARNING: python not found; falling back to fetch without --name" >&2
  fi
fi

if [[ ${#LIB_NAMES[@]} -gt 0 ]]; then
  for name in "${LIB_NAMES[@]}"; do
    echo "  name = $name"
    bosatsu fetch \
      --repo_root "$REPO_ROOT" \
      --name "$name"
  done
else
  bosatsu fetch \
    --repo_root "$REPO_ROOT"
fi

# Add --cas_dir/--color here if you want to override defaults. The guarded
# expansion keeps an empty array working under `set -u` in bash 3.2 (macOS).
bosatsu publish \
  --repo_root "$REPO_ROOT" \
  --outdir "$OUTDIR" \
  --git_sha "$GIT_SHA" \
  --uri-base "$URI_BASE" \
  ${PUBLISH_ARGS[@]+"${PUBLISH_ARGS[@]}"}

echo
echo "Generated .bosatsu_lib files:"
ls -1 "$OUTDIR"/*.bosatsu_lib || {
  echo "No .bosatsu_lib files found in $OUTDIR" >&2
  exit 1
}
