#!/usr/bin/env bash
set -euo pipefail

check_lib_eval_output() {
  output="$1"
  printf '%s\n' "$output" | grep -Eq '^Main \{ run: <fn arity=1> \}: Bosatsu/Prog::Main$'
}

inspection_fixture_dir="$(mktemp -d)"
trap 'rm -rf "$inspection_fixture_dir"' EXIT
python3 scripts/prepare_inspect_library_fixtures.py --out-dir "$inspection_fixture_dir"

# BOSATSU_JAR tests an already built candidate, such as the jar CI staged and
# qualified, without rebuilding it. Otherwise build and test a fresh assembly.
if [ -n "${BOSATSU_JAR:-}" ]; then
  jar_path="$(cd "$(dirname "$BOSATSU_JAR")" && pwd)/$(basename "$BOSATSU_JAR")"
else
  sbt cli/assembly
  jar_path="$(
    ls -1t "$(pwd)"/target/out/jvm/scala-*/compiler-cli/bosatsu-cli-assembly-*.jar 2>/dev/null | head -n 1 || true
  )"
fi
if [ ! -f "$jar_path" ]; then
  echo "test_cli.sh: no candidate jar found: ${jar_path:-run sbt cli/assembly}" >&2
  exit 1
fi
# ./bosatsuj below runs this same jar.
export BOSATSU_JAR="$jar_path"
python3 scripts/test_bazel_worker.py \
  --jar "$jar_path" \
  --inspection-fixtures "$inspection_fixture_dir"
./scripts/test_launcher_passthrough.sh
time ./bosatsuj tool test \
  --input_dir test_workspace \
  --input test_workspace/Bosatsu/IO/Error.bosatsu \
  --input test_workspace/Bosatsu/Collection/Array.bosatsu \
  --input test_workspace/Bosatsu/Eval.bosatsu \
  --input test_workspace/Bosatsu/Lazy.bosatsu \
  --input test_workspace/Bosatsu/IO/Path.bosatsu \
  --input test_workspace/Bosatsu/Prog/Concurrent.bosatsu \
  --input test_workspace/Bosatsu/IO/Handle.bosatsu \
  --input test_workspace/Bosatsu/IO/Time.bosatsu \
  --input test_workspace/Bosatsu/IO/System.bosatsu \
  --input test_workspace/Bosatsu/IO/Process.bosatsu \
  --input test_workspace/Bosatsu/IO/Random.bosatsu \
  --input test_workspace/Bosatsu/IO/Terminal.bosatsu \
  --input test_workspace/Bosatsu/IO/File.bosatsu \
  --input test_workspace/Bosatsu/IO/Bytes.bosatsu \
  --input test_workspace/Bosatsu/IO/Std.bosatsu

time ./bosatsuj fetch \
  --repo_root . \
  --name core_alpha

ls_output=$(./bosatsuj eval \
  --repo_root . \
  --name core_alpha \
  --main Bosatsu/LsExample \
  --color none)
check_lib_eval_output "$ls_output"
