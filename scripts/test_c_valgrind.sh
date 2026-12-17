#!/usr/bin/env bash
set -euo pipefail

CFLAGS_VAL='-O1 -g -fno-omit-frame-pointer'
export SHA=$(./bosatsuj version -g)
RUNTIME_ARCHIVE="${RUNNER_TEMP:-/tmp}/bosatsu-c-runtime-${SHA}.tar.gz"
VALGRIND_CC_FLAGS=(
  --cc_flag=-O1
  --cc_flag=-g
  --cc_flag=-fno-omit-frame-pointer
  --cc_lib=-lm
)
VALGRIND_OPTS=(
  --tool=memcheck
  --error-exitcode=101
  --undef-value-errors=no
  --leak-check=full
  --show-leak-kinds=definite,indirect
  --errors-for-leak-kinds=definite,indirect
  --num-callers=30
)
VALGRIND_CMD=(valgrind "${VALGRIND_OPTS[@]}")
if [ "$(uname -s)" = Linux ] && [ "$(uname -m)" = x86_64 ]; then
  # Memcheck does not count all of valgrind's own signal frame as stack, so
  # the collector's scan of a stopped thread reads words Memcheck calls
  # unaddressable. The preload makes only those words addressable, and only
  # while the thread is stopped. scripts/valgrind_gc_stop_frame.c has the
  # details.
  VALGRIND_PRELOAD="${RUNNER_TEMP:-/tmp}/bosatsu-valgrind-gc-stop-frame.so"
  "${CC:-cc}" -O1 -g -Wall -Wextra -Werror -shared -fPIC \
    -o "$VALGRIND_PRELOAD" scripts/valgrind_gc_stop_frame.c -ldl
  VALGRIND_CMD=(env "LD_PRELOAD=$VALGRIND_PRELOAD" "${VALGRIND_CMD[@]}")
fi

run_memcheck() {
  local label="$1"
  shift
  echo "::group::valgrind ${label}"
  "${VALGRIND_CMD[@]}" "$@"
  echo '::endgroup::'
}

rm -f "$RUNTIME_ARCHIVE"
tar -czf "$RUNTIME_ARCHIVE" c_runtime
CFLAGS="$CFLAGS_VAL" \
CPPFLAGS='-DBSTS_CI=1' \
./bosatsuj c-runtime install --repo_root . --archive "$RUNTIME_ARCHIVE" --git_sha "$SHA" --profile release
ci_env_exports="$(python3 scripts/c_runtime_ci_env.py --sha "$SHA" --validate-vendored-libuv --require-cflag=-O1 --require-cflag=-DBSTS_CI=1)"
eval "$ci_env_exports"

cd c_runtime
rm -f test_exe
CC="$C_RUNTIME_CC" make PROFILE=debug VENDORED_DEPS=1 CPPFLAGS="$C_RUNTIME_CPPFLAGS" LIBS="$C_RUNTIME_LIBS" CFLAGS="$CFLAGS_VAL" && git diff --quiet -- . || { git diff -- .; false; }
CC="$C_RUNTIME_CC" make boehm_example PROFILE=release VENDORED_DEPS=1 CPPFLAGS="$C_RUNTIME_CPPFLAGS" LIBS="$C_RUNTIME_LIBS" CFLAGS="$CFLAGS_VAL"
CC="$C_RUNTIME_CC" make bench_exe PROFILE=release VENDORED_DEPS=1 CPPFLAGS="$C_RUNTIME_CPPFLAGS" LIBS="$C_RUNTIME_LIBS" CFLAGS="$CFLAGS_VAL"
run_memcheck 'c_runtime test_exe' ./test_exe
run_memcheck 'c_runtime boehm_example' ./boehm_example
run_memcheck 'c_runtime bench_exe' ./bench_exe 50000 | tee bench_ci_valgrind.txt
cd ..

python3 - <<'PY'
import json
import os
import pathlib
import shlex

sha = os.environ["SHA"]
conf_path = pathlib.Path(".bosatsuc") / sha / "cc_conf.json"
conf = json.loads(conf_path.read_text())
assert "-O1" in conf["flags"], conf
assert "-DBSTS_CI=1" in conf["flags"] or "-DBSTS_CI=1" in conf["iflags"], conf
assert "-DGC_THREADS" in conf["flags"] or "-DGC_THREADS" in conf["iflags"], conf
libs = shlex.split(os.environ["C_RUNTIME_LIBS"])
assert any(pathlib.PurePath(flag).name == "libuv.a" for flag in libs), libs
assert any(pathlib.PurePath(flag).name == "libgc.a" for flag in libs), libs
print(f"validated {conf_path}")
PY

JAR="$(ls -1t target/out/jvm/scala-*/compiler-cli/bosatsu-cli-assembly-*.jar | head -n 1)"
python3 scripts/test_emit_c.py \
  --jar "$JAR" \
  --cc-conf ".bosatsuc/$SHA/cc_conf.json" \
  --run-prefix "${VALGRIND_CMD[@]}"

# Generated test executables are built from compiled package bundles with
# compile-packages and emit-c, then run under memcheck.
memcheck_emit_c_tests() {
  local label="$1"
  shift
  echo "::group::valgrind ${label}"
  python3 scripts/emit_c_tests.py --jar "$JAR" --cc-conf ".bosatsuc/$SHA/cc_conf.json" \
    "${VALGRIND_CC_FLAGS[@]}" "$@" --run-prefix "${VALGRIND_CMD[@]}"
  echo '::endgroup::'
}

rm -rf c_out
memcheck_emit_c_tests 'generated c tests' --out-dir c_out --src-dir test_workspace --src test_workspace/Bosatsu/IO/Error.bosatsu --src test_workspace/Bosatsu/Collection/Array.bosatsu --src test_workspace/Bosatsu/Eval.bosatsu --src test_workspace/Bosatsu/Lazy.bosatsu --src test_workspace/Bosatsu/IO/Path.bosatsu --src test_workspace/Bosatsu/Prog/Concurrent.bosatsu --src test_workspace/Bosatsu/IO/Handle.bosatsu --src test_workspace/Bosatsu/IO/Time.bosatsu --src test_workspace/Bosatsu/IO/System.bosatsu --src test_workspace/Bosatsu/IO/Process.bosatsu --src test_workspace/Bosatsu/IO/Random.bosatsu --src test_workspace/Bosatsu/IO/Terminal.bosatsu --src test_workspace/Bosatsu/IO/File.bosatsu --src test_workspace/Bosatsu/IO/Bytes.bosatsu --src test_workspace/Bosatsu/IO/Std.bosatsu

rm -rf issue1642_repro
mkdir issue1642_repro
cat > issue1642_repro/Foo.bosatsu <<'EOS'
package Foo
test = Assertion(True, "foo")
EOS
memcheck_emit_c_tests 'single assertion test' --out-dir issue1642_repro/out \
  --src issue1642_repro/Foo.bosatsu | tee issue1642_repro/output.txt
grep -Eq '^Foo: [0-9]+\.[0-9]{3}s$' issue1642_repro/output.txt
grep -Eq '^    passed: .*1' issue1642_repro/output.txt

./bosatsuj fetch
rm -rf c_out_lib
mkdir c_out_lib
./bosatsuj test --outdir c_out_lib "${VALGRIND_CC_FLAGS[@]}"
run_memcheck 'test outdir' ./c_out_lib/test

echo 'now test without a given outdir'
rm -f ./test ./test_exe
./bosatsuj test "${VALGRIND_CC_FLAGS[@]}"
if [ -x ./test ]; then
  run_memcheck 'test default outdir' ./test
elif [ -x ./test_exe ]; then
  run_memcheck 'test default outdir' ./test_exe
else
  echo 'no standalone binary produced for default-outdir test'
fi

rm -rf c_out_build
mkdir c_out_build
./bosatsuj build --outdir c_out_build --main_pack Bosatsu/FibBench --exe_out fib_bench "${VALGRIND_CC_FLAGS[@]}"
run_memcheck 'build fib_bench' ./c_out_build/fib_bench 10
rm -f ./fib_bench_no_outdir
./bosatsuj build --main_pack Bosatsu/FibBench --exe_out fib_bench_no_outdir "${VALGRIND_CC_FLAGS[@]}"
run_memcheck 'build fib_bench no outdir' ./fib_bench_no_outdir 10

rm -rf c_out_prog_assoc
memcheck_emit_c_tests 'prog loop assoc test' --out-dir c_out_prog_assoc \
  --src test_workspace/ProgAssoc.bosatsu \
  --dep-src test_workspace/Loops.bosatsu --dep-src test_workspace/Prog.bosatsu
