#!/usr/bin/env bash
set -euo pipefail

# detect_stack_use_after_return=0: with it on, which is the default on Linux,
# ASan keeps address-taken locals in a "fake stack" it allocates itself. The
# collector (bdwgc) scans the real stack only, so a value whose last reference
# is in such a local is freed while it is live. Generated code keeps a
# closure's captures in a local array until alloc_closure copies them, and a
# collection during that allocation frees them: the closure then reads a
# cleared object.
export ASAN_OPTIONS='detect_leaks=0:halt_on_error=1:abort_on_error=1:check_initialization_order=1:detect_stack_use_after_return=0'
export UBSAN_OPTIONS='halt_on_error=1:print_stacktrace=1'

SANITIZER_CFLAGS='-O1 -g -fno-omit-frame-pointer -fsanitize=address,undefined'
SANITIZER_LDFLAGS='-fsanitize=address,undefined'
export SHA=$(./bosatsuj version -g)
RUNTIME_ARCHIVE="${RUNNER_TEMP:-/tmp}/bosatsu-c-runtime-${SHA}.tar.gz"

CC_FLAGS=(
  --cc_flag=-O1
  --cc_flag=-g
  --cc_flag=-fno-omit-frame-pointer
  --cc_flag=-fsanitize=address,undefined
  --cc_lib=-fsanitize=address,undefined
  --cc_lib=-lm
)

rm -f "$RUNTIME_ARCHIVE"
tar -czf "$RUNTIME_ARCHIVE" c_runtime
CFLAGS="$SANITIZER_CFLAGS" \
LDFLAGS="$SANITIZER_LDFLAGS" \
CPPFLAGS='-DBSTS_CI=1' \
./bosatsuj c-runtime install --repo_root . --archive "$RUNTIME_ARCHIVE" --git_sha "$SHA" --profile release
ci_env_exports="$(python3 scripts/c_runtime_ci_env.py --sha "$SHA" --validate-vendored-libuv --require-cflag=-fsanitize=address,undefined --require-cflag=-DBSTS_CI=1)"
eval "$ci_env_exports"

cd c_runtime
rm -f test_exe
CC="$C_RUNTIME_CC" make PROFILE=debug VENDORED_DEPS=1 CPPFLAGS="$C_RUNTIME_CPPFLAGS" LIBS="$C_RUNTIME_LIBS" CFLAGS="$SANITIZER_CFLAGS" LDFLAGS="$SANITIZER_LDFLAGS" && git diff --quiet -- . || { git diff -- .; false; }
CC="$C_RUNTIME_CC" make boehm_example PROFILE=release VENDORED_DEPS=1 CPPFLAGS="$C_RUNTIME_CPPFLAGS" LIBS="$C_RUNTIME_LIBS" CFLAGS="$SANITIZER_CFLAGS" LDFLAGS="$SANITIZER_LDFLAGS"
./test_exe
./boehm_example
CC="$C_RUNTIME_CC" make bench_exe PROFILE=release VENDORED_DEPS=1 CPPFLAGS="$C_RUNTIME_CPPFLAGS" LIBS="$C_RUNTIME_LIBS" CFLAGS="$SANITIZER_CFLAGS" LDFLAGS="$SANITIZER_LDFLAGS"
./bench_exe 200000 | tee bench_ci_sanitizers.txt
cd ..

python3 - <<'PY'
import json
import os
import pathlib
import shlex

sha = os.environ["SHA"]
conf_path = pathlib.Path(".bosatsuc") / sha / "cc_conf.json"
conf = json.loads(conf_path.read_text())
assert "-fsanitize=address,undefined" in conf["flags"], conf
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
  --cc-conf ".bosatsuc/$SHA/cc_conf.json"

# Generated test executables are built from compiled package bundles with
# compile-packages and emit-c, then linked with the sanitizer cc_conf.
emit_c_tests() {
  python3 scripts/emit_c_tests.py --jar "$JAR" --cc-conf ".bosatsuc/$SHA/cc_conf.json" "${CC_FLAGS[@]}" "$@"
}

rm -rf c_out
emit_c_tests --out-dir c_out --src-dir test_workspace --src test_workspace/Bosatsu/IO/Error.bosatsu --src test_workspace/Bosatsu/Collection/Array.bosatsu --src test_workspace/Bosatsu/Eval.bosatsu --src test_workspace/Bosatsu/Lazy.bosatsu --src test_workspace/Bosatsu/IO/Path.bosatsu --src test_workspace/Bosatsu/Prog/Concurrent.bosatsu --src test_workspace/Bosatsu/IO/Handle.bosatsu --src test_workspace/Bosatsu/IO/Time.bosatsu --src test_workspace/Bosatsu/IO/System.bosatsu --src test_workspace/Bosatsu/IO/Process.bosatsu --src test_workspace/Bosatsu/IO/Random.bosatsu --src test_workspace/Bosatsu/IO/Terminal.bosatsu --src test_workspace/Bosatsu/IO/File.bosatsu --src test_workspace/Bosatsu/IO/Bytes.bosatsu --src test_workspace/Bosatsu/IO/Std.bosatsu

rm -rf issue1642_repro
mkdir issue1642_repro
cat > issue1642_repro/Foo.bosatsu <<'EOS'
package Foo
test = Assertion(True, "foo")
EOS
emit_c_tests --out-dir issue1642_repro/out --src issue1642_repro/Foo.bosatsu | tee issue1642_repro/output.txt
grep -Eq '^Foo: [0-9]+\.[0-9]{3}s$' issue1642_repro/output.txt
grep -Eq '^    passed: .*1' issue1642_repro/output.txt

./bosatsuj fetch
rm -rf c_out_lib
mkdir c_out_lib
./bosatsuj test --outdir c_out_lib "${CC_FLAGS[@]}"
./c_out_lib/test

echo 'now test without a given outdir'
rm -f ./test ./test_exe
./bosatsuj test "${CC_FLAGS[@]}"
if [ -x ./test ]; then
  ./test
elif [ -x ./test_exe ]; then
  ./test_exe
else
  echo 'no standalone binary produced for default-outdir test'
fi

rm -rf c_out_build
mkdir c_out_build
./bosatsuj build --outdir c_out_build --main_pack Bosatsu/FibBench --exe_out fib_bench "${CC_FLAGS[@]}"
./c_out_build/fib_bench 10
rm -f ./fib_bench_no_outdir
./bosatsuj build --main_pack Bosatsu/FibBench --exe_out fib_bench_no_outdir "${CC_FLAGS[@]}"
./fib_bench_no_outdir 10

rm -rf c_out_prog_assoc
emit_c_tests --out-dir c_out_prog_assoc --src test_workspace/ProgAssoc.bosatsu \
  --dep-src test_workspace/Loops.bosatsu --dep-src test_workspace/Prog.bosatsu
