#!/usr/bin/env bash
# Run from the directory containing MODULE.bazel. Keep rules, compiler, core
# and runtime at one revision until a matching release is in the catalog.
set -euo pipefail

revision=d51c5a051a27414b80002c9a435d1b54ea3d1228
src=.bosatsu-src
if [[ ! -d "$src" ]]; then
  git init -q "$src"
  git -C "$src" fetch --depth=1 https://github.com/johnynek/bosatsu.git "$revision"
  git -C "$src" checkout --detach FETCH_HEAD
fi
if [[ "$(git -C "$src" rev-parse HEAD)" != "$revision" ]]; then
  echo "Expected Bosatsu $revision in $src" >&2
  exit 1
fi
(cd "$src" && sbt cli/assembly)
mkdir -p toolchain
jar=$(ls -1t "$src"/target/out/jvm/scala-*/compiler-cli/bosatsu-cli-assembly-*.jar | head -1)
cp "$jar" toolchain/bosatsu.jar

# Publish from a fresh copy. The command advances the copy's library version.
stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT
git -C "$src" archive HEAD bosatsu_libs.json test_workspace | tar -xf - -C "$stage"
git -C "$src" archive HEAD c_runtime | gzip -n > toolchain/runtime.tar.gz
export URI_BASE=https://example.invalid/toolchain/
GIT_SHA="$revision" REPO_ROOT="$stage" OUTDIR="$PWD/toolchain" \
  BOSATSU_JAR="$PWD/toolchain/bosatsu.jar" bash "$src/scripts/publish_bosatsu_libs.sh"

pin=$(python3 "$src/scripts/write_toolchain_manifest.py" \
  --compiler-jar toolchain/bosatsu.jar \
  --core-library toolchain/core_alpha-v10.0.0.bosatsu_lib \
  --core-source "$src/test_workspace/Prog.bosatsu" \
  --runtime-archive toolchain/runtime.tar.gz \
  --uri-base "$URI_BASE" --out toolchain/bosatsu-toolchain.json)

cat > toolchain/BUILD.bazel <<'EOF'
exports_files([
    "bosatsu-toolchain.json",
    "bosatsu.jar",
    "core_alpha-v10.0.0.bosatsu_lib",
    "runtime.tar.gz",
])
EOF
cat > toolchain.MODULE.bazel <<EOF
bosatsu = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu")
bosatsu.toolchain(
    release_manifest = "//toolchain:bosatsu-toolchain.json",
    manifest_sha256 = "$pin",
    compiler_jar = "//toolchain:bosatsu.jar",
    core_library = "//toolchain:core_alpha-v10.0.0.bosatsu_lib",
    c_runtime_archive = "//toolchain:runtime.tar.gz",
)
use_repo(bosatsu, "bosatsu_toolchains")
register_toolchains("@bosatsu_toolchains//:compiler")
EOF
