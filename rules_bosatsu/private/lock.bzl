"""The targets of `@bosatsu_deps`: the releases a lock selected, and the command that writes the lock.

`tool lock` reads the wanted libraries, follows the dependency edges each
release records, and selects one release for every library name and major
version it reaches. It proves that each selected release can stand in for
the older ones it replaces, and writes where to download every selected
file, its SHA-256, and its public and private edges. The `bosatsu_imports`
extension turns that file into one `bosatsu_import` per release.

Nothing here reads a library. The lock's edges become Bazel edges, so Bazel
keeps them acyclic, and each release's own build action checks the file
against its pin and its edges against the lock's, as it does for a
hand-written `bosatsu_import`.
"""

load(":actions.bzl", "bosatsu_compiler", "bosatsu_jvm_flags")
load(":providers.bzl", "BosatsuLibraryInfo", "library_context_entry")
load(":repositories.bzl", "LOCK_HUB", "PIN", "WANTED_FILE")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

_TOOLCHAIN_CORE = "@bosatsu_toolchains//:core"

_PUBLIC = ["//visibility:public"]

def _sh_quote(text):
    return "'" + text.replace("'", "'\\''") + "'"

def _runfile(ctx, path):
    """A shell word for a file, given its path from the main repository's runfiles directory.

    That is a File's short_path and a Java runtime's
    java_executable_runfiles_path, which is absolute for a runtime outside
    the runfiles. A file of another repository starts with `../`.
    """
    if path.startswith("/"):
        return _sh_quote(path)
    if path.startswith("../"):
        return '"$runfiles"/' + _sh_quote(path[len("../"):])
    return '"$runfiles"/' + _sh_quote(ctx.workspace_name + "/" + path)

_PIN_SCRIPT = """\
#!/bin/sh
# Written by bosatsu_lock_pin.
set -eu
if [ -z "${{BUILD_WORKSPACE_DIRECTORY:-}}" ]; then
  echo {needs_run} >&2
  exit 1
fi
runfiles="$0.runfiles"
if [ ! -d "$runfiles" ]; then
  runfiles="${{RUNFILES_DIR:?{needs_runfiles}}}"
fi
{exports}exec {command} "$@"
"""

def _bosatsu_lock_pin_impl(ctx):
    compiler = bosatsu_compiler(ctx)
    command = [_runfile(ctx, compiler.java_executable_runfiles_path)]
    command += [_sh_quote(flag) for flag in bosatsu_jvm_flags(compiler)]
    command += ["-jar", _runfile(ctx, compiler.compiler_jar.short_path), "tool", "lock"]
    command += ["--deps", _runfile(ctx, ctx.file.wanted.short_path)]
    command += ["--lock", '"$BUILD_WORKSPACE_DIRECTORY"/' + _sh_quote(ctx.attr.lock_path)]
    files = [ctx.file.wanted]
    if ctx.attr.core:
        core = ctx.attr.core[BosatsuLibraryInfo].library
        command += ["--core-library", _runfile(ctx, core.short_path)]
        files.append(core)
    script = ctx.actions.declare_file(ctx.label.name + ".sh")
    ctx.actions.write(
        script,
        _PIN_SCRIPT.format(
            command = " ".join(command),
            exports = "".join([
                "export {}={}\n".format(name, _sh_quote(value))
                for name, value in sorted(compiler.env.items())
            ]),
            needs_run = _sh_quote("@{}//:pin writes the lock into the workspace, so start it with `{}`".format(LOCK_HUB, PIN)),
            needs_runfiles = "no runfiles directory beside $0",
        ),
        is_executable = True,
    )
    return [DefaultInfo(
        executable = script,
        runfiles = ctx.runfiles(files = files, transitive_files = compiler.tools),
    )]

bosatsu_lock_pin = rule(
    implementation = _bosatsu_lock_pin_impl,
    doc = """Writes the lock of the wanted libraries into the workspace.

`bazel run` starts the toolchain's `tool lock` on the wanted libraries, the
lock file already in the workspace and, when the toolchain has one, its core
library. Arguments after `--` go to the tool: `--check` writes nothing and
fails unless the lock is already what would be written, and `--cas_dir DIR`
keeps the downloaded files for the next run.
""",
    attrs = {
        "core": attr.label(
            doc = "The toolchain's core library, which is never downloaded or selected.",
            providers = [BosatsuLibraryInfo],
        ),
        "lock_path": attr.string(doc = "The lock file's path from the workspace root.", mandatory = True),
        "wanted": attr.label(
            allow_single_file = [".json"],
            doc = "The wanted libraries, as `tool lock --deps` reads them.",
            mandatory = True,
        ),
    },
    executable = True,
    toolchains = [COMPILER_TOOLCHAIN_TYPE],
)

def _bosatsu_locked_core_impl(ctx):
    core = ctx.attr.core[BosatsuLibraryInfo]
    locked = (ctx.attr.library_name, ctx.attr.version, ctx.attr.sha256)
    if (core.name, core.version, core.sha256) != locked:
        fail(("{} was made with the core library {} {} (SHA-256 {}), but the toolchain supplies " +
              "{} {} (SHA-256 {}); run `{}` to lock again").format(
            ctx.attr.lock,
            ctx.attr.library_name,
            ctx.attr.version,
            ctx.attr.sha256,
            core.name,
            core.version,
            core.sha256,
            PIN,
        ))

    # The toolchain's own target verified the file. This one only adds the
    # versions the lock found it standing in for.
    return [
        DefaultInfo(files = depset([core.signature])),
        BosatsuLibraryInfo(
            display_label = core.display_label,
            exposures = core.exposures,
            exported_interfaces = core.exported_interfaces,
            library = core.library,
            name = core.name,
            public_library_roots = core.public_library_roots,
            sha256 = core.sha256,
            signature = core.signature,
            toolchain_core = core.toolchain_core,
            transitive_cores = core.transitive_cores,
            transitive_libraries = core.transitive_libraries,
            transitive_library_context = depset(
                [library_context_entry(core.library, core.name, core.version, core.sha256, ctx.attr.stands_in_for)],
            ),
            version = core.version,
        ),
        OutputGroupInfo(_validation = depset([core.exposures])),
    ]

bosatsu_locked_core = rule(
    implementation = _bosatsu_locked_core_impl,
    doc = """The toolchain's core library as the lock's releases depend on it.

Fails unless the toolchain supplies the core library the lock was made
with. Releases that recorded an older core of the same major version find
this one through `stands_in_for`.
""",
    attrs = {
        "core": attr.label(mandatory = True, providers = [BosatsuLibraryInfo]),
        "library_name": attr.string(mandatory = True),
        "lock": attr.string(doc = "The lock file's label, for diagnostics.", mandatory = True),
        "sha256": attr.string(mandatory = True),
        "stands_in_for": attr.string_list(),
        "version": attr.string(mandatory = True),
    },
    provides = [BosatsuLibraryInfo],
)

def _bosatsu_stale_lock_impl(ctx):
    fail("@{}//:{}: {}".format(LOCK_HUB, ctx.label.name, ctx.attr.reason))

bosatsu_stale_lock = rule(
    implementation = _bosatsu_stale_lock_impl,
    doc = "Stands in for a wanted library while the lock is missing or out of date; depending on it fails.",
    attrs = {"reason": attr.string(mandatory = True)},
    provides = [BosatsuLibraryInfo],
)

def bosatsu_lock_hub_targets(*, core, has_core, libraries, lock, lock_path, stale, wanted):
    """Defines `:pin` and one target for each wanted library.

    Args:
      core: the lock's core library as a dict of name, version, sha256 and
        stands_in_for, or None when the lock was made without one.
      has_core: whether the toolchain supplies a core library.
      libraries: the label of the selected release for each wanted key.
      lock: the lock file's label, for diagnostics.
      lock_path: the lock file's path from the workspace root.
      stale: why the lock cannot be used and what to do, or "" when it can.
      wanted: the wanted libraries' keys, such as "parser_3".
    """
    bosatsu_lock_pin(
        name = "pin",
        core = _TOOLCHAIN_CORE if has_core else None,
        lock_path = lock_path,
        wanted = WANTED_FILE,
        visibility = _PUBLIC,
    )

    # The pin passes the toolchain's core library exactly when there is one,
    # so a lock made the other way is not the one it would write.
    if not stale and has_core != (core != None):
        stale = "{} was made {} a toolchain core library, and the toolchain now has {}; run `{}` to write the lock".format(
            lock,
            "with" if core != None else "without",
            "one" if has_core else "none",
            PIN,
        )
    if stale:
        for key in wanted:
            bosatsu_stale_lock(name = key, reason = stale, visibility = _PUBLIC)
        return
    for key in wanted:
        native.alias(name = key, actual = libraries[key], visibility = _PUBLIC)
    if core != None:
        bosatsu_locked_core(
            name = "core",
            core = _TOOLCHAIN_CORE,
            library_name = core["name"],
            lock = lock,
            sha256 = core["sha256"],
            stands_in_for = core["stands_in_for"],
            version = core["version"],
            visibility = _PUBLIC,
        )
