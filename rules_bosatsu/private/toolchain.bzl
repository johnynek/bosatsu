"""The Bosatsu compiler toolchain: a verified jar and the JDK that runs it."""

load("@rules_java//java/common:java_common.bzl", "java_common")

COMPILER_TOOLCHAIN_TYPE = Label("//:compiler_toolchain_type")

# The release builds the deploy jar for Java 17.
_MINIMUM_JAVA = 17

BosatsuCompilerInfo = provider(
    doc = "How a build action runs the Bosatsu compiler.",
    fields = {
        "compiler_jar": "File: the verified deploy jar.",
        "env": "dict: the action environment, which selects a UTF-8 locale for file names.",
        "java_executable": "string: exec path of the pinned java launcher.",
        "jvm_flags": "list of strings passed to java before -jar.",
        "legacy_interfaces": "bool: the pinned 0.0.71 compiler only accepts direct interfaces.",
        "release_manifest": "File or None: the verified release manifest, if the toolchain came from one. Compile actions never read it.",
        "tools": "depset of Files: the JDK and the jar. Declaring them as tools restarts a persistent worker when either changes.",
    },
)

def _bosatsu_compiler_toolchain_impl(ctx):
    runtime = ctx.attr.java_runtime[java_common.JavaRuntimeInfo]
    if runtime.version < _MINIMUM_JAVA:
        fail("{} needs a Java {} or newer runtime, but {} reports version {}".format(
            ctx.label,
            _MINIMUM_JAVA,
            ctx.attr.java_runtime.label,
            runtime.version,
        ))
    jar = ctx.file.compiler_jar
    compiler = BosatsuCompilerInfo(
        compiler_jar = jar,
        env = ctx.attr._exec_env[_ExecEnvInfo].env,
        java_executable = runtime.java_executable_exec_path,
        jvm_flags = ctx.attr.jvm_flags,
        legacy_interfaces = ctx.attr.legacy_interfaces,
        release_manifest = ctx.file.release_manifest,
        tools = depset([jar], transitive = [runtime.files]),
    )
    return [platform_common.ToolchainInfo(bosatsu_compiler = compiler)]

bosatsu_compiler_toolchain = rule(
    implementation = _bosatsu_compiler_toolchain_impl,
    doc = "Pairs a verified compiler jar with the pinned JDK for the execution platform.",
    attrs = {
        "compiler_jar": attr.label(allow_single_file = [".jar"], cfg = "exec", mandatory = True),
        "java_runtime": attr.label(
            cfg = "exec",
            default = "//private:pinned_jre",
            providers = [java_common.JavaRuntimeInfo],
        ),
        "jvm_flags": attr.string_list(),
        "legacy_interfaces": attr.bool(),
        "release_manifest": attr.label(allow_single_file = [".json"]),
        "_exec_env": attr.label(cfg = "exec", default = "//private:exec_env"),
    },
)

_ExecEnvInfo = provider(doc = "The compiler action environment.", fields = ["env"])

def _exec_env_impl(ctx):
    return [_ExecEnvInfo(env = ctx.attr.env)]

# Reached through an exec-configured attribute, so a select() on its env
# matches the execution platform rather than the target.
bosatsu_exec_env = rule(
    implementation = _exec_env_impl,
    attrs = {"env": attr.string_dict()},
)
