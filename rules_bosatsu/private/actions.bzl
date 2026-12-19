"""Registers actions that run a file-oriented `bosatsu tool` operation."""

load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

_PATH_MAPPING = {"supports-path-mapping": "1"}

def write_bosatsu_json(ctx, output, segments, suffix):
    """Writes JSON with the same exec paths as the compiler consuming it.

    Each segment is (prefix, values, map_each). Keep Files in values until
    map_each runs so Bazel can map their paths, including inside JSON strings.
    Already encoded values without paths can use None for map_each.
    """
    content = ctx.actions.args()
    content.set_param_file_format("multiline")
    for prefix, values, map_each in segments:
        content.add(prefix)
        content.add_joined(values, join_with = ",", map_each = map_each, omit_if_empty = False)
    content.add(suffix)
    ctx.actions.write(output, content, execution_requirements = _PATH_MAPPING)

def bosatsu_compiler(ctx):
    """Returns the BosatsuCompilerInfo of the resolved compiler toolchain."""
    return ctx.toolchains[COMPILER_TOOLCHAIN_TYPE].bosatsu_compiler

def bosatsu_tool_args(ctx, operation):
    """Starts the argument list for one registered worker operation.

    Add the operation's flags and file arguments to the result, then pass it
    to `run_bosatsu_tool`.
    """
    args = ctx.actions.args()
    args.add(operation)
    return args

def run_bosatsu_tool(ctx, *, args, inputs, outputs, progress_message):
    """Runs one `tool bazel-worker` operation through the compiler toolchain.

    The command is `java -jar bosatsu.jar tool bazel-worker @params`. The
    params file holds the operation and its arguments, one per line. As a
    one-shot action the dispatcher expands that file; in worker mode Bazel
    starts `java -jar bosatsu.jar tool bazel-worker --persistent_worker` and
    sends the same lines as the request's arguments.

    Args:
      ctx: the rule context. The rule must declare the compiler toolchain type.
      args: the Args from `bosatsu_tool_args`, with the operation's arguments.
      inputs: a depset of the files the operation reads.
      outputs: the declared files the operation writes.
      progress_message: the action progress message.
    """
    compiler = bosatsu_compiler(ctx)
    launch = ctx.actions.args()
    launch.add_all(compiler.jvm_flags)
    launch.add("-jar", compiler.compiler_jar)
    launch.add_all(["tool", "bazel-worker"])

    args.set_param_file_format("multiline")
    args.use_param_file("@%s", use_always = True)

    ctx.actions.run(
        executable = compiler.java_executable,
        arguments = [launch, args],
        inputs = inputs,
        tools = compiler.tools,
        outputs = outputs,
        env = compiler.env,
        # Share both strategy selection and the JVM across compiler operations.
        # Everything specific to a request is in the final params file.
        mnemonic = "Bosatsu",
        progress_message = progress_message,
        execution_requirements = _PATH_MAPPING | {
            "requires-worker-protocol": "json",
            "supports-workers": "1",
        },
        toolchain = COMPILER_TOOLCHAIN_TYPE,
        use_default_shell_env = False,
    )
