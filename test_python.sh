#!/bin/sh
set -eu

tmp_dir=$(mktemp -d -t bosatsupy-XXXXXXXXXX)
cleanup() {
  rm -rf "$tmp_dir"
}
trap cleanup EXIT

check_ls_output() {
  output="$1"
  printf '%s\n' "$output" | grep -Eq '^listing \.$'
  printf '%s\n' "$output" | grep -Eq '^\[(file|dir|symlink|other|missing)\] '
  printf '%s\n' "$output" | grep -Eq 'test_workspace'
  summary_line=$(printf '%s\n' "$output" | sed -n 's/^listed \([0-9][0-9]*\) entries in \([0-9][0-9]*\) ns$/\1 \2/p')
  [ -n "$summary_line" ]
  reported_count=${summary_line%% *}
  listed_count=$(printf '%s\n' "$output" | grep -Ec '^\[(file|dir|symlink|other|missing)\] ')
  [ "$reported_count" -eq "$listed_count" ]
}

check_create_mode_output() {
  output="$1"
  printf '%s\n' "$output" | grep -Eq '^create_mode_test:ok$'
}

./bosatsuj tool transpile \
  --input test_workspace/Issue1633.bosatsu \
  python --outdir "$tmp_dir"

python3 -m unittest discover "$tmp_dir" -v --pattern "*.py"

./bosatsuj tool transpile \
  --input_dir test_workspace \
  --input test_workspace/Bosatsu/IO/Error.bosatsu \
  --input test_workspace/Bosatsu/Collection/Array.bosatsu \
  --input test_workspace/Bosatsu/Eval.bosatsu \
  --input test_workspace/Bosatsu/Lazy.bosatsu \
  --input test_workspace/Bosatsu/IO/Path.bosatsu \
  --input test_workspace/Bosatsu/IO/Handle.bosatsu \
  --input test_workspace/Bosatsu/IO/Time.bosatsu \
  --input test_workspace/Bosatsu/IO/System.bosatsu \
  --input test_workspace/Bosatsu/IO/Process.bosatsu \
  --input test_workspace/Bosatsu/IO/Random.bosatsu \
  --input test_workspace/Bosatsu/IO/Terminal.bosatsu \
  --input test_workspace/Bosatsu/IO/File.bosatsu \
  --input test_workspace/Bosatsu/IO/Bytes.bosatsu \
  --input test_workspace/Bosatsu/IO/Std.bosatsu \
  --input test_workspace/Bosatsu/IO/CreateModeMain.bosatsu \
  --input test_workspace/Bosatsu/IO/ProcessWaitMain.bosatsu \
  --input test_workspace/Bosatsu/Prog/Concurrent.bosatsu \
  --input test_workspace/Bosatsu/Prog/ConcurrentTest.bosatsu \
  python --outdir "$tmp_dir" \
  --externals test_workspace/Prog.bosatsu_externals \
  --evaluators test_workspace/Prog.bosatsu_eval

ls_output=$(PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 -c "import Bosatsu.LsExample as LsExample; import ProgExt; ProgExt.run(LsExample.main)")
check_ls_output "$ls_output"

create_mode_output=$(PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 -c "import Bosatsu.IO.CreateModeMain as CreateModeMain; import ProgExt; ProgExt.run(CreateModeMain.main)")
check_create_mode_output "$create_mode_output"

PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 - <<'PY'
import errno
import math
import threading

import ProgExt
import Bosatsu.IO.File as FileIO
import Bosatsu.IO.Process as ProcessIO

import os
import sys
import tempfile
from unittest.mock import patch

inherited_stdio = ((0,), (0,), (0,))

def spawn_actions(program, args):
    bosatsu_args = ProgExt.py_to_bosatsu_list(args)
    # Structs are tuples; mixed-arity enums use tagged tuples in Python.
    command = (program, bosatsu_args, (0,), (0,))
    prepared = (
        program,
        bosatsu_args,
        ProgExt._none,
        False,
        ProgExt.py_to_bosatsu_list([]),
    )
    return (
        ("spawn_process", ProgExt.spawn_process(
            program, bosatsu_args, inherited_stdio)),
        ("spawn_command", ProcessIO.spawn_command(command, inherited_stdio)),
        ("spawn_prepared", ProgExt.spawn_prepared(prepared, inherited_stdio)),
    )

# Invalid command strings must be rejected before the host launcher sees them.
invalid_spawn_cases = [
    ("empty program", "", []),
    ("NUL in program", "program\0name", []),
    ("NUL in argument", "program", ["argument\0value"]),
]

def nul_variants(value):
    return [
        value[:index] + "\0" + value[index:]
        for index in range(len(value) + 1)
    ]

for value in ("", "plain", "two words", "λ🙂"):
    for invalid_value in nul_variants(value):
        invalid_spawn_cases.append(("generated NUL program", invalid_value, ["safe"]))
        for argument_index in range(3):
            args = (
                ["safe"] * argument_index
                + [invalid_value]
                + ["safe"] * (2 - argument_index)
            )
            invalid_spawn_cases.append(("generated NUL argument", "program", args))

with patch.object(
    ProgExt.subprocess,
    "Popen",
    side_effect=PermissionError(errno.EACCES, "launcher sentinel"),
) as launch:
    spawn_actions("valid-program", ["argument"])
    launch.assert_not_called()

    with patch.object(
        ProgExt,
        "_stdio_to_popen_arg",
        side_effect=AssertionError("stdio prepared for invalid command"),
    ) as prepare_stdio:
        for case_name, program, args in invalid_spawn_cases:
            for path_name, action in spawn_actions(program, args):
                launch.assert_not_called()
                ok, err = ProgExt._run_prog_value(action)
                assert not ok and err[0] == ProgExt._IOERR_INVALID_ARGUMENT, (
                    case_name, path_name, err)
                launch.assert_not_called()
        prepare_stdio.assert_not_called()

# A valid command preserves empty, spaced, and Unicode arguments and still
# maps a missing executable to NotFound.
valid_program = "bosatsu-missing-test-command"
valid_args = ["", "two words", "λ🙂"]
expected_argv = [valid_program, *valid_args]
for path_name, action in spawn_actions(valid_program, valid_args):
    with patch.object(
        ProgExt.subprocess,
        "Popen",
        side_effect=FileNotFoundError(errno.ENOENT, "missing executable"),
    ) as launch:
        ok, err = ProgExt._run_prog_value(action)
        assert not ok and err[0] == ProgExt._IOERR_NOT_FOUND, (path_name, err)
        launch.assert_called_once()
        assert launch.call_args.args[0] == expected_argv, (
            path_name, launch.call_args.args[0])

# A handle belongs to the run that opened it, and that run closes it on
# the way out. Steps that share a handle are therefore one program: each
# yield runs a Prog in the same run and returns what _run_prog_value would.
def in_one_run(steps):
    def start():
        gen = steps()
        def advance(send):
            try:
                prog = send()
            except StopIteration:
                return ProgExt.pure(())
            attempt = ProgExt.recover(
                ProgExt.flat_map(prog, lambda value: ProgExt.pure((True, value))),
                lambda err: ProgExt.pure((False, err)))
            return ProgExt.flat_map(attempt, lambda result: advance(lambda: gen.send(result)))
        return advance(lambda: next(gen))
    assert ProgExt._run_prog_value(ProgExt.effect(start)) == (True, ())

# Constructing a program must not draw, and an unavailable system
# generator must not fall back to another source.
with patch.object(os, "urandom", side_effect=NotImplementedError) as draw:
    request = ProgExt.random_bytes(32)
    draw.assert_not_called()
    ok, err = ProgExt._run_prog_value(request)
    assert not ok and err[0] == ProgExt._IOERR_UNSUPPORTED
    draw.assert_called_once_with(32)

# Exercise the POSIX bytes API even on filesystems that reject byte FF.
if os.name == "posix":
    root = ProgExt._BosatsuBytes(b"./")
    with patch.object(os, "listdir", return_value=[b"x\xff", b"x\xef\xbf\xbd"]):
        ok, entries = ProgExt._run_prog_value(ProgExt.list_dir(root))
        assert ok
        children = ProgExt._bosatsu_list_to_pylist(entries)
        assert [ProgExt._bytes_view_slice(c) for c in children] == [b"./x\xef\xbf\xbd", b"./x\xff"]
        assert ProgExt.utf8_bytes_to_String(children[-1]) == ProgExt._none
    with patch.dict(os.environ, {"BOSATSU_TEST": os.fsdecode(b"\xff")}):
        ok, err = ProgExt._run_prog_value(ProgExt.get_env("BOSATSU_TEST"))
        assert not ok and err[0] == ProgExt._IOERR_INVALID_UTF8
    assert ProgExt._safe_text("\udcff🙂") == "\ufffd🙂"
    limit = 4096 if sys.platform == "linux" else 1024
    link_name = ProgExt._BosatsuBytes(b"link")
    read_link = ProgExt._run_prog_value
    with patch.object(os, "readlink", return_value=b"x" * (limit - 1)):
        ok, target = read_link(ProgExt.native_read_link(link_name))
        assert ok and ProgExt._bytes_view_slice(target) == b"x" * (limit - 1)
    with patch.object(os, "readlink", return_value=b"x" * limit):
        ok, err = read_link(ProgExt.native_read_link(link_name))
        assert not ok and err[0] == ProgExt._IOERR_NAME_TOO_LONG
    # Use a relative path so an OS alias for the temp directory cannot
    # cause the strict walk to fail before it reaches our symlink.
    with tempfile.TemporaryDirectory(dir=".") as parent:
        real = os.path.join(parent, "real")
        link = os.path.join(parent, "link")
        os.mkdir(real)
        os.symlink("real", link)
        child = ProgExt._BosatsuBytes(os.fsencode(os.path.join(link, "child")))
        run = ProgExt._run_prog_value
        private = (0,)
        assert not run(FileIO.ensure_dirs_no_follow(child, private))[0]
        assert not os.path.exists(os.path.join(real, "child"))
        assert run(FileIO.ensure_dirs(child, private))[0]
        assert os.path.isdir(os.path.join(real, "child"))
        # Bazel stages test data as symlinks: open_file rejects a final
        # symlink, and open_file_follow reads through it.
        target = os.path.join(parent, "data.txt")
        with open(target, "w") as out:
            out.write("hello")
        os.symlink("data.txt", os.path.join(parent, "data-link"))
        data_link = ProgExt._BosatsuBytes(os.fsencode(os.path.join(parent, "data-link")))
        assert not run(ProgExt.open_file(data_link, (0,)))[0]
        def read_through_link():
            ok, handle = yield ProgExt.open_file_follow(data_link, (0,))
            assert ok
            assert (yield ProgExt.read_utf8(handle, 16)) == (True, ProgExt._some("hello"))
            assert (yield ProgExt.close_handle(handle))[0]
        in_one_run(read_through_link)
        # CreateNew still fails on an existing link; AppendOrCreate creates
        # a dangling link's target.
        ok, err = run(ProgExt.open_file_follow(data_link, (5, (0,))))
        assert not ok and err[0] == ProgExt._IOERR_ALREADY_EXISTS
        os.symlink("made.txt", os.path.join(parent, "made-link"))
        made_link = ProgExt._BosatsuBytes(os.fsencode(os.path.join(parent, "made-link")))
        def create_through_link():
            ok, handle = yield ProgExt.open_file_follow(made_link, (4, (0,)))
            assert ok
            assert (yield ProgExt.close_handle(handle))[0]
        in_one_run(create_through_link)
        assert os.path.isfile(os.path.join(parent, "made.txt"))

    with tempfile.TemporaryDirectory() as d:
        root = ProgExt._BosatsuBytes(os.fsencode(d))
        def create_temp_file():
            ok, file = yield ProgExt.native_create_temp_file(ProgExt._some(root), "tmp", ".txt")
            assert ok and isinstance(file[0], ProgExt._BosatsuBytes)
            assert (yield ProgExt.close_handle(file[1]))[0]
        in_one_run(create_temp_file)

        # Rename the opened directory and substitute a symlink at the old
        # spelling. Every relative operation must stay with the descriptor.
        original = os.path.join(d, "original")
        moved = os.path.join(d, "moved")
        os.mkdir(original)
        name = ProgExt._BosatsuBytes(b"child")
        base = ProgExt._BosatsuBytes(os.fsencode(original))
        def stay_with_descriptor():
            ok, directory = yield ProgExt.native_open_dir(base)
            assert ok
            os.rename(original, moved)
            os.symlink(d, original)
            ok, child = yield ProgExt.native_open_at(directory, name, (5, (0,)))
            assert ok
            fd = child.stream.fileno()
            before = os.fstat(fd).st_atime_ns
            assert (yield ProgExt.set_mtime(child, -1250000000))[0]
            ok, metadata = yield ProgExt.stat_handle(child)
            assert ok and metadata[2] == -1250000000
            assert os.fstat(fd).st_atime_ns == before
            ok, err = yield ProgExt.set_mtime(child, 1 << 120)
            assert not ok and err[0] == ProgExt._IOERR_INVALID_ARGUMENT
            assert (yield ProgExt.close_handle(child))[0]
            assert os.path.isfile(os.path.join(moved, "child"))
            assert not os.path.exists(os.path.join(d, "child"))
            assert not (yield ProgExt.native_open_dir(base))[0]
            os.symlink("child", os.path.join(moved, "link"))
            link = ProgExt._BosatsuBytes(b"link")
            assert not (yield ProgExt.native_open_at(directory, link, (0,)))[0]
            assert (yield ProgExt.native_set_mtime_at(directory, link, 2000000000))[0]
            assert os.lstat(os.path.join(moved, "link")).st_mtime_ns == 2000000000
            assert os.stat(os.path.join(moved, "child")).st_mtime_ns == -1250000000
            alias = ProgExt._BosatsuBytes(b"alias")
            assert (yield ProgExt.native_create_hard_link_at(directory, link, directory, alias))[0]
            assert os.path.islink(os.path.join(moved, "alias"))
            assert not os.path.lexists(os.path.join(d, "alias"))
            assert (yield ProgExt.close_handle(directory))[0]
        in_one_run(stay_with_descriptor)

# Arbitrary Bosatsu Int inputs and a missing temp directory must stay
# inside the IO error channel even when the host conversion would fail.
run = ProgExt._run_prog_value
huge = 10 ** 10000
with tempfile.TemporaryFile(buffering=0) as stream:
    handle = ProgExt._CoreHandle(stream, True, True, True)
    assert run(ProgExt.read_bytes(handle, huge)) == (True, ProgExt._none)
    assert run(ProgExt.read_all_bytes(handle, huge))[0]
    assert run(ProgExt.copy_bytes(handle, handle, huge, ProgExt._none))[0]
    assert not run(ProgExt.read_utf8(handle, -huge))[0]

# A nonpositive sleep is already pure before the runner sees it.
assert ProgExt.sleep_for(0) == ProgExt.pure(())
assert ProgExt.sleep_for(-huge) == ProgExt.pure(())

# Even a duration too large for a float stays parked across host waits.
# Move a fake monotonic clock to one second before the exact deadline.
ticks = [0]
def advance(seconds):
    assert 0 < seconds <= 86400
    ticks.append(huge - 1_000_000_000 if len(ticks) == 1 else huge)

with patch.object(ProgExt.time, "monotonic_ns", lambda: ticks[-1]), \
     patch.object(ProgExt.time, "sleep", side_effect=advance) as block:
    assert run(ProgExt.sleep_for(huge)) == (True, ())
    assert block.call_count == 2
    block.assert_called_with(1.0)

with patch.object(ProgExt.time, "sleep", side_effect=OSError("timer fault")):
    try:
        run(ProgExt.sleep_for(huge))
    except OSError as err:
        assert str(err) == "timer fault"
    else:
        raise AssertionError("a host timer fault must escape the run")

if os.name == "posix":
    with patch.object(tempfile, "gettempdir", side_effect=FileNotFoundError(2, "no temp directory")), \
         patch.object(tempfile, "mkstemp", side_effect=FileNotFoundError(2, "no temp directory")):
        assert not run(ProgExt.native_create_temp_file(ProgExt._none, "tmp", ""))[0]

# Bosatsu/IO/System: each rule, with the host's answer replaced.
def system_value(prog):
    ok, value = ProgExt._run_prog_value(prog)
    assert ok, value
    return value

def system_error(prog):
    ok, err = ProgExt._run_prog_value(prog)
    assert not ok, err
    return err[0]

def home_bytes():
    home = system_value(ProgExt.home_dir)
    return None if home == ProgExt._none else ProgExt._bytes_view_slice(home[1])

if os.name == "posix":
    import pwd
    import platform
    import socket
    from types import SimpleNamespace

    start_dir = os.getcwd()
    moved_dir = tempfile.mkdtemp()
    os.chdir(moved_dir)
    try:
        # The temporary directory can be a symlink. getcwd names the target.
        assert ProgExt._bytes_view_slice(system_value(ProgExt.working_dir)) == os.fsencode(os.path.realpath(moved_dir))
        os.rmdir(moved_dir)
        assert system_error(ProgExt.working_dir) == ProgExt._IOERR_NOT_FOUND
    finally:
        os.chdir(start_dir)
    with patch.object(os, "getcwdb", return_value=b"/not/utf8/\xff"):
        assert ProgExt._bytes_view_slice(system_value(ProgExt.working_dir)) == b"/not/utf8/\xff"

    account = SimpleNamespace(pw_dir="/account/home")
    with patch.object(pwd, "getpwuid", return_value=account):
        with patch.dict(os.environ, {"HOME": "/bosatsu/home"}):
            assert home_bytes() == b"/bosatsu/home"
        with patch.dict(os.environ, {"HOME": os.fsdecode(b"/not/utf8/\xff")}):
            assert home_bytes() == b"/not/utf8/\xff"
        with patch.dict(os.environ, {"HOME": "bosatsu/home"}):
            assert home_bytes() is None
        # An empty $HOME counts as unset.
        with patch.dict(os.environ, {"HOME": ""}):
            assert home_bytes() == b"/account/home"
        with patch.dict(os.environ):
            os.environ.pop("HOME", None)
            assert home_bytes() == b"/account/home"
    with patch.dict(os.environ, {"HOME": ""}):
        with patch.object(pwd, "getpwuid", side_effect=KeyError("no such user")):
            assert home_bytes() is None
        with patch.object(pwd, "getpwuid", return_value=SimpleNamespace(pw_dir="")):
            assert home_bytes() is None

    assert system_value(ProgExt.hostname) == socket.gethostname()
    with patch.object(socket, "gethostname", return_value="host\udcff"):
        assert system_error(ProgExt.hostname) == ProgExt._IOERR_INVALID_UTF8

    assert system_value(ProgExt.process_id) == os.getpid()
    assert system_value(ProgExt.native_platform) == (sys.platform, platform.machine())

    assert system_value(ProgExt.available_parallelism) >= 1
    with patch.object(os, "process_cpu_count", create=True, return_value=3):
        assert system_value(ProgExt.available_parallelism) == 3
    with patch.object(os, "process_cpu_count", create=True, return_value=None):
        with patch.object(os, "cpu_count", return_value=5):
            assert system_value(ProgExt.available_parallelism) == 5
        with patch.object(os, "cpu_count", return_value=None):
            assert system_value(ProgExt.available_parallelism) == 1
    if not hasattr(os, "process_cpu_count"):
        with patch.object(os, "sched_getaffinity", create=True, return_value={0, 1}):
            assert system_value(ProgExt.available_parallelism) == 2
        with patch.object(os, "sched_getaffinity", create=True, side_effect=OSError(22, "no affinity")), \
             patch.object(os, "cpu_count", return_value=7):
            assert system_value(ProgExt.available_parallelism) == 7

# Bosatsu/IO/Terminal: the answer for each kind of descriptor, then the
# transpiled use_color and display_width against a real terminal.
import io
import Bosatsu.IO.Terminal as Terminal

AUTO, ALWAYS, NEVER = 0, 1, 2

def terminal_handle(stream):
    return ProgExt._CoreHandle(stream, True, True, True)

def columns_and_rows(handle):
    size = system_value(ProgExt.terminal_size(handle))
    return None if size == ProgExt._none else size[1]

# use_color and display_width with the three variables they read set to
# exactly these values. None unsets a variable.
def with_terminal_env(no_color, term, columns, prog):
    with patch.dict(os.environ):
        for name, value in (("NO_COLOR", no_color), ("TERM", term), ("COLUMNS", columns)):
            if value is None:
                os.environ.pop(name, None)
            else:
                os.environ[name] = value
        return system_value(prog)

# A stream with no descriptor behind it cannot be asked. The utilities
# answer for plain text instead of failing.
no_descriptor = terminal_handle(io.BytesIO())
assert system_error(ProgExt.is_terminal(no_descriptor)) == ProgExt._IOERR_UNSUPPORTED
assert system_error(ProgExt.terminal_size(no_descriptor)) == ProgExt._IOERR_UNSUPPORTED
assert not with_terminal_env(None, "xterm", None, Terminal.use_color(no_descriptor, AUTO))
assert with_terminal_env(None, "xterm", None, Terminal.use_color(no_descriptor, ALWAYS))
assert with_terminal_env(None, None, None, Terminal.display_width(no_descriptor, 61)) == 61
assert with_terminal_env(None, None, "44", Terminal.display_width(no_descriptor, 61)) == 44

with tempfile.TemporaryFile() as regular_file:
    regular = terminal_handle(regular_file)
    assert system_value(ProgExt.is_terminal(regular)) == 0
    assert columns_and_rows(regular) is None
    assert not with_terminal_env(None, "xterm", None, Terminal.use_color(regular, AUTO))
    assert with_terminal_env(None, None, None, Terminal.display_width(regular, 61)) == 61
    assert system_value(ProgExt.close_handle(regular)) == ()
    assert system_error(ProgExt.is_terminal(regular)) == ProgExt._IOERR_BAD_FILE_DESCRIPTOR
    assert system_error(ProgExt.terminal_size(regular)) == ProgExt._IOERR_BAD_FILE_DESCRIPTOR
    # A closed handle is not a reason for the utilities to fail either.
    assert not with_terminal_env(None, "xterm", None, Terminal.use_color(regular, AUTO))
    assert with_terminal_env(None, None, None, Terminal.display_width(regular, 61)) == 61

if os.name == "posix":
    import fcntl
    import struct
    import termios

    pipe_read, pipe_write = os.pipe()
    with os.fdopen(pipe_read, "rb", buffering=0) as read_end, \
         os.fdopen(pipe_write, "wb", buffering=0) as write_end:
        for end in (terminal_handle(read_end), terminal_handle(write_end)):
            assert system_value(ProgExt.is_terminal(end)) == 0
            assert columns_and_rows(end) is None

    # An open handle over a descriptor that is not open is not a terminal.
    class NotOpen:
        def __init__(self, fd):
            self.fd = fd

        def fileno(self):
            return self.fd

    spare_read, spare_write = os.pipe()
    os.close(spare_read)
    os.close(spare_write)
    not_open = terminal_handle(NotOpen(spare_write))
    assert system_value(ProgExt.is_terminal(not_open)) == 0
    assert columns_and_rows(not_open) is None

    def set_window(fd, columns, rows):
        fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, columns, 0, 0))

    try:
        controller, terminal_fd = os.openpty()
    except OSError:
        # A host with no pseudo-terminals to hand out cannot run the rest.
        controller, terminal_fd = None, None
        print("skipping Bosatsu/IO/Terminal terminal cases: no pseudo-terminal")
    if terminal_fd is not None:
        with os.fdopen(controller, "r+b", buffering=0), \
             os.fdopen(terminal_fd, "r+b", buffering=0) as terminal_stream:
            terminal = terminal_handle(terminal_stream)
            assert system_value(ProgExt.is_terminal(terminal)) == 1

            set_window(terminal_fd, 132, 43)
            assert columns_and_rows(terminal) == (132, 43)
            set_window(terminal_fd, 80, 24)
            assert columns_and_rows(terminal) == (80, 24)
            # A terminal that reports zero for either has no size.
            for columns, rows in ((0, 24), (80, 0), (0, 0)):
                set_window(terminal_fd, columns, rows)
                assert columns_and_rows(terminal) is None
                assert with_terminal_env(None, None, None, Terminal.display_width(terminal, 61)) == 61
            # A terminal that fails the size query has no size.
            with patch.object(os, "get_terminal_size", side_effect=OSError(25, "no size")):
                assert columns_and_rows(terminal) is None
            set_window(terminal_fd, 132, 43)

            # use_color: (choice, NO_COLOR, TERM) -> color on a terminal.
            color_cases = [
                (AUTO, None, "xterm-256color", True),
                (AUTO, None, None, True),
                (AUTO, None, "", True),
                (AUTO, None, "dumb", False),
                (AUTO, None, "DUMB", True),
                (AUTO, "", "xterm", True),
                (AUTO, "", "dumb", False),
                (AUTO, "1", "xterm", False),
                (AUTO, "0", "xterm", False),
                (AUTO, "1", None, False),
                (ALWAYS, "1", "dumb", True),
                (ALWAYS, None, "xterm", True),
                (NEVER, None, "xterm", False),
                (NEVER, "", "xterm-256color", False),
            ]
            for choice, no_color, term, expected in color_cases:
                found = with_terminal_env(no_color, term, None, Terminal.use_color(terminal, choice))
                assert bool(found) == expected, (choice, no_color, term, found)
            # A value that is not UTF-8 is a set NO_COLOR that cannot be
            # read, so there is no color.
            not_utf8 = os.fsdecode(b"\xff")
            assert not with_terminal_env(not_utf8, "xterm", None, Terminal.use_color(terminal, AUTO))
            assert not with_terminal_env(None, not_utf8, None, Terminal.use_color(terminal, AUTO))

            # display_width: COLUMNS -> width on a 132 column terminal.
            width_cases = [
                (None, 132),
                ("100", 100),
                ("1", 1),
                ("", 132),
                ("0", 132),
                ("-5", 132),
                ("wide", 132),
                ("80 ", 132),
                (not_utf8, 132),
            ]
            for columns, expected in width_cases:
                found = with_terminal_env(None, None, columns, Terminal.display_width(terminal, 61))
                assert found == expected, (columns, found)
            # COLUMNS wins over the default when the terminal has no size.
            set_window(terminal_fd, 0, 0)
            assert with_terminal_env(None, None, "100", Terminal.display_width(terminal, 61)) == 100

            assert system_value(ProgExt.close_handle(terminal)) == ()
            assert system_error(ProgExt.is_terminal(terminal)) == ProgExt._IOERR_BAD_FILE_DESCRIPTOR
            assert system_error(ProgExt.terminal_size(terminal)) == ProgExt._IOERR_BAD_FILE_DESCRIPTOR

timeout_max = getattr(threading, "TIMEOUT_MAX", float("inf"))
assert ProgExt._timeout_seconds_from_nanos(1) == 1e-9
assert ProgExt._timeout_seconds_from_nanos(1_000_001) > 0.001
huge_timeout = ProgExt._timeout_seconds_from_nanos(10 ** 10000)
if math.isfinite(timeout_max):
    assert huge_timeout == timeout_max
else:
    assert math.isfinite(huge_timeout)
PY

# What a run owns: ProgExt closes the handles and reaps the children that
# a program leaves behind. Most programs here are built from the runtime's
# own constructors. The fiber cases use the transpiled Bosatsu/Prog/Concurrent.
PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 - <<'PY'
import errno
import os
import subprocess
import sys
import tempfile
import time
import unittest

import ProgExt
import Bosatsu.Prog.Concurrent as Concurrent

run = ProgExt._run_prog_value
READ = (0,)
APPEND_OR_CREATE = (4, (0,))
PIPE = (1,)
NULL = (2,)
SIGKILLED = 128 + 9
SLEEPER = "import time; time.sleep(60)"

# Write a program as a generator: each yield runs a Prog in the same run
# and returns what _run_prog_value would, and the generator's return value
# is the program's result.
def script(steps):
    def start():
        gen = steps()
        def advance(send):
            try:
                prog = send()
            except StopIteration as done:
                return ProgExt.pure(done.value)
            attempt = ProgExt.recover(
                ProgExt.flat_map(prog, lambda value: ProgExt.pure((True, value))),
                lambda err: ProgExt.pure((False, err)))
            return ProgExt.flat_map(attempt, lambda result: advance(lambda: gen.send(result)))
        return advance(lambda: next(gen))
    return ProgExt.effect(start)

def must(result):
    ok, value = result
    assert ok, value
    return value

def spawn(code, stdio=(NULL, NULL, NULL)):
    args = ProgExt.py_to_bosatsu_list(["-c", code])
    return ProgExt.spawn_process(sys.executable, args, stdio)

def is_open(fd):
    try:
        os.fstat(fd)
        return True
    except OSError as exc:
        assert exc.errno == errno.EBADF, exc
        return False

# Stands in for a handle's stream to record each close attempt, with the
# exit status its child had at that moment.
class Recorded:
    def __init__(self, handle, name=None, log=None, child=None):
        self.stream = handle.stream
        self.name = name
        self.log = [] if log is None else log
        self.child = child
        handle.stream = self

    def fileno(self):
        return self.stream.fileno()

    def close(self):
        status = None if self.child is None else self.child.process.returncode
        self.log.append((self.name, status))
        self.stream.close()

    @property
    def closed(self):
        return self.stream.closed

@unittest.skipUnless(os.name == "posix", "descriptor and signal checks are POSIX")
class RunOwnershipTest(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = scratch.name
        self.dir = ProgExt._BosatsuBytes(os.fsencode(self.root))
        self.file_name = os.path.join(self.root, "data.txt")
        with open(self.file_name, "w") as out:
            out.write("hello")
        self.file = ProgExt._BosatsuBytes(os.fsencode(self.file_name))
        self.children = []
        self.addCleanup(self.stop_children)

    # A broken teardown must not leave sleepers behind the test run.
    def stop_children(self):
        for proc in self.children:
            # Some tests replace these methods on the instance.
            subprocess.Popen.kill(proc.process)
            subprocess.Popen.wait(proc.process)

    def child(self, spawn_result):
        self.children.append(spawn_result[0])
        return spawn_result

    def assert_reaped(self, proc, exit_code):
        self.assertEqual(proc.exit_code, exit_code)
        self.assertIsNone(proc.owner)
        # Popen holds a status only after it has waited for the child, and
        # the host then has no such child left to wait for.
        self.assertIsNotNone(proc.process.returncode)
        with self.assertRaises(ChildProcessError):
            os.waitpid(proc.process.pid, os.WNOHANG)

    def assert_closed(self, handle, fd):
        self.assertTrue(handle.closed)
        self.assertIsNone(handle.owner)
        self.assertFalse(is_open(fd))

    # Opens the file and notes the handle, whoever ends up receiving it.
    def opening(self, seen):
        def note(handle):
            def fn():
                seen.append((handle, handle.stream.fileno()))
                return ProgExt.pure(handle)
            return ProgExt.effect(fn)
        return ProgExt.flat_map(ProgExt.open_file(self.file, READ), note)

    def test_leaked_file_is_closed(self):
        seen = {}
        def steps():
            handle = must((yield ProgExt.open_file(self.file, READ)))
            seen["handle"] = handle
            seen["fd"] = handle.stream.fileno()
            assert is_open(seen["fd"])
            return 7
        self.assertEqual(run(script(steps)), (True, 7))
        self.assert_closed(seen["handle"], seen["fd"])
        # The handle does not outlive its run.
        ok, err = run(ProgExt.read_utf8(seen["handle"], 1))
        self.assertFalse(ok)
        self.assertEqual(err[0], ProgExt._IOERR_BAD_FILE_DESCRIPTOR)

    def test_closed_handle_is_not_closed_again(self):
        opens = {
            "file": ProgExt.open_file(self.file, READ),
            "dir": ProgExt.native_open_dir(self.dir),
        }
        for name, open_prog in opens.items():
            with self.subTest(name):
                def steps():
                    handle = must((yield open_prog))
                    fd = handle.stream.fileno()
                    recorded = Recorded(handle)
                    must((yield ProgExt.close_handle(handle)))
                    assert handle.owner is None
                    # The host hands out the lowest free descriptor, which
                    # is the one just closed. A second close of the handle
                    # would now close this unrelated descriptor.
                    other = os.open(self.file_name, os.O_RDONLY)
                    assert other == fd, (other, fd)
                    return (recorded, other)
                ok, (recorded, other) = run(script(steps))
                self.assertTrue(ok)
                try:
                    self.assertEqual(len(recorded.log), 1)
                    self.assertTrue(is_open(other))
                finally:
                    if is_open(other):
                        os.close(other)

    def test_leaked_child_is_killed_and_reaped(self):
        announce = "import sys; sys.stdout.write('up'); sys.stdout.flush(); " + SLEEPER
        def steps():
            proc, _, stdout, _ = self.child(must((yield spawn(announce, (NULL, PIPE, NULL)))))
            # The child is running its sleep when the program returns.
            assert must((yield ProgExt.read_utf8(stdout[1], 2))) == ProgExt._some("up")
            return proc
        started = time.monotonic()
        ok, proc = run(script(steps))
        elapsed = time.monotonic() - started
        self.assertTrue(ok)
        self.assertLess(elapsed, 20.0)
        self.assert_reaped(proc, SIGKILLED)

    def test_collected_child_is_left_alone(self):
        def wait(proc):
            return ProgExt.wait_process(proc)

        def wait_timeout(proc):
            return ProgExt.flat_map(
                ProgExt.wait_timeout_process(proc, 30_000_000_000),
                lambda code: ProgExt.pure(code[1]))

        def poll(proc):
            def again(code):
                if code[0]:
                    return ProgExt.pure(code[1])
                return ProgExt.flat_map(ProgExt.sleep_for(5_000_000), lambda _: poll(proc))
            return ProgExt.flat_map(ProgExt.poll_process(proc), again)

        for collect in (wait, wait_timeout, poll):
            with self.subTest(collect.__name__):
                def steps():
                    proc = self.child(must((yield spawn("raise SystemExit(3)"))))[0]
                    assert proc.owner is not None
                    assert must((yield collect(proc))) == 3
                    assert proc.owner is None
                    # Anything teardown still asked of the child shows here.
                    calls = []
                    for name in ("kill", "terminate", "send_signal", "wait", "poll"):
                        setattr(proc.process, name, lambda *args, _name=name, **kw: calls.append(_name))
                    return (proc, calls)
                ok, (proc, calls) = run(script(steps))
                self.assertTrue(ok)
                self.assertEqual(calls, [])
                self.assertEqual(proc.exit_code, 3)

    def test_every_kind_of_leaked_handle_is_closed_after_the_children(self):
        log = []
        seen = {}
        lent_name = os.path.join(self.root, "lent.txt")
        lent_path = ProgExt._BosatsuBytes(os.fsencode(lent_name))
        def steps():
            directory = must((yield ProgExt.native_open_dir(self.dir)))
            temp = must((yield ProgExt.native_create_temp_file(ProgExt._some(self.dir), "own", ".tmp")))[1]
            lent = must((yield ProgExt.open_file(lent_path, APPEND_OR_CREATE)))
            proc, stdin, stdout, stderr = self.child(
                must((yield spawn(SLEEPER, (PIPE, PIPE, (3, lent))))))
            assert stderr == ProgExt._none
            handles = (("dir", directory), ("temp", temp), ("lent", lent),
                       ("stdin", stdin[1]), ("stdout", stdout[1]))
            for name, handle in handles:
                seen[name] = (handle, handle.stream.fileno())
                Recorded(handle, name, log, proc)
            seen["proc"] = proc
        self.assertEqual(run(script(steps)), (True, None))
        self.assert_reaped(seen["proc"], SIGKILLED)
        # Newest first, and each close saw the child already collected,
        # the lent handle included.
        killed = seen["proc"].process.returncode
        self.assertEqual(log, [
            ("stdout", killed), ("stdin", killed), ("lent", killed),
            ("temp", killed), ("dir", killed)])
        for name in ("dir", "temp", "lent", "stdin", "stdout"):
            with self.subTest(name):
                self.assert_closed(*seen[name])

    def test_failed_close_fails_the_run_and_releases_the_rest(self):
        seen = {}
        def steps():
            first = must((yield ProgExt.open_file(self.file, READ)))
            broken = must((yield ProgExt.open_file(self.file, READ)))
            last = must((yield ProgExt.native_open_dir(self.dir)))
            seen["proc"] = self.child(must((yield spawn(SLEEPER))))[0]
            seen["first"] = (first, first.stream.fileno())
            seen["broken"] = broken
            seen["last"] = (last, last.stream.fileno())
            # Close the descriptor behind the runtime's back.
            os.close(broken.stream.fileno())
            return 0
        with self.assertRaises(Exception) as raised:
            run(script(steps))
        self.assertIn("Prog teardown failed: closing a handle", str(raised.exception))
        self.assertIsInstance(raised.exception.__cause__, OSError)
        self.assertEqual(raised.exception.__cause__.errno, errno.EBADF)
        self.assertTrue(seen["broken"].closed)
        self.assertIsNone(seen["broken"].owner)
        self.assert_closed(*seen["first"])
        self.assert_closed(*seen["last"])
        self.assert_reaped(seen["proc"], SIGKILLED)

    def test_failed_kill_is_reported_first_and_releases_the_rest(self):
        seen = {}
        def refuse():
            raise PermissionError(errno.EPERM, "refused")
        def steps():
            handle = must((yield ProgExt.open_file(self.file, READ)))
            broken = must((yield ProgExt.open_file(self.file, READ)))
            stubborn = self.child(must((yield spawn(SLEEPER))))[0]
            other = self.child(must((yield spawn(SLEEPER))))[0]
            seen["handle"] = (handle, handle.stream.fileno())
            seen["stubborn"] = stubborn
            seen["other"] = other
            stubborn.process.kill = refuse
            os.close(broken.stream.fileno())
            return 0
        with self.assertRaises(Exception) as raised:
            run(script(steps))
        self.assertIn("Prog teardown failed: killing a child", str(raised.exception))
        self.assertIsInstance(raised.exception.__cause__, PermissionError)
        self.assert_reaped(seen["other"], SIGKILLED)
        self.assert_closed(*seen["handle"])
        # The run is over and owns nothing, even the child it could not kill.
        stubborn = seen["stubborn"]
        self.assertIsNone(stubborn.owner)
        self.assertIsNone(stubborn.process.poll())

    def test_host_fault_in_an_effect_still_tears_down(self):
        class HostFault(Exception):
            pass
        seen = {}
        def fault():
            raise HostFault("boom")
        def steps():
            handle = must((yield ProgExt.open_file(self.file, READ)))
            seen["handle"] = (handle, handle.stream.fileno())
            seen["proc"] = self.child(must((yield spawn(SLEEPER))))[0]
            if seen.get("break_teardown"):
                broken = must((yield ProgExt.open_file(self.file, READ)))
                os.close(broken.stream.fileno())
            yield ProgExt.effect(fault)
        # The fault that ended the run is the one reported, with or without
        # a teardown failure after it.
        for break_teardown in (False, True):
            with self.subTest(break_teardown=break_teardown):
                seen["break_teardown"] = break_teardown
                with self.assertRaises(HostFault):
                    run(script(steps))
                self.assert_closed(*seen["handle"])
                self.assert_reaped(seen["proc"], SIGKILLED)
        self.assertIsNone(getattr(ProgExt._scheduling, "run", None))

    def test_handle_of_a_race_loser_is_closed(self):
        seen = []
        ok, winner = run(Concurrent.race(
            self.opening(seen), self.opening(seen), lambda left, right: left))
        self.assertTrue(ok)
        # Both opens succeeded, and the program received one handle.
        self.assertEqual(len(seen), 2)
        self.assertIn(winner, [handle for handle, _ in seen])
        for handle, fd in seen:
            self.assert_closed(handle, fd)

    def test_handle_of_a_canceled_fiber_is_closed(self):
        seen = []
        holding = ProgExt.flat_map(
            self.opening(seen),
            lambda _: ProgExt.flat_map(ProgExt.sleep_for(60_000_000_000), lambda _: ProgExt.pure(0)))
        started = time.monotonic()
        result = run(Concurrent.race(holding, ProgExt.pure(1), lambda left, right: left))
        self.assertEqual(result, (True, 1))
        self.assertLess(time.monotonic() - started, 20.0)
        # The fiber was canceled in its sleep and delivered its handle to
        # nobody.
        (handle, fd), = seen
        self.assert_closed(handle, fd)

    def test_consecutive_runs_do_not_share_resources(self):
        seen = {}
        def first():
            handle = must((yield ProgExt.open_file(self.file, READ)))
            seen["first"] = (handle, handle.stream.fileno(), Recorded(handle))
        def second():
            assert seen["first"][0].closed
            handle = must((yield ProgExt.open_file(self.file, READ)))
            seen["second"] = (handle, handle.stream.fileno())
            assert list(handle.owner.handles) == [handle]
        self.assertTrue(run(script(first))[0])
        handle, fd, recorded = seen["first"]
        self.assert_closed(handle, fd)
        self.assertTrue(run(script(second))[0])
        self.assert_closed(*seen["second"])
        # The second teardown did not reach the first run's handle.
        self.assertEqual(len(recorded.log), 1)

    def test_nested_run_has_its_own_registry(self):
        seen = {}
        def inner():
            handle = must((yield ProgExt.open_file(self.file, READ)))
            seen["inner"] = (handle, handle.stream.fileno())
        def outer():
            before = must((yield ProgExt.open_file(self.file, READ)))
            assert run(script(inner))[0]
            assert seen["inner"][0].closed and not is_open(seen["inner"][1])
            assert not before.closed and is_open(before.stream.fileno())
            # The outer run is current again after the inner one.
            after = must((yield ProgExt.open_file(self.file, READ)))
            assert after.owner is before.owner
            seen["outer"] = ((before, before.stream.fileno()), (after, after.stream.fileno()))
        self.assertTrue(run(script(outer))[0])
        for handle, fd in seen["outer"]:
            self.assert_closed(handle, fd)

    def test_resource_acquired_outside_a_run_is_unowned(self):
        tag, handle = ProgExt.open_file(self.file, READ)[1]()
        self.assertEqual(tag, 0)
        fd = handle.stream.fileno()
        self.assertIsNone(handle.owner)
        tag, spawned = spawn("pass")[1]()
        self.assertEqual(tag, 0)
        proc = self.child(spawned)[0]
        self.assertIsNone(proc.owner)
        # A run that uses them does not come to own them.
        def steps():
            assert must((yield ProgExt.read_utf8(handle, 5))) == ProgExt._some("hello")
            assert must((yield ProgExt.wait_process(proc))) == 0
        self.assertTrue(run(script(steps))[0])
        self.assertFalse(handle.closed)
        self.assertTrue(is_open(fd))
        self.assertEqual(run(ProgExt.close_handle(handle)), (True, ()))
        self.assertFalse(is_open(fd))

    def test_stdio_and_capture_are_not_owned(self):
        prepared = (sys.executable, ProgExt.py_to_bosatsu_list(["-c", "print('out')"]),
                    ProgExt._none, False, ProgExt._none)
        limits = (ProgExt._none, ProgExt._none, 1_000_000_000, 1 << 20)
        def steps():
            current = ProgExt._scheduling.run
            must((yield ProgExt.write_utf8(ProgExt.stderr_handle, "")))
            code, out, _ = must((yield ProgExt.capture_prepared(prepared, ProgExt._none, limits)))
            assert code == 0 and ProgExt._bytes_view_slice(out) == b"out\n"
            assert not current.handles and not current.children
        self.assertTrue(run(script(steps))[0])
        for handle in (ProgExt.stdin_handle, ProgExt.stdout_handle, ProgExt.stderr_handle):
            self.assertIsNone(handle.owner)
            self.assertFalse(handle.closed)
            self.assertFalse(handle.stream.closed)

unittest.main(verbosity=2)
PY

PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 -c "import Bosatsu.IO.ProcessWaitMain as ProcessWaitMain; import ProgExt; raise SystemExit(ProgExt.run(ProcessWaitMain.main))"
PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 -m unittest discover "$tmp_dir" -v --pattern "*.py"
