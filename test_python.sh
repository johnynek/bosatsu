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
  --input test_workspace/Bosatsu/IO/Process.bosatsu \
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
import math
import threading

import ProgExt
import Bosatsu.IO.File as FileIO

import os
import sys
import tempfile
from unittest.mock import patch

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
        ok, handle = run(ProgExt.open_file_follow(data_link, (0,)))
        assert ok
        try:
            assert run(ProgExt.read_utf8(handle, 16)) == (True, ProgExt._some("hello"))
        finally:
            assert run(ProgExt.close_handle(handle))[0]
        # CreateNew still fails on an existing link; AppendOrCreate creates
        # a dangling link's target.
        ok, err = run(ProgExt.open_file_follow(data_link, (5, (0,))))
        assert not ok and err[0] == ProgExt._IOERR_ALREADY_EXISTS
        os.symlink("made.txt", os.path.join(parent, "made-link"))
        made_link = ProgExt._BosatsuBytes(os.fsencode(os.path.join(parent, "made-link")))
        ok, handle = run(ProgExt.open_file_follow(made_link, (4, (0,))))
        assert ok
        assert run(ProgExt.close_handle(handle))[0]
        assert os.path.isfile(os.path.join(parent, "made.txt"))

    with tempfile.TemporaryDirectory() as d:
        root = ProgExt._BosatsuBytes(os.fsencode(d))
        ok, file = ProgExt._run_prog_value(ProgExt.native_create_temp_file(ProgExt._some(root), "tmp", ".txt"))
        assert ok and isinstance(file[0], ProgExt._BosatsuBytes)
        assert ProgExt._run_prog_value(ProgExt.close_handle(file[1]))[0]

        # Rename the opened directory and substitute a symlink at the old
        # spelling. Every relative operation must stay with the descriptor.
        original = os.path.join(d, "original")
        moved = os.path.join(d, "moved")
        os.mkdir(original)
        name = ProgExt._BosatsuBytes(b"child")
        base = ProgExt._BosatsuBytes(os.fsencode(original))
        run = ProgExt._run_prog_value
        ok, directory = run(ProgExt.native_open_dir(base))
        assert ok
        try:
            os.rename(original, moved)
            os.symlink(d, original)
            ok, child = run(ProgExt.native_open_at(directory, name, (5, (0,))))
            assert ok
            assert run(ProgExt.close_handle(child))[0]
            assert os.path.isfile(os.path.join(moved, "child"))
            assert not os.path.exists(os.path.join(d, "child"))
            assert not run(ProgExt.native_open_dir(base))[0]
            os.symlink("child", os.path.join(moved, "link"))
            assert not run(ProgExt.native_open_at(directory, ProgExt._BosatsuBytes(b"link"), (0,)))[0]
        finally:
            assert run(ProgExt.close_handle(directory))[0]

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
assert not run(ProgExt.sleep_for(huge))[0]
if os.name == "posix":
    with patch.object(tempfile, "gettempdir", side_effect=FileNotFoundError(2, "no temp directory")), \
         patch.object(tempfile, "mkstemp", side_effect=FileNotFoundError(2, "no temp directory")):
        assert not run(ProgExt.native_create_temp_file(ProgExt._none, "tmp", ""))[0]

timeout_max = getattr(threading, "TIMEOUT_MAX", float("inf"))
assert ProgExt._timeout_seconds_from_nanos(1) == 1e-9
assert ProgExt._timeout_seconds_from_nanos(1_000_001) > 0.001
huge_timeout = ProgExt._timeout_seconds_from_nanos(10 ** 10000)
if math.isfinite(timeout_max):
    assert huge_timeout == timeout_max
else:
    assert math.isfinite(huge_timeout)
PY

PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 -c "import Bosatsu.IO.ProcessWaitMain as ProcessWaitMain; import ProgExt; raise SystemExit(ProgExt.run(ProcessWaitMain.main))"
PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 -m unittest discover "$tmp_dir" -v --pattern "*.py"
