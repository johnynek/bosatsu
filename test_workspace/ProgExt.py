# Prog is an ADT with the following values:
# Pure(a) => (0, a)
# Raise(e) => (1, e)
# FlatMap(p, f) => (2, p, f)
# Recover(p, f) => (3, p, f)
# ApplyFix(a, f) => (4, a, f)
# Effect(f) => (5, f)

import codecs
import collections
import errno as _errno
import heapq
import io
import math
import os
from pathlib import Path
import select
import stat as _stat
import struct as _struct
import subprocess
import sys
import tempfile
import threading
import time
from typing import Optional, Tuple, Union

def pure(a): return (0, a)
def raise_error(e): return (1, e)
def flat_map(p, f):
  # Keep the program tree as-is. The evaluator loop already handles nested
  # FlatMap nodes iteratively, while recursive reassociation can overflow
  # Python's call stack on deep left-associated chains.
  return (2, p, f)

def recover(p, f):
  # As with flat_map above, avoid recursive tree rewrites here and let the
  # evaluator handle nested Recover nodes iteratively.
  return (3, p, f)
def apply_fix(a, f): return (4, a, f)
# this is a thunk we run
def effect(f): return (5, f)

_pure_unit = pure(())
_observe_sink = ()

def observe(value):
  def fn():
    global _observe_sink
    _observe_sink = value
    _observe_sink = ()
    return _pure_unit
  return effect(fn)

class _BosatsuVar:
    __slots__ = ("_value", "_lock")

    def __init__(self, value):
        self._value = value
        self._lock = threading.Lock()

def _as_bosatsu_var(value):
    if isinstance(value, _BosatsuVar):
        return value
    return None

def new_var(initial):
    return effect(lambda: pure(_BosatsuVar(initial)))

def get(var_value):
    def fn():
        cell = _as_bosatsu_var(var_value)
        if cell is None:
            raise ValueError(f"invalid Var value: {var_value!r}")
        with cell._lock:
            return pure(cell._value)

    return effect(fn)

def set(var_value, value):
    def fn():
        cell = _as_bosatsu_var(var_value)
        if cell is None:
            raise ValueError(f"invalid Var value: {var_value!r}")
        with cell._lock:
            cell._value = value
            return _pure_unit

    return effect(fn)

def swap(var_value, new_value):
    def fn():
        cell = _as_bosatsu_var(var_value)
        if cell is None:
            raise ValueError(f"invalid Var value: {var_value!r}")
        with cell._lock:
            old_value = cell._value
            cell._value = new_value
            return pure(old_value)

    return effect(fn)

def update(var_value, callback):
    def fn():
        cell = _as_bosatsu_var(var_value)
        if cell is None:
            raise ValueError(f"invalid Var value: {var_value!r}")
        with cell._lock:
            updated = callback(cell._value)
            if not isinstance(updated, tuple) or len(updated) != 2:
                raise ValueError(f"invalid Var update result: {updated!r}")
            next_value, result = updated
            cell._value = next_value
            return pure(result)

    return effect(fn)

_IOERR_NOT_FOUND = 0
_IOERR_ACCESS_DENIED = 1
_IOERR_ALREADY_EXISTS = 2
_IOERR_NOT_DIRECTORY = 3
_IOERR_IS_DIRECTORY = 4
_IOERR_NOT_EMPTY = 5
_IOERR_TOO_MANY_OPEN_FILES = 6
_IOERR_READ_ONLY_FILESYSTEM = 7
_IOERR_CROSS_DEVICE_LINK = 8
_IOERR_NO_SPACE = 9
_IOERR_QUOTA_EXCEEDED = 10
_IOERR_NAME_TOO_LONG = 11
_IOERR_INVALID_ARGUMENT = 12
_IOERR_INVALID_UTF8 = 13
_IOERR_BAD_FILE_DESCRIPTOR = 14
_IOERR_INTERRUPTED = 15
_IOERR_WOULD_BLOCK = 16
_IOERR_TIMED_OUT = 17
_IOERR_BROKEN_PIPE = 18
_IOERR_UNSUPPORTED = 19
_IOERR_OTHER = 20
_POSIX_MODE_MASK = 0o7777

def _safe_text(text: str) -> str:
    # Host strings may contain surrogateescape code points. They must never
    # escape into Bosatsu, including through IOError payloads and argv.
    return "".join("\ufffd" if 0xd800 <= ord(c) <= 0xdfff else c for c in text)

def _ioerr(tag: int, context: str):
    return (tag, _safe_text(context))

def _ioerror_other(context: str, code: int, message: str):
    return (_IOERR_OTHER, _safe_text(context), code, _safe_text(message))

def _ioerror_from_errno(err: Optional[int], context: str):
    if err is None:
        return _ioerror_other(context, 0, "unknown error")
    if err == 0:
        return _ioerror_other(context, 0, "unknown error")
    if err == _errno.ENOENT:
        return _ioerr(_IOERR_NOT_FOUND, context)
    if err == _errno.EACCES:
        return _ioerr(_IOERR_ACCESS_DENIED, context)
    if err == _errno.EEXIST:
        return _ioerr(_IOERR_ALREADY_EXISTS, context)
    if err == _errno.ENOTDIR:
        return _ioerr(_IOERR_NOT_DIRECTORY, context)
    if err == _errno.EISDIR:
        return _ioerr(_IOERR_IS_DIRECTORY, context)
    if err == _errno.ENOTEMPTY:
        return _ioerr(_IOERR_NOT_EMPTY, context)
    if err == _errno.EMFILE:
        return _ioerr(_IOERR_TOO_MANY_OPEN_FILES, context)
    if err == _errno.EROFS:
        return _ioerr(_IOERR_READ_ONLY_FILESYSTEM, context)
    if err == _errno.EXDEV:
        return _ioerr(_IOERR_CROSS_DEVICE_LINK, context)
    if err == _errno.ENOSPC:
        return _ioerr(_IOERR_NO_SPACE, context)
    if hasattr(_errno, "EDQUOT") and err == _errno.EDQUOT:
        return _ioerr(_IOERR_QUOTA_EXCEEDED, context)
    if err == _errno.ENAMETOOLONG:
        return _ioerr(_IOERR_NAME_TOO_LONG, context)
    if err == _errno.EINVAL:
        return _ioerr(_IOERR_INVALID_ARGUMENT, context)
    if err == _errno.EILSEQ:
        return _ioerr(_IOERR_INVALID_UTF8, context)
    if err == _errno.EBADF:
        return _ioerr(_IOERR_BAD_FILE_DESCRIPTOR, context)
    if err == _errno.EINTR:
        return _ioerr(_IOERR_INTERRUPTED, context)
    if err == _errno.EAGAIN:
        return _ioerr(_IOERR_WOULD_BLOCK, context)
    if hasattr(_errno, "EWOULDBLOCK") and err == _errno.EWOULDBLOCK:
        return _ioerr(_IOERR_WOULD_BLOCK, context)
    if err == _errno.ETIMEDOUT:
        return _ioerr(_IOERR_TIMED_OUT, context)
    if err == _errno.EPIPE:
        return _ioerr(_IOERR_BROKEN_PIPE, context)
    if hasattr(_errno, "EOPNOTSUPP") and err == _errno.EOPNOTSUPP:
        return _ioerr(_IOERR_UNSUPPORTED, context)
    if hasattr(_errno, "ENOTSUP") and err == _errno.ENOTSUP:
        return _ioerr(_IOERR_UNSUPPORTED, context)
    return _ioerror_other(context, err, os.strerror(err))


_none = (0,)
def _some(value): return (1, value)

class _BosatsuLazy:
    __slots__ = ("_thunk", "_value", "_forced")

    def __init__(self, thunk):
        self._thunk = thunk
        self._value = None
        self._forced = False

def _as_bosatsu_lazy(value):
    if isinstance(value, _BosatsuLazy):
        return value
    return None

class _BosatsuBytes:
    __slots__ = ("data", "offset", "length")

    def __init__(self, data, offset: int = 0, length: Optional[int] = None):
        if isinstance(data, memoryview):
            data = data.tobytes()
        elif isinstance(data, bytearray):
            data = bytes(data)
        elif not isinstance(data, bytes):
            data = bytes(data)

        if length is None:
            length = len(data) - int(offset)

        offset_i = int(offset)
        length_i = int(length)
        if offset_i < 0 or length_i < 0 or (offset_i + length_i) > len(data):
            raise ValueError(f"invalid Bytes view ({offset_i}, {length_i}) for data length {len(data)}")

        self.data = data
        self.offset = offset_i
        self.length = length_i

def _as_bosatsu_bytes(value):
    if isinstance(value, _BosatsuBytes):
        return value
    return None

class _BosatsuInt64:
    __slots__ = ("value",)

    def __init__(self, value: int):
        self.value = _normalize_int64_bits(int(value))

def _as_bosatsu_int64(value):
    if isinstance(value, _BosatsuInt64):
        return value
    return None

_INT64_MASK = (1 << 64) - 1
_INT64_SIGN = 1 << 63
_INT64_MIN = -(1 << 63)
_INT64_MAX = (1 << 63) - 1

def _normalize_int64_bits(value: int) -> int:
    low_bits = int(value) & _INT64_MASK
    if low_bits >= _INT64_SIGN:
        return low_bits - (1 << 64)
    return low_bits

def _box_int64(value: int):
    return _BosatsuInt64(value)

def _expect_int64(value):
    wrapped = _as_bosatsu_int64(value)
    if wrapped is None:
        raise ValueError(f"invalid Int64 value: {value!r}")
    return wrapped.value

def _shift_left_int64(value: int, count: int) -> int:
    shift = int(count)
    if shift == 0:
        return _normalize_int64_bits(value)
    if shift > 0:
        if shift >= 64:
            return 0
        return _normalize_int64_bits(value << shift)

    shift_abs = -shift
    if shift_abs >= 64:
        return -1 if value < 0 else 0
    return _normalize_int64_bits(value >> shift_abs)

def _shift_right_int64(value: int, count: int) -> int:
    shift = int(count)
    if shift == 0:
        return _normalize_int64_bits(value)
    if shift > 0:
        if shift >= 64:
            return -1 if value < 0 else 0
        return _normalize_int64_bits(value >> shift)

    shift_abs = -shift
    if shift_abs >= 64:
        return 0
    return _normalize_int64_bits(value << shift_abs)

def _shift_right_unsigned_int64(value: int, count: int) -> int:
    shift = int(count)
    if shift == 0:
        return _normalize_int64_bits(value)
    if shift > 0:
        if shift >= 64:
            return 0
        return _normalize_int64_bits((value & _INT64_MASK) >> shift)

    shift_abs = -shift
    if shift_abs >= 64:
        return 0
    return _normalize_int64_bits(value << shift_abs)

def _popcount_int64(value: int) -> int:
    bits = int(value) & _INT64_MASK
    count = 0
    while bits:
        bits &= bits - 1
        count += 1
    return count

min_i64 = _box_int64(_INT64_MIN)
max_i64 = _box_int64(_INT64_MAX)

def _bytes_view_slice(value: _BosatsuBytes):
    start = value.offset
    end = value.offset + value.length
    return value.data[start:end]

def _normalize_byte_int(value: int) -> int:
    return int(value) & 0xff

def _as_optional_int(value):
    if isinstance(value, tuple) and len(value) >= 1:
        tag = value[0]
        if tag == 0:
            return (True, None)
        if tag == 1 and len(value) >= 2:
            try:
                return (True, int(value[1]))
            except Exception:
                return (False, None)
    return (False, None)

def _as_optional_path(value):
    if isinstance(value, tuple) and len(value) >= 1:
        tag = value[0]
        if tag == 0:
            return (True, None)
        if tag == 1 and len(value) >= 2:
            try:
                return (True, _native_path(value[1]))
            except ValueError:
                return (False, None)
    return (False, None)

def _normalize_temp_prefix(prefix: str) -> str:
    base = prefix if len(prefix) > 0 else "tmp"
    if len(base) >= 3:
        return base
    return base + ("_" * (3 - len(base)))

def _is_valid_temp_name_part(part: str) -> bool:
    for ch in part:
        if ch == "/" or ch == "\\":
            return False
        if ord(ch) < 32:
            return False
    return True

def _array_to_pylist(value):
    if isinstance(value, list):
        return value
    if isinstance(value, tuple):
        if len(value) == 3 and isinstance(value[0], (list, tuple)):
            data = value[0]
            offset = int(value[1])
            length = int(value[2])
            return list(data[offset:offset + length])
        return list(value)
    if hasattr(value, "data") and hasattr(value, "offset") and hasattr(value, "len"):
        return list(value.data[value.offset:value.offset + value.len])
    try:
        return list(value)
    except TypeError as exc:
        raise ValueError(f"invalid Array value: {value!r}") from exc

class _CoreHandle:
    __slots__ = ("stream", "readable", "writable", "closeable", "closed", "buffered_read", "child", "owner")

    def __init__(self, stream, readable: bool, writable: bool, closeable: bool):
        self.stream = stream
        self.readable = readable
        self.writable = writable
        self.closeable = closeable
        self.closed = False
        self.buffered_read = False
        self.child = None
        # The run that closes this handle at its exit if the program does
        # not. None for stdio and for a handle that has had its close.
        self.owner = None

class _CoreProcess:
    __slots__ = ("process", "exit_code", "lock", "owner")

    def __init__(self, process):
        self.process = process
        self.exit_code = None
        self.lock = threading.RLock()
        # The run that kills and reaps this child at its exit. None once
        # the exit status has been collected.
        self.owner = None

# Each run owns the handles and children its program acquired and has not
# released. See "What a run owns" in
# docs/src/main/paradox/design-docs/prog_concurrency_design.md.
#
# An effect is a plain callable, so it finds its run through the thread
# that schedules it: _Run.run installs itself here while it runs and puts
# the previous value back, which keeps a nested run and a later run apart.
_scheduling = threading.local()

# An effect called outside any run has no registry to join. Its resource
# stays unowned, and only the program's own close or wait releases it.
def _own_handle(handle):
    run = getattr(_scheduling, "run", None)
    if run is not None:
        handle.owner = run
        run.handles[handle] = None
    return handle

def _own_child(proc_value):
    run = getattr(_scheduling, "run", None)
    if run is not None:
        proc_value.owner = run
        run.children[proc_value] = None
    return proc_value

# A resource names its owner, so a release reaches the right registry
# from any run.
def _disown_handle(handle):
    run = handle.owner
    if run is not None:
        handle.owner = None
        run.handles.pop(handle, None)

def _disown_child(proc_value):
    run = proc_value.owner
    if run is not None:
        proc_value.owner = None
        run.children.pop(proc_value, None)

def _normalize_process_exit_code(code):
    code = int(code)
    if code < 0:
        return 128 + abs(code)
    return code

# Every path that collects an exit status records it here: wait,
# wait_timeout, poll, the check before a stop and the run's own reaper.
def _record_process_exit_code(proc_value, code):
    if proc_value.exit_code is None:
        proc_value.exit_code = _normalize_process_exit_code(code)
        _disown_child(proc_value)
    return proc_value.exit_code

def _wait_core_process(proc_value):
    # Popen retains the exit code. Do not hold the lock needed by a
    # concurrent terminate/kill while waiting for the child to exit.
    code = proc_value.process.wait()
    with proc_value.lock:
        return _record_process_exit_code(proc_value, code)

def _poll_core_process(proc_value):
    with proc_value.lock:
        if proc_value.exit_code is not None:
            return proc_value.exit_code
        code = proc_value.process.poll()
        if code is None:
            return None
        return _record_process_exit_code(proc_value, code)

def _timeout_seconds_from_nanos(nanos: int):
    if nanos <= 0:
        return 0.0
    timeout_max = getattr(threading, "TIMEOUT_MAX", float("inf"))
    if math.isfinite(timeout_max):
        timeout_max_nanos = int(timeout_max * 1_000_000_000)
        if nanos >= timeout_max_nanos:
            return timeout_max
    elif nanos > int(sys.float_info.max):
        return sys.float_info.max / 1_000_000_000.0
    return max(float(nanos) / 1_000_000_000.0, 1e-9)

def _wait_timeout_core_process(proc_value, nanos: int):
    if nanos <= 0:
        return _poll_core_process(proc_value)
    try:
        code = proc_value.process.wait(timeout=_timeout_seconds_from_nanos(nanos))
    except subprocess.TimeoutExpired:
        return None
    with proc_value.lock:
        return _record_process_exit_code(proc_value, code)

def _stop_core_process(proc_value, force: bool):
    with proc_value.lock:
        if _poll_core_process(proc_value) is not None:
            return False
        if force:
            proc_value.process.kill()
        else:
            proc_value.process.terminate()
        return True

def _invalid_argument(context: str):
    return _ioerr(_IOERR_INVALID_ARGUMENT, context)

def _bad_file_descriptor(context: str):
    return _ioerr(_IOERR_BAD_FILE_DESCRIPTOR, context)

def _unsupported(context: str):
    return _ioerr(_IOERR_UNSUPPORTED, context)

def _native_path(path_value):
    if isinstance(path_value, _BosatsuBytes):
        raw = _bytes_view_slice(path_value)
        if not raw or 0 in raw:
            raise ValueError("empty path or embedded NUL")
        return raw.decode("utf-8") if os.name == "nt" else raw
    raise ValueError(f"invalid Path value: {path_value!r}")

def _path_bytes(path) -> bytes:
    if isinstance(path, bytes):
        return path
    if os.name == "nt":
        return path.replace("\\", "/").encode("utf-8")
    return os.fsencode(path)

def _to_duration_nanos(duration_value):
    if isinstance(duration_value, int):
        return int(duration_value)
    if isinstance(duration_value, tuple) and len(duration_value) >= 1:
        # Backward-compatible shape; current transpiler represents struct-1 as identity.
        return int(duration_value[0])
    raise ValueError(f"invalid Duration value: {duration_value!r}")

def _to_bool(v) -> bool:
    if v is True or v is False:
        return bool(v)
    if isinstance(v, tuple) and len(v) >= 1:
        if v[0] == 1:
            return True
        if v[0] == 0:
            return False
    return bool(v)

def _to_posix_mode_bits(mode_value):
    if isinstance(mode_value, int):
        bits = int(mode_value)
    elif isinstance(mode_value, tuple) and len(mode_value) >= 1:
        bits = int(mode_value[0])
    else:
        raise ValueError(f"invalid PosixMode value: {mode_value!r}")

    if bits < 0 or bits > _POSIX_MODE_MASK:
        raise ValueError(f"invalid PosixMode bits: {bits!r}")
    return bits

def _stat_posix_mode_bits(st):
    if os.name == "nt":
        return None
    return _stat.S_IMODE(st.st_mode) & _POSIX_MODE_MASK

def _as_handle(value):
    if isinstance(value, _CoreHandle):
        return value
    return None

def _open_mode_tag(mode):
    if isinstance(mode, int):
        return mode
    if isinstance(mode, tuple) and len(mode) >= 1:
        return mode[0]
    raise ValueError(f"invalid OpenMode value: {mode!r}")

def _string_preview(value) -> str:
    if isinstance(value, str):
        return value
    return "<invalid String>"

def _resolved_temp_dir_preview(dir_path: Optional[str]) -> str:
    if dir_path is not None and len(dir_path) > 0:
        return dir_path
    # Resolving the host default can fail. Let the guarded creation do it.
    return "<default-temp-dir>"

def _stdio_tag(stdio):
    if isinstance(stdio, tuple) and len(stdio) >= 1:
        return stdio[0]
    raise ValueError(f"invalid Stdio value: {stdio!r}")

def _bosatsu_list_to_pylist(lst):
    out = []
    current = lst
    while isinstance(current, tuple) and len(current) >= 1 and current[0] == 1:
        out.append(current[1])
        current = current[2]
    return out

def _kind_from_lstat(st):
    mode = st.st_mode
    if _stat.S_ISREG(mode):
        return 0  # File
    if _stat.S_ISDIR(mode):
        return 1  # Dir
    if _stat.S_ISLNK(mode):
        return 2  # Symlink
    return 3      # Other

# Bosatsu/Num/Int64 externals
def int_to_Int64(value):
    raw = int(value)
    if _INT64_MIN <= raw <= _INT64_MAX:
        return _some(_box_int64(raw))
    return _none

def int_low_bits_to_Int64(value):
    return _box_int64(int(value))

def int64_to_Int(value):
    return _expect_int64(value)

def int64_to_Float64(value):
    return float(_expect_int64(value))

def float64_to_Int64(value):
    fvalue = float(value)
    if not math.isfinite(fvalue):
        return _none

    rounded = round(fvalue)
    if _INT64_MIN <= rounded <= _INT64_MAX:
        return _some(_box_int64(rounded))
    return _none

def add_Int64(left, right):
    return _box_int64(_expect_int64(left) + _expect_int64(right))

def sub_Int64(left, right):
    return _box_int64(_expect_int64(left) - _expect_int64(right))

def mul_Int64(left, right):
    return _box_int64(_expect_int64(left) * _expect_int64(right))

def div_Int64(left, right):
    lhs = _expect_int64(left)
    rhs = _expect_int64(right)
    if rhs == 0:
        return _box_int64(0)
    if lhs == _INT64_MIN and rhs == -1:
        return _box_int64(_INT64_MIN)
    return _box_int64(lhs // rhs)

def mod_Int64(left, right):
    lhs = _expect_int64(left)
    rhs = _expect_int64(right)
    if rhs == 0:
        return _box_int64(lhs)
    return _box_int64(lhs % rhs)

def and_Int64(left, right):
    return _box_int64(_expect_int64(left) & _expect_int64(right))

def or_Int64(left, right):
    return _box_int64(_expect_int64(left) | _expect_int64(right))

def xor_Int64(left, right):
    return _box_int64(_expect_int64(left) ^ _expect_int64(right))

def not_Int64(value):
    return _box_int64(~_expect_int64(value))

def shift_left_Int64(value, count):
    return _box_int64(_shift_left_int64(_expect_int64(value), count))

def shift_right_Int64(value, count):
    return _box_int64(_shift_right_int64(_expect_int64(value), count))

def shift_right_unsigned_Int64(value, count):
    return _box_int64(_shift_right_unsigned_int64(_expect_int64(value), count))

def popcount_Int64(value):
    return _popcount_int64(_expect_int64(value))

def eq_Int64(left, right):
    return _expect_int64(left) == _expect_int64(right)

def cmp_Int64(left, right):
    lhs = _expect_int64(left)
    rhs = _expect_int64(right)
    if lhs < rhs:
        return 0
    if lhs > rhs:
        return 2
    return 1

# Bosatsu/Lazy externals
def lazy(fn):
    return _BosatsuLazy(fn)

def get_Lazy(lazy_value):
    l = _as_bosatsu_lazy(lazy_value)
    if l is None:
        raise ValueError(f"invalid Lazy value: {lazy_value!r}")
    if l._forced:
        return l._value

    value = l._thunk(())
    l._value = value
    l._forced = True
    l._thunk = None
    return value

# Bosatsu/Eval externals
_EVAL_LEAF_DONE = 0
_EVAL_LEAF_LAZY = 1
_EVAL_LEAF_ALWAYS = 2

_EVAL_PURE = 0
_EVAL_FLAT_MAP = 1

_EVAL_STACK_LAST = 0
_EVAL_STACK_MORE = 1

_EVAL_LOOP_RUN_STACK = 0
_EVAL_LOOP_RUN_EVAL = 1

def _eval_leaf_value(leaf):
    tag = leaf[0]
    if tag == _EVAL_LEAF_DONE:
        return leaf[1]
    if tag == _EVAL_LEAF_LAZY:
        return get_Lazy(leaf[1])
    if tag == _EVAL_LEAF_ALWAYS:
        return leaf[1](())
    raise ValueError(f"invalid Eval.Leaf value: {leaf!r}")

def eval_loop(loop):
    loop_tag = loop[0]
    if loop_tag == _EVAL_LOOP_RUN_EVAL:
        run_eval = True
    elif loop_tag == _EVAL_LOOP_RUN_STACK:
        run_eval = False
    else:
        raise ValueError(f"invalid Eval.Loop value: {loop!r}")

    current = loop[1]
    stack = loop[2]

    while True:
        if run_eval:
            eval_tag = current[0]
            if eval_tag == _EVAL_PURE:
                current = _eval_leaf_value(current[1])
                run_eval = False
                continue
            if eval_tag != _EVAL_FLAT_MAP:
                raise ValueError(f"invalid Eval value: {current!r}")

            prev = current[1]
            fn = current[2]
            current = prev
            stack = (_EVAL_STACK_MORE, fn, stack)
            continue

        stack_tag = stack[0]
        if stack_tag == _EVAL_STACK_MORE:
            current = stack[1](current)
            stack = stack[2]
            run_eval = True
            continue
        if stack_tag != _EVAL_STACK_LAST:
            raise ValueError(f"invalid Eval.Stack value: {stack!r}")

        next_eval = stack[1](current)
        next_tag = next_eval[0]
        if next_tag == _EVAL_PURE:
            return _eval_leaf_value(next_eval[1])
        if next_tag != _EVAL_FLAT_MAP:
            raise ValueError(f"invalid Eval value: {next_eval!r}")

        current = next_eval[1]
        stack = (_EVAL_STACK_LAST, next_eval[2])
        run_eval = True

# Bosatsu/IO/Bytes externals
empty_Bytes = _BosatsuBytes(b"", 0, 0)

def from_List_Int(ints):
    values = _bosatsu_list_to_pylist(ints)
    data = bytes((_normalize_byte_int(v) for v in values))
    if len(data) == 0:
        return empty_Bytes
    return _BosatsuBytes(data, 0, len(data))

def from_Array_Int(ints):
    values = _array_to_pylist(ints)
    data = bytes((_normalize_byte_int(v) for v in values))
    if len(data) == 0:
        return empty_Bytes
    return _BosatsuBytes(data, 0, len(data))

def to_List_Int(bytes_value):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError(f"invalid Bytes value: {bytes_value!r}")
    return py_to_bosatsu_list(list(_bytes_view_slice(b)))

def to_Array_Int(bytes_value):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError(f"invalid Bytes value: {bytes_value!r}")
    view = _bytes_view_slice(b)
    return (tuple(view), 0, len(view))

def hex_String(value: _BosatsuBytes):
    return memoryview(value.data)[value.offset:value.offset + value.length].hex()

def cmp_Bytes(left: _BosatsuBytes, right: _BosatsuBytes):
    lhs = _bytes_view_slice(left)
    rhs = _bytes_view_slice(right)
    if lhs < rhs:
        return 0
    if lhs > rhs:
        return 2
    return 1

def size_Bytes(bytes_value):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError(f"invalid Bytes value: {bytes_value!r}")
    return int(b.length)

def get_map_Bytes(bytes_value, idx, default, fn):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError(f"invalid Bytes value: {bytes_value!r}")
    i = int(idx)
    if 0 <= i < b.length:
        return fn(int(b.data[b.offset + i]))
    return default(())

def get_or_Bytes(bytes_value, idx, default):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError(f"invalid Bytes value: {bytes_value!r}")
    i = int(idx)
    if 0 <= i < b.length:
        return int(b.data[b.offset + i])
    return default(())

def foldl_Bytes(bytes_value, init, fn):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError(f"invalid Bytes value: {bytes_value!r}")
    acc = init
    start = b.offset
    end = b.offset + b.length
    idx = start
    while idx < end:
        acc = fn(acc, int(b.data[idx]))
        idx += 1
    return acc

def concat_all_Bytes(chunks):
    py_chunks = _bosatsu_list_to_pylist(chunks)
    if len(py_chunks) == 0:
        return empty_Bytes
    parts = []
    total = 0
    for chunk in py_chunks:
        b = _as_bosatsu_bytes(chunk)
        if b is None:
            raise ValueError(f"invalid Bytes chunk: {chunk!r}")
        view = _bytes_view_slice(b)
        parts.append(view)
        total += len(view)
    if total == 0:
        return empty_Bytes
    return _BosatsuBytes(b"".join(parts), 0, total)

def slice_Bytes(bytes_value, start, end):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError(f"invalid Bytes value: {bytes_value!r}")
    size = b.length
    start_i = int(start)
    end_i = int(end)
    if start_i < 0:
        start_i = 0
    if end_i > size:
        end_i = size
    if start_i < 0 or end_i < 0 or start_i > end_i or end_i > size:
        return empty_Bytes
    slice_len = end_i - start_i
    if slice_len <= 0:
        return empty_Bytes
    return _BosatsuBytes(b.data, b.offset + start_i, slice_len)

def starts_with_Bytes(bytes_value, prefix_value):
    b = _as_bosatsu_bytes(bytes_value)
    p = _as_bosatsu_bytes(prefix_value)
    if b is None or p is None:
        raise ValueError("invalid Bytes value")
    if p.length > b.length:
        return False
    start = b.offset
    end = b.offset + p.length
    p_start = p.offset
    p_end = p.offset + p.length
    return b.data[start:end] == p.data[p_start:p_end]

def ends_with_Bytes(bytes_value, suffix_value):
    b = _as_bosatsu_bytes(bytes_value)
    s = _as_bosatsu_bytes(suffix_value)
    if b is None or s is None:
        raise ValueError("invalid Bytes value")
    if s.length > b.length:
        return False
    start = b.offset + (b.length - s.length)
    end = b.offset + b.length
    s_start = s.offset
    s_end = s.offset + s.length
    return b.data[start:end] == s.data[s_start:s_end]

def find_Bytes(bytes_value, needle_value, start):
    b = _as_bosatsu_bytes(bytes_value)
    n = _as_bosatsu_bytes(needle_value)
    if b is None or n is None:
        raise ValueError("invalid Bytes value")

    start_i = int(start)
    if start_i < 0:
        start_i = 0
    if start_i > b.length:
        start_i = b.length

    if n.length == 0:
        return int(start_i)

    haystack_start = b.offset + start_i
    haystack_end = b.offset + b.length
    needle_bytes = n.data[n.offset:n.offset + n.length]
    found = b.data.find(needle_bytes, haystack_start, haystack_end)
    if found < 0:
        return -1
    return int(found - b.offset)

def utf8_bytes_from_String(str_value):
    data = str_value.encode("utf-8")
    if len(data) == 0:
        return empty_Bytes
    return _BosatsuBytes(data, 0, len(data))

def utf8_bytes_to_String(bytes_value):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError("invalid Bytes value")
    view = _bytes_view_slice(b)
    try:
        return _some(view.decode("utf-8"))
    except UnicodeDecodeError:
        return _none

def utf8_Char_at(bytes_value, idx):
    b = _as_bosatsu_bytes(bytes_value)
    if b is None:
        raise ValueError("invalid Bytes value")

    i = int(idx)
    if i < 0 or i >= b.length:
        return _none

    start = b.offset + i
    end = b.offset + b.length
    data = b.data
    b0 = int(data[start])

    if b0 <= 0x7F:
        codepoint = b0
    elif (b0 & 0xE0) == 0xC0:
        if start + 2 > end:
            return _none
        b1 = int(data[start + 1])
        if (b1 & 0xC0) != 0x80:
            return _none
        codepoint = ((b0 & 0x1F) << 6) | (b1 & 0x3F)
        if codepoint < 0x80:
            return _none
    elif (b0 & 0xF0) == 0xE0:
        if start + 3 > end:
            return _none
        b1 = int(data[start + 1])
        b2 = int(data[start + 2])
        if (b1 & 0xC0) != 0x80 or (b2 & 0xC0) != 0x80:
            return _none
        codepoint = ((b0 & 0x0F) << 12) | ((b1 & 0x3F) << 6) | (b2 & 0x3F)
        if codepoint < 0x800 or (0xD800 <= codepoint <= 0xDFFF):
            return _none
    elif (b0 & 0xF8) == 0xF0:
        if start + 4 > end:
            return _none
        b1 = int(data[start + 1])
        b2 = int(data[start + 2])
        b3 = int(data[start + 3])
        if ((b1 & 0xC0) != 0x80 or
                (b2 & 0xC0) != 0x80 or
                (b3 & 0xC0) != 0x80):
            return _none
        codepoint = ((b0 & 0x07) << 18) | ((b1 & 0x3F) << 12) | ((b2 & 0x3F) << 6) | (b3 & 0x3F)
        if codepoint < 0x10000 or codepoint > 0x10FFFF:
            return _none
    else:
        return _none

    return _some(_struct.pack(">I", codepoint).decode("utf-32-be"))

# Bosatsu/IO/Handle externals
path_sep = os.sep
stdin_handle = _CoreHandle(sys.stdin, readable=True, writable=False, closeable=False)
stdout_handle = _CoreHandle(sys.stdout, readable=False, writable=True, closeable=False)
stderr_handle = _CoreHandle(sys.stderr, readable=False, writable=True, closeable=False)

def read_utf8(handle, max_chars):
    def fn():
        if max_chars <= 0:
            return raise_error(_invalid_argument("read_utf8 max_chars must be > 0"))
        h = _as_handle(handle)
        if h is None:
            return raise_error(_bad_file_descriptor("read_utf8 on non-handle value"))
        if h.closed:
            return raise_error(_bad_file_descriptor("reading closed handle"))
        if not h.readable:
            return raise_error(_bad_file_descriptor("reading from non-readable handle"))

        try:
            stream = _binary_reader_stream(h)
            if not isinstance(stream, io.FileIO):
                h.buffered_read = True
            if not isinstance(stream, io.TextIOBase):
                # File handles share a single byte position with the child.
                # Finish a split UTF-8 scalar without reading the next one.
                decoder = codecs.getincrementaldecoder("utf-8")()
                # read1 can return available pipe data without waiting for
                # a full request. Keep text and byte reads on one cursor.
                read = getattr(stream, "read1", stream.read)
                data = read(min(max_chars, 8192))
                if data is None:
                    return raise_error(_ioerr(_IOERR_WOULD_BLOCK, "reading utf8"))
                chunk = decoder.decode(data, final=not data)
                while decoder.getstate()[0]:
                    data = read(1)
                    if data is None:
                        return raise_error(_ioerr(_IOERR_WOULD_BLOCK, "reading utf8"))
                    chunk += decoder.decode(data, final=not data)
            else:
                chunk = stream.read(min(max_chars, 65536))
                if isinstance(chunk, str):
                    chunk.encode("utf-8")
        except UnicodeError:
            return raise_error(_ioerr(_IOERR_INVALID_UTF8, "decoding bytes from handle"))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "reading utf8"))

        if chunk is None or chunk == "":
            return pure(_none)

        if isinstance(chunk, bytes):
            try:
                chunk = chunk.decode("utf-8")
            except UnicodeDecodeError:
                return raise_error(_ioerr(_IOERR_INVALID_UTF8, "decoding bytes from handle"))
        elif not isinstance(chunk, str):
            chunk = str(chunk)

        if chunk == "":
            return pure(_none)
        return pure(_some(chunk))

    return effect(fn)

def write_utf8(handle, text):
    def fn():
        h = _as_handle(handle)
        if h is None:
            return raise_error(_bad_file_descriptor("write_utf8 on non-handle value"))
        if h.closed:
            return raise_error(_bad_file_descriptor("writing closed handle"))
        if not h.writable:
            return raise_error(_bad_file_descriptor("writing to non-writable handle"))
        try:
            # Do not mix a TextIOWrapper's private buffer with byte writes.
            if isinstance(_binary_writer_stream(h), io.TextIOBase):
                h.stream.write(text)
                return _pure_unit
            ok, err = _write_bytes_all(h, _BosatsuBytes(text.encode("utf-8")), "writing utf8")
            return _pure_unit if ok else raise_error(err)
        except UnicodeError:
            return raise_error(_ioerr(_IOERR_INVALID_UTF8, "encoding text for handle"))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "writing utf8"))

    return effect(fn)

def _binary_reader_stream(handle: _CoreHandle):
    stream = handle.stream
    if hasattr(stream, "buffer"):
        stream = stream.buffer
    if hasattr(stream, "read"):
        return stream
    return None

def _binary_writer_stream(handle: _CoreHandle):
    stream = handle.stream
    if hasattr(stream, "buffer"):
        stream = stream.buffer
    if hasattr(stream, "write"):
        return stream
    return None

def _read_bytes_once(handle: _CoreHandle, max_bytes: int, context: str):
    stream = _binary_reader_stream(handle)
    if stream is None:
        return (False, _bad_file_descriptor("reading from non-binary handle"))
    if not isinstance(stream, io.FileIO):
        handle.buffered_read = True
    try:
        # Short reads are allowed. Bosatsu Int has no Py_ssize_t bound.
        read = getattr(stream, "read1", stream.read)
        chunk = read(min(max_bytes, 65536))
    except OSError as exc:
        return (False, _ioerror_from_errno(exc.errno, context))

    if chunk is None:
        return (False, _ioerr(_IOERR_WOULD_BLOCK, context))
    if isinstance(chunk, str):
        chunk = chunk.encode("utf-8")
    if not isinstance(chunk, (bytes, bytearray, memoryview)):
        chunk = bytes(chunk)

    data = bytes(chunk)
    if len(data) == 0:
        return (True, None)
    return (True, _BosatsuBytes(data, 0, len(data)))

def _write_bytes_all(handle: _CoreHandle, bytes_value: _BosatsuBytes, context: str):
    stream = _binary_writer_stream(handle)
    if stream is None:
        return (False, _bad_file_descriptor("writing to non-binary handle"))

    data = _bytes_view_slice(bytes_value)
    offset = 0
    total = len(data)
    while offset < total:
        try:
            wrote = stream.write(data[offset:])
        except OSError as exc:
            return (False, _ioerror_from_errno(exc.errno, context))

        if wrote is None:
            return (False, _ioerr(_IOERR_WOULD_BLOCK, context))
        wrote_i = int(wrote)
        if wrote_i <= 0:
            return (False, _ioerr(_IOERR_BROKEN_PIPE, context))
        offset += wrote_i

    return (True, None)

def read_bytes(handle, max_bytes):
    def fn():
        max_bytes_i = int(max_bytes)
        if max_bytes_i <= 0:
            return raise_error(_invalid_argument("read_bytes max_bytes must be > 0"))

        h = _as_handle(handle)
        if h is None:
            return raise_error(_bad_file_descriptor("read_bytes on non-handle value"))
        if h.closed:
            return raise_error(_bad_file_descriptor("reading closed handle"))
        if not h.readable:
            return raise_error(_bad_file_descriptor("reading from non-readable handle"))

        ok, result = _read_bytes_once(h, max_bytes_i, "reading bytes")
        if not ok:
            return raise_error(result)
        if result is None:
            return pure(_none)
        return pure(_some(result))

    return effect(fn)

def write_bytes(handle, bytes_value):
    def fn():
        h = _as_handle(handle)
        if h is None:
            return raise_error(_bad_file_descriptor("write_bytes on non-handle value"))
        if h.closed:
            return raise_error(_bad_file_descriptor("writing closed handle"))
        if not h.writable:
            return raise_error(_bad_file_descriptor("writing to non-writable handle"))

        b = _as_bosatsu_bytes(bytes_value)
        if b is None:
            return raise_error(_invalid_argument("write_bytes expected Bytes"))

        ok, err = _write_bytes_all(h, b, "writing bytes")
        if not ok:
            return raise_error(err)
        return _pure_unit

    return effect(fn)

def read_all_bytes(handle, chunk_size):
    def fn():
        chunk_size_i = int(chunk_size)
        if chunk_size_i <= 0:
            return raise_error(_invalid_argument("read_all_bytes chunk_size must be > 0"))

        h = _as_handle(handle)
        if h is None:
            return raise_error(_bad_file_descriptor("read_all_bytes on non-handle value"))
        if h.closed:
            return raise_error(_bad_file_descriptor("reading closed handle"))
        if not h.readable:
            return raise_error(_bad_file_descriptor("reading from non-readable handle"))

        data = bytearray()
        while True:
            ok, result = _read_bytes_once(h, chunk_size_i, "reading bytes")
            if not ok:
                return raise_error(result)
            if result is None:
                break
            data.extend(_bytes_view_slice(result))

        if len(data) == 0:
            return pure(empty_Bytes)
        return pure(_BosatsuBytes(bytes(data), 0, len(data)))

    return effect(fn)

def copy_bytes(src, dst, chunk_size, max_total):
    def fn():
        chunk_size_i = int(chunk_size)
        if chunk_size_i <= 0:
            return raise_error(_invalid_argument("copy_bytes chunk_size must be > 0"))

        ok_opt, max_total_i = _as_optional_int(max_total)
        if not ok_opt:
            return raise_error(_invalid_argument("copy_bytes max_total must be Option[Int]"))
        if max_total_i is not None and max_total_i < 0:
            return raise_error(_invalid_argument("copy_bytes max_total must be >= 0"))
        if max_total_i == 0:
            return pure(0)

        src_h = _as_handle(src)
        if src_h is None:
            return raise_error(_bad_file_descriptor("copy_bytes source is not a handle"))
        if src_h.closed:
            return raise_error(_bad_file_descriptor("reading closed handle"))
        if not src_h.readable:
            return raise_error(_bad_file_descriptor("reading from non-readable handle"))

        dst_h = _as_handle(dst)
        if dst_h is None:
            return raise_error(_bad_file_descriptor("copy_bytes destination is not a handle"))
        if dst_h.closed:
            return raise_error(_bad_file_descriptor("writing closed handle"))
        if not dst_h.writable:
            return raise_error(_bad_file_descriptor("writing to non-writable handle"))

        copied = 0
        while True:
            if max_total_i is not None:
                remaining = max_total_i - copied
                if remaining <= 0:
                    break
                to_read = remaining if remaining < chunk_size_i else chunk_size_i
            else:
                to_read = chunk_size_i

            ok_read, chunk = _read_bytes_once(src_h, to_read, "reading bytes")
            if not ok_read:
                return raise_error(chunk)
            if chunk is None:
                break

            ok_write, err = _write_bytes_all(dst_h, chunk, "writing bytes")
            if not ok_write:
                return raise_error(err)

            copied += int(chunk.length)

        return pure(copied)

    return effect(fn)

def flush_handle(handle):
    def fn():
        h = _as_handle(handle)
        if h is None:
            return raise_error(_bad_file_descriptor("flush on non-handle value"))
        if h.closed:
            return raise_error(_bad_file_descriptor("flushing closed handle"))
        if not h.writable:
            return _pure_unit
        try:
            h.stream.flush()
            return _pure_unit
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "flushing handle"))

    return effect(fn)

def close_handle(handle):
    def fn():
        h = _as_handle(handle)
        if h is None:
            return raise_error(_bad_file_descriptor("close on non-handle value"))
        if h.closed:
            return _pure_unit
        if not h.closeable:
            h.closed = True
            return _pure_unit
        try:
            _close_core_handle(h)
            return _pure_unit
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "closing handle"))

    return effect(fn)

# The one close attempt a handle gets, from the program or from its run's
# teardown. Whether or not the host close succeeds, the handle is closed
# for the program and leaves its run's registry.
def _close_core_handle(h):
    h.closed = True
    _disown_handle(h)
    try:
        # At scope exit the direct child has been reaped. A descendant
        # can still own a full pipe. Never block flushing to that pipe.
        if h.child is not None and h.child.poll() is not None and os.name == "posix":
            os.set_blocking(h.stream.fileno(), False)
    finally:
        h.stream.close()

# Directory descriptors are closeable, but have no stream operations.
class _Directory:
    def __init__(self, fd):
        self.fd = fd
        self.closed = False

    def fileno(self):
        return self.fd

    def close(self):
        self.closed = True
        os.close(self.fd)

def _file_effect(context, run):
    def fn():
        try:
            result = run()
            return _pure_unit if result is None else pure(result)
        except (NotImplementedError, io.UnsupportedOperation):
            return raise_error(_unsupported(context))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, context))
        except UnicodeError:
            return raise_error(_ioerr(_IOERR_INVALID_UTF8, context))
        except (ValueError, OverflowError):
            return raise_error(_invalid_argument(context))
    return effect(fn)

def _fd(h):
    if h.closed:
        raise OSError(_errno.EBADF, "closed handle")
    return h.stream.fileno()

def _parent_fd(parent):
    if parent is None:
        return None
    fd = _fd(parent)
    if not isinstance(parent.stream, _Directory):
        raise NotADirectoryError(_errno.ENOTDIR, "expected directory")
    return fd

def _creation_bits(permissions, directory):
    tag = _open_mode_tag(permissions)
    if tag == 1:
        return 0o777 if directory else 0o666
    if os.name != "posix":
        raise NotImplementedError
    if tag == 0:
        return 0o700 if directory else 0o600
    bits = _to_posix_mode_bits(permissions[1])
    if bits > 0o777:
        raise NotImplementedError
    return bits

def _opened(fd, readable, writable):
    try:
        stream = os.fdopen(fd, "r+b" if readable and writable else ("rb" if readable else "wb"), buffering=0)
    except (OSError, ValueError):
        os.close(fd)
        raise
    return _own_handle(_CoreHandle(stream, readable, writable, True))

def _open_file(parent, path, mode, follow):
    # follow resolves a final symlink by ordinary lookup, for trusted paths.
    tag = _open_mode_tag(mode)
    flags = (os.O_RDONLY, os.O_WRONLY, os.O_RDWR, os.O_WRONLY | os.O_APPEND,
             os.O_WRONLY | os.O_APPEND | os.O_CREAT, os.O_WRONLY | os.O_CREAT | os.O_EXCL)[tag]
    if not follow:
        if not hasattr(os, "O_NOFOLLOW"):
            raise NotImplementedError
        flags |= os.O_NOFOLLOW
    bits = _creation_bits(mode[1], False) if tag >= 4 else 0
    fd = os.open(_native_path(path), flags, bits, dir_fd=_parent_fd(parent))
    return _opened(fd, tag in (0, 2), tag != 0)

def open_file(path, mode):
    return _file_effect("open_file", lambda: _open_file(None, path, mode, False))

def open_file_follow(path, mode):
    return _file_effect("open_file_follow", lambda: _open_file(None, path, mode, True))

def native_open_at(parent, name, mode):
    return _file_effect("open_at", lambda: _open_file(parent, name, mode, False))

def _dir_path(path):
    raw = _native_path(path)
    return (raw.rstrip(b"/") or raw) if isinstance(raw, bytes) else raw

def _open_dir(parent, path):
    if not hasattr(os, "O_DIRECTORY") or not hasattr(os, "O_NOFOLLOW"):
        raise NotImplementedError
    fd = os.open(_dir_path(path), os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW,
                 dir_fd=_parent_fd(parent))
    return _own_handle(_CoreHandle(_Directory(fd), False, False, True))

def native_open_dir(path):
    return _file_effect("open_dir", lambda: _open_dir(None, path))

def native_open_dir_at(parent, name):
    return _file_effect("open_dir_at", lambda: _open_dir(parent, name))

def random_bytes(count):
    def draw():
        if not 0 <= count <= 0x7fffffff:
            raise ValueError("random_bytes count")
        if count == 0:
            return empty_Bytes
        try:
            return _BosatsuBytes(os.urandom(count))
        except OSError as exc:
            if exc.errno == _errno.ENOSYS:
                raise NotImplementedError from exc
            raise
    return _file_effect("random_bytes", draw)

def native_create_temp_file(dir_opt, prefix, suffix):
    def fn():
        if os.name != "posix":
            return raise_error(_unsupported("private temporary creation"))
        prefix_preview = _string_preview(prefix)
        suffix_preview = _string_preview(suffix)
        ok_dir, dir_path = _as_optional_path(dir_opt)
        if not ok_dir:
            return raise_error(
                _invalid_argument(
                    f"create_temp_file(dir=<invalid Path option>, prefix={prefix_preview}, suffix={suffix_preview}): invalid temp file dir"
                )
            )

        try:
            prefix_s = str(prefix)
        except Exception:
            return raise_error(
                _invalid_argument(
                    f"create_temp_file(dir={_resolved_temp_dir_preview(dir_path)}, prefix=<invalid String>, suffix={suffix_preview}): invalid temp file prefix"
                )
            )
        try:
            suffix_s = str(suffix)
        except Exception:
            return raise_error(
                _invalid_argument(
                    f"create_temp_file(dir={_resolved_temp_dir_preview(dir_path)}, prefix={prefix_s}, suffix=<invalid String>): invalid temp file suffix"
                )
            )

        call_context = (
            f"create_temp_file(dir={_resolved_temp_dir_preview(dir_path)}, prefix={prefix_s}, suffix={suffix_s})"
        )
        if not _is_valid_temp_name_part(prefix_s):
            return raise_error(_invalid_argument(f"{call_context}: invalid temp file prefix"))
        if not _is_valid_temp_name_part(suffix_s):
            return raise_error(_invalid_argument(f"{call_context}: invalid temp file suffix"))

        temp_prefix = _normalize_temp_prefix(prefix_s)
        temp_suffix = suffix_s
        if os.name != "nt":
            temp_prefix = temp_prefix.encode("utf-8")
            temp_suffix = suffix_s.encode("utf-8")
        try:
            fd, path_s = tempfile.mkstemp(
                suffix=temp_suffix,
                prefix=temp_prefix,
                dir=dir_path
            )
        except UnicodeError:
            return raise_error(_ioerr(_IOERR_INVALID_UTF8, call_context))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, f"{call_context}: tempfile.mkstemp failed"))

        try:
            path_out = _BosatsuBytes(_path_bytes(path_s))
            stream = os.fdopen(fd, "r+b", buffering=0)
            handle = _own_handle(_CoreHandle(stream, readable=True, writable=True, closeable=True))
            return pure((path_out, handle))
        except (OSError, UnicodeError) as exc:
            try:
                os.close(fd)
            except OSError:
                pass
            try:
                os.unlink(path_s)
            except OSError:
                pass
            if isinstance(exc, UnicodeError):
                return raise_error(_ioerr(_IOERR_INVALID_UTF8, call_context))
            return raise_error(
                _ioerror_from_errno(
                    exc.errno,
                    f"{call_context}: os.fdopen(path={path_s}) failed"
                )
            )

    return effect(fn)

def native_create_temp_dir(dir_opt, prefix):
    def fn():
        if os.name != "posix":
            return raise_error(_unsupported("private temporary creation"))
        prefix_preview = _string_preview(prefix)
        ok_dir, dir_path = _as_optional_path(dir_opt)
        if not ok_dir:
            return raise_error(
                _invalid_argument(
                    f"create_temp_dir(dir=<invalid Path option>, prefix={prefix_preview}): invalid temp dir"
                )
            )

        try:
            prefix_s = str(prefix)
        except Exception:
            return raise_error(
                _invalid_argument(
                    f"create_temp_dir(dir={_resolved_temp_dir_preview(dir_path)}, prefix=<invalid String>): invalid temp dir prefix"
                )
            )

        call_context = f"create_temp_dir(dir={_resolved_temp_dir_preview(dir_path)}, prefix={prefix_s})"
        if not _is_valid_temp_name_part(prefix_s):
            return raise_error(_invalid_argument(f"{call_context}: invalid temp dir prefix"))

        temp_prefix = _normalize_temp_prefix(prefix_s)
        if os.name != "nt":
            temp_prefix = temp_prefix.encode("utf-8")
        try:
            path_s = tempfile.mkdtemp(
                prefix=temp_prefix,
                dir=dir_path
            )
            try:
                return pure(_BosatsuBytes(_path_bytes(path_s)))
            except UnicodeError:
                os.rmdir(path_s)
                return raise_error(_ioerr(_IOERR_INVALID_UTF8, call_context))
        except UnicodeError:
            return raise_error(_ioerr(_IOERR_INVALID_UTF8, call_context))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, f"{call_context}: tempfile.mkdtemp failed"))

    return effect(fn)

def list_dir(path):
    def fn():
        try:
            path_s = _native_path(path)
        except ValueError as exc:
            return raise_error(_invalid_argument(str(exc)))

        try:
            names = sorted(_path_bytes(os.path.join(path_s, n)) for n in os.listdir(path_s))
            return pure(py_to_bosatsu_list([_BosatsuBytes(n) for n in names]))
        except UnicodeError:
            return raise_error(_ioerr(_IOERR_INVALID_UTF8, "listing directory"))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, f"listing directory: {path_s}"))

    return effect(fn)

def list_dir_at(parent):
    def entries():
        if os.listdir not in os.supports_fd:
            raise NotImplementedError
        names = sorted(_path_bytes(n) for n in os.listdir(_parent_fd(parent)))
        return py_to_bosatsu_list([_BosatsuBytes(n) for n in names])
    return _file_effect("list_dir_at", entries)

def _file_stat(st):
    bits = _stat_posix_mode_bits(st)
    return (_kind_from_lstat(st), st.st_size, st.st_mtime_ns, _none if bits is None else _some(bits))

def _entry_stat(parent, path):
    try:
        return _some(_file_stat(os.stat(_dir_path(path), dir_fd=_parent_fd(parent), follow_symlinks=False)))
    except FileNotFoundError:
        return _none

def stat_path(path):
    return _file_effect("stat", lambda: _entry_stat(None, path))

def native_stat_at(parent, name):
    return _file_effect("stat_at", lambda: _entry_stat(parent, name))

def canonicalize(path):
    def run():
        p = _native_path(path)
        # Even strict realpath can drop a non-directory before "..".
        # Validate the original spelling, including trailing separators.
        os.stat(p)
        if sys.version_info >= (3, 10):
            resolved = os.path.realpath(p, strict=True)
        else:
            # Python 3.9 lacks realpath(strict=True). fsdecode and
            # fsencode preserve POSIX bytes across pathlib's text API.
            try:
                resolved = os.fspath(Path(os.fsdecode(p)).resolve(strict=True))
            except RuntimeError as exc:
                raise OSError(_errno.ELOOP, "symlink loop") from exc
        return _BosatsuBytes(_path_bytes(resolved))
    return _file_effect("canonicalize", run)

def _hard_link(src_dir, src, dst_dir, dst):
    source = _parent_fd(src_dir)
    target = _parent_fd(dst_dir)
    if os.link not in os.supports_follow_symlinks:
        raise NotImplementedError
    if source is not None and os.link not in os.supports_dir_fd:
        raise NotImplementedError
    os.link(_native_path(src), _native_path(dst),
            src_dir_fd=source, dst_dir_fd=target, follow_symlinks=False)

def native_create_hard_link(existing, link):
    return _file_effect("create_hard_link", lambda: _hard_link(None, existing, None, link))

def native_create_hard_link_at(src_dir, src, dst_dir, dst):
    return _file_effect("create_hard_link_at", lambda: _hard_link(src_dir, src, dst_dir, dst))

def _create_symlink(parent, name, target):
    if os.name != "posix" or (parent is not None and os.symlink not in os.supports_dir_fd):
        raise NotImplementedError
    os.symlink(_native_path(target), _native_path(name), dir_fd=_parent_fd(parent))

def native_create_symlink(target, link):
    return _file_effect("create_symlink", lambda: _create_symlink(None, link, target))

def native_create_symlink_at(parent, name, target):
    return _file_effect("create_symlink_at", lambda: _create_symlink(parent, name, target))

def _read_link(parent, name):
    if os.name != "posix" or (parent is not None and os.readlink not in os.supports_dir_fd):
        raise NotImplementedError
    target = os.readlink(_native_path(name), dir_fd=_parent_fd(parent))
    # CPython returns up to MAXPATHLEN bytes without signaling truncation.
    # MAXPATHLEN is 4096 on Linux and at least 1024 on other POSIX hosts.
    limit = 4096 if sys.platform == "linux" else 1024
    if len(target) >= limit:
        raise OSError(_errno.ENAMETOOLONG, "symlink target may be truncated")
    return _BosatsuBytes(target)

def native_read_link(link):
    return _file_effect("read_link", lambda: _read_link(None, link))

def native_read_link_at(parent, name):
    return _file_effect("read_link_at", lambda: _read_link(parent, name))

def stat_handle(h):
    return _file_effect("stat_handle", lambda: _file_stat(os.fstat(_fd(h))))

def same_file(left, right):
    return _file_effect("same_file", lambda: int(os.path.samestat(os.fstat(_fd(left)), os.fstat(_fd(right)))))

def set_mode(h, mode):
    def run():
        if not hasattr(os, "fchmod"):
            raise NotImplementedError
        os.fchmod(_fd(h), _to_posix_mode_bits(mode))
    return _file_effect("set_mode", run)

def set_mtime(h, mtime):
    def run():
        fd = _fd(h)
        if os.utime not in os.supports_fd:
            raise NotImplementedError
        os.utime(fd, ns=(os.fstat(fd).st_atime_ns, mtime))
    return _file_effect("set_mtime", run)

def native_set_mtime_at(parent, name, mtime):
    def run():
        fd = _parent_fd(parent)
        if os.utime not in os.supports_dir_fd or os.utime not in os.supports_follow_symlinks:
            raise NotImplementedError
        path = _native_path(name)
        st = os.stat(path, dir_fd=fd, follow_symlinks=False)
        os.utime(path, ns=(st.st_atime_ns, mtime), dir_fd=fd, follow_symlinks=False)
    return _file_effect("set_mtime_at", run)

def _offset(n):
    if not 0 <= n < (1 << 63):
        raise ValueError("invalid offset")
    return n

def seek(h, offset):
    def run():
        fd = _fd(h)
        if not isinstance(h.stream, io.FileIO):
            raise NotImplementedError
        os.lseek(fd, _offset(offset), os.SEEK_SET)
    return _file_effect("seek", run)

def truncate(h, size):
    return _file_effect("truncate", lambda: os.ftruncate(_fd(h), _offset(size)))

def sync(h):
    def run():
        fd = _fd(h)
        if h.writable:
            h.stream.flush()
        os.fsync(fd)
    return _file_effect("sync", run)

def native_create_dir(path, mode):
    return _file_effect("create_dir", lambda: os.mkdir(_dir_path(path), _creation_bits(mode, True)))

def native_create_dir_at(parent, name, mode):
    return _file_effect("create_dir_at", lambda:
        os.mkdir(_native_path(name), _creation_bits(mode, True), dir_fd=_parent_fd(parent)))

def _remove(parent, path, directory):
    operation = os.rmdir if _to_bool(directory) else os.unlink
    operation(_dir_path(path), dir_fd=_parent_fd(parent))

def remove_path(path, directory):
    return _file_effect("remove", lambda: _remove(None, path, directory))

def native_remove_at(parent, name, directory):
    return _file_effect("remove_at", lambda: _remove(parent, name, directory))

def _rename(src_dir, src, dst_dir, dst, mode):
    source = _parent_fd(src_dir)
    target = _parent_fd(dst_dir)
    if _open_mode_tag(mode) == 0:
        # os.rename is exclusive on Windows only.
        if os.name != "nt":
            raise NotImplementedError
        operation = os.rename
    else:
        operation = os.replace
    operation(_native_path(src), _native_path(dst), src_dir_fd=source, dst_dir_fd=target)

def rename_path(src, dst, mode):
    return _file_effect("rename", lambda: _rename(None, src, None, dst, mode))

def native_rename_at(src_dir, src, dst_dir, dst, mode):
    return _file_effect("rename_at", lambda: _rename(src_dir, src, dst_dir, dst, mode))

def get_env(name):
    def fn():
        try:
            value = os.environ.get(name)
            if value is None:
                return pure(_none)
            value.encode("utf-8")
            return pure(_some(value))
        except UnicodeError:
            return raise_error(_ioerr(_IOERR_INVALID_UTF8, "reading environment"))
        except ValueError:
            return raise_error(_invalid_argument("invalid environment name"))

    return effect(fn)

def _stdio_to_popen_arg(stdio, stream_name: str):
    tag = _stdio_tag(stdio)
    if tag == 0:  # Inherit
        return (None, None)
    if tag == 1:  # Pipe
        return (subprocess.PIPE, "pipe")
    if tag == 2:  # Null
        return (subprocess.DEVNULL, None)
    if tag == 3:  # UseHandle
        if len(stdio) < 2:
            raise ValueError(f"invalid UseHandle for {stream_name}")
        h = _as_handle(stdio[1])
        if h is None:
            raise ValueError(f"invalid handle for {stream_name}")
        if h.closed:
            raise ValueError(f"closed handle for {stream_name}")
        if stream_name == "stdin" and (not h.readable):
            raise ValueError("stdin handle must be readable")
        if stream_name == "stdin" and h.buffered_read:
            raise io.UnsupportedOperation("cannot borrow a previously read buffered stream")
        if stream_name != "stdin" and (not h.writable):
            raise ValueError(f"{stream_name} handle must be writable")
        if stream_name != "stdin":
            h.stream.flush()
        return (h.stream, None)
    raise ValueError(f"unknown Stdio tag: {tag}")

def _env_names():
    names = sorted(os.environ)
    try:
        for name in names:
            name.encode("utf-8")
    except UnicodeEncodeError:
        return raise_error(_ioerr(_IOERR_INVALID_UTF8, "env_names"))
    return pure(py_to_bosatsu_list(names))

env_names = effect(_env_names)

def _child_settings(prepared):
    program, args, cwd, replace, edits = prepared
    env = {} if _to_bool(replace) else None
    for key, value in _bosatsu_list_to_pylist(edits):
        if env is None:
            env = os.environ.copy()
        if value[0] == 0:
            env.pop(key, None)
        else:
            env[key] = value[1]
    return program, args, _native_path(cwd[1]) if cwd[0] else None, env

def spawn_prepared(prepared, stdio):
    def fn():
        try:
            program, args, cwd, env = _child_settings(prepared)
        except ValueError:
            return raise_error(_invalid_argument("invalid command"))
        return _spawn(program, args, stdio, cwd, env)
    return effect(fn)

def spawn_process(cmd, args, stdio):
    return effect(lambda: _spawn(cmd, args, stdio, None, None))

def _spawn(cmd, args, stdio, cwd, env):
    if not isinstance(stdio, tuple) or len(stdio) < 3:
        return raise_error(_invalid_argument("invalid StdioConfig value"))

    try:
        py_args = [str(a) for a in _bosatsu_list_to_pylist(args)]
        # Preparing stdio can flush borrowed handles, so validate first.
        if not cmd or "\0" in cmd or any("\0" in arg for arg in py_args):
            return raise_error(_invalid_argument("invalid command"))
        stdin_arg, stdin_mode = _stdio_to_popen_arg(stdio[0], "stdin")
        stdout_arg, stdout_mode = _stdio_to_popen_arg(stdio[1], "stdout")
        stderr_arg, stderr_mode = _stdio_to_popen_arg(stdio[2], "stderr")
    except io.UnsupportedOperation as exc:
        return raise_error(_unsupported(str(exc)))
    except ValueError as exc:
        return raise_error(_invalid_argument(str(exc)))
    except OSError as exc:
        return raise_error(_ioerror_from_errno(exc.errno, "preparing process stdio"))

    try:
        proc = subprocess.Popen(
            [cmd, *py_args],
            cwd=cwd,
            env=env,
            stdin=stdin_arg,
            stdout=stdout_arg,
            stderr=stderr_arg,
            text=False,
        )
    except ValueError:
        return raise_error(_invalid_argument("invalid command"))
    except OSError as exc:
        return raise_error(_ioerror_from_errno(exc.errno, f"spawning process: {cmd}"))

    # The run owns the child and each Pipe end. A UseHandle stream stays
    # with whoever opened it.
    process_value = _own_child(_CoreProcess(proc))
    spawn_stdin = _none
    spawn_stdout = _none
    spawn_stderr = _none

    if stdin_mode == "pipe" and proc.stdin is not None:
        sink = _own_handle(_CoreHandle(proc.stdin, readable=False, writable=True, closeable=True))
        sink.child = proc
        spawn_stdin = _some(sink)
    if stdout_mode == "pipe" and proc.stdout is not None:
        spawn_stdout = _some(_own_handle(_CoreHandle(proc.stdout, readable=True, writable=False, closeable=True)))
    if stderr_mode == "pipe" and proc.stderr is not None:
        spawn_stderr = _some(_own_handle(_CoreHandle(proc.stderr, readable=True, writable=False, closeable=True)))

    # SpawnResult(proc, stdin, stdout, stderr)
    return pure((process_value, spawn_stdin, spawn_stdout, spawn_stderr))

# FailureReason tags. RunError distinguishes failure to launch from a
# communication failure after launch, even if the child then exits zero.
_DEADLINE_EXPIRED = (0,)
_IDLE_EXPIRED = (1,)
_OUTPUT_LIMIT = (2,)

def _communication_error(exc):
    return (3, _ioerror_from_errno(getattr(exc, "errno", None), "communicating with child"))

def _capture_child(proc, input_value, limits, started):
    total, idle, grace, cap = limits
    deadline = started + total[1] if total[0] else None
    last_output = started
    stdout, stderr = bytearray(), bytearray()
    changed = threading.Condition()
    failure = None
    pending = 0
    threads = []

    def fail(reason):
        nonlocal failure
        with changed:
            if failure is None:
                failure = reason
            changed.notify_all()

    # A grandchild can retain the other end of a pipe indefinitely.
    # Where supported, keep reads and writes interruptible even after the
    # direct child exits. Windows subprocess pipes need blocking workers.
    def readiness(stream, writing):
        if not hasattr(select, "poll"):
            return lambda: True
        os.set_blocking(stream.fileno(), False)
        poller = select.poll()
        poller.register(stream, select.POLLOUT if writing else select.POLLIN)

        def ready():
            while True:
                with changed:
                    if failure is not None:
                        return False
                if poller.poll(50):
                    return True
        return ready

    # Binary, unbuffered pipes let a short read reset the idle timeout
    # immediately, even when a child has not written a whole line.
    def drain(stream, dest):
        nonlocal last_output
        ready = readiness(stream, False)
        while ready():
            chunk = stream.read(16384)
            if chunk is None:
                continue
            if not chunk:
                return
            with changed:
                last_output = time.monotonic_ns()
                remaining = cap - len(stdout) - len(stderr)
                dest.extend(chunk[:remaining])
                if len(chunk) > remaining:
                    fail(_OUTPUT_LIMIT)
                if failure is not None:
                    return

    def feed(stream):
        value = input_value[1]
        data = memoryview(value.data)[value.offset:value.offset + value.length]
        ready = readiness(stream, True)
        while data and ready():
            n = stream.write(data)
            if n is None:
                continue
            if not n:
                raise BrokenPipeError(_errno.EPIPE, "child stdin closed")
            data = data[n:]

    def start(stream, action):
        nonlocal pending
        def worker():
            nonlocal pending
            try:
                with stream:
                    action(stream)
            except (OSError, ValueError) as exc:
                fail(_communication_error(exc))
            finally:
                with changed:
                    pending -= 1
                    changed.notify_all()
        thread = threading.Thread(target=worker, daemon=True)
        with changed:
            pending += 1
            thread.start()
            threads.append(thread)

    try:
        start(proc.stdout, lambda s: drain(s, stdout))
        start(proc.stderr, lambda s: drain(s, stderr))
        if proc.stdin is not None:
            start(proc.stdin, feed)
        with changed:
            while failure is None:
                now = time.monotonic_ns()
                if not pending and proc.poll() is not None:
                    break
                if deadline is not None and now >= deadline:
                    fail(_DEADLINE_EXPIRED)
                    break
                if idle[0] and now - last_output >= idle[1]:
                    fail(_IDLE_EXPIRED)
                    break
                # EOF can precede exit. Poll for process completion only
                # after all workers have signalled completion.
                remaining = 50_000_000 if not pending else 1_000_000_000
                if deadline is not None:
                    remaining = min(remaining, deadline - now)
                if idle[0]:
                    remaining = min(remaining, last_output + idle[1] - now)
                changed.wait(remaining / 1_000_000_000)
        if failure is not None and proc.poll() is None:
            proc.terminate()
            try:
                proc.wait(timeout=_timeout_seconds_from_nanos(grace))
            except subprocess.TimeoutExpired:
                pass
    except (OSError, ValueError, RuntimeError) as exc:
        fail(_communication_error(exc))
    finally:
        if proc.poll() is None:
            proc.kill()
        proc.wait()
        # Do not wait indefinitely for a descendant holding a pipe open.
        until = time.monotonic() + 0.1
        for thread in threads:
            thread.join(max(0.0, until - time.monotonic()))
        for stream in (proc.stdin, proc.stdout, proc.stderr):
            if stream is not None and not stream.closed:
                stream.close()

    code = _normalize_process_exit_code(proc.returncode)
    with changed:
        outputs = (_BosatsuBytes(stdout), _BosatsuBytes(stderr))
        if failure is not None:
            return raise_error((1, failure, (_some(code), *outputs)))
        return pure((code, *outputs))

def capture_prepared(prepared, input_value, limits):
    def fn():
        started = time.monotonic_ns()
        try:
            cmd, args, cwd, env = _child_settings(prepared)
            proc = subprocess.Popen(
                [cmd, *_bosatsu_list_to_pylist(args)],
                cwd=cwd,
                env=env,
                stdin=subprocess.PIPE if input_value[0] else subprocess.DEVNULL,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                bufsize=0,
            )
        except OSError as exc:
            return raise_error((0, _ioerror_from_errno(exc.errno, "spawning process")))
        except ValueError:
            return raise_error((0, _invalid_argument("invalid command")))
        return _capture_child(proc, input_value, limits, started)
    return effect(fn)

def wait_process(proc_value):
    def fn():
        if not isinstance(proc_value, _CoreProcess):
            return raise_error(_invalid_argument("wait expects a process handle"))
        try:
            return pure(_wait_core_process(proc_value))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "waiting on process"))

    return effect(fn)

_STOP_SENT = 0
_ALREADY_EXITED = 1

def terminate_process(proc_value):
    def fn():
        if not isinstance(proc_value, _CoreProcess):
            return raise_error(_invalid_argument("terminate expects a process handle"))
        try:
            return pure(_STOP_SENT if _stop_core_process(proc_value, False) else _ALREADY_EXITED)
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "terminating process"))

    return effect(fn)

def kill_process(proc_value):
    def fn():
        if not isinstance(proc_value, _CoreProcess):
            return raise_error(_invalid_argument("kill expects a process handle"))
        try:
            return pure(_STOP_SENT if _stop_core_process(proc_value, True) else _ALREADY_EXITED)
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "killing process"))

    return effect(fn)

def poll_process(proc_value):
    def fn():
        if not isinstance(proc_value, _CoreProcess):
            return raise_error(_invalid_argument("poll expects a process handle"))
        try:
            code = _poll_core_process(proc_value)
            return pure(_none if code is None else _some(code))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "polling process"))

    return effect(fn)

def wait_timeout_process(proc_value, duration):
    def fn():
        if not isinstance(proc_value, _CoreProcess):
            return raise_error(_invalid_argument("wait_timeout expects a process handle"))
        try:
            nanos = _to_duration_nanos(duration)
        except ValueError as exc:
            return raise_error(_invalid_argument(str(exc)))
        try:
            code = _wait_timeout_core_process(proc_value, nanos)
            return pure(_none if code is None else _some(code))
        except (OverflowError, ValueError):
            return raise_error(_invalid_argument("wait timeout exceeds host range"))
        except OSError as exc:
            return raise_error(_ioerror_from_errno(exc.errno, "waiting on process with timeout"))

    return effect(fn)

def sleep_for(duration):
    nanos = _to_duration_nanos(duration)
    return _pure_unit if nanos <= 0 else (6, _REQ_SLEEP, nanos)

now_wall = effect(lambda: pure(int(time.time_ns())))
now_mono = effect(lambda: pure(int(time.monotonic_ns())))

# Bosatsu/IO/System. Each answer is read from the host when the effect runs.

def _working_dir():
    # getcwdb keeps the bytes of a POSIX name. Windows names are text, and
    # _path_bytes gives them the "/" separators of a stored Path.
    return _BosatsuBytes(_path_bytes(os.getcwd() if os.name == "nt" else os.getcwdb()))

working_dir = _file_effect("working_dir", _working_dir)

def _home_dir():
    if os.name == "nt":
        home = os.environ.get("USERPROFILE")
    else:
        home = os.environb.get(b"HOME")
        # An empty $HOME counts as unset, as it does on the other backends.
        if not home:
            import pwd
            try:
                home = os.fsencode(pwd.getpwuid(os.getuid()).pw_dir)
            except KeyError:
                # The account database has no entry for this user.
                home = None
    if not home or not os.path.isabs(home):
        return _none
    return _some(_BosatsuBytes(_path_bytes(home)))

home_dir = _file_effect("home_dir", _home_dir)

def _hostname():
    import socket
    name = socket.gethostname()
    # Python decodes the name with surrogateescape. Raise UnicodeError for
    # a name that is not text.
    name.encode("utf-8")
    return name

hostname = _file_effect("hostname", _hostname)

process_id = effect(lambda: pure(os.getpid()))

def _available_parallelism():
    # process_cpu_count (Python 3.13) and sched_getaffinity count the CPUs
    # this process may use. cpu_count counts the machine's.
    count = None
    if hasattr(os, "process_cpu_count"):
        count = os.process_cpu_count()
    elif hasattr(os, "sched_getaffinity"):
        try:
            count = len(os.sched_getaffinity(0))
        except OSError:
            count = None
    if not count:
        count = os.cpu_count()
    return pure(count if count else 1)

available_parallelism = effect(_available_parallelism)

def _native_platform():
    import platform
    return pure((_safe_text(sys.platform), _safe_text(platform.machine())))

native_platform = effect(_native_platform)

# Bosatsu/IO/Terminal. Both ask about the descriptor behind the handle.
# A standard stream that has been replaced by an object with no descriptor
# raises io.UnsupportedOperation, which is Unsupported.

def is_terminal(h):
    # os.isatty is False for a descriptor that is not open. _fd has already
    # refused a closed handle.
    return _file_effect("is_terminal", lambda: int(os.isatty(_fd(h))))

def _terminal_size(h):
    fd = _fd(h)
    # Hosts disagree on how the size query fails for a descriptor that is
    # not a terminal, so ask that first.
    if not os.isatty(fd):
        return _none
    try:
        size = os.get_terminal_size(fd)
    except OSError:
        # A terminal that will not report a size.
        return _none
    # A terminal can report zero for either, which is no size.
    if size.columns < 1 or size.lines < 1:
        return _none
    return _some((size.columns, size.lines))

def terminal_size(h):
    return _file_effect("terminal_size", lambda: _terminal_size(h))


def println(s):
  def fn():
    try:
      sys.stdout.write(s)
      sys.stdout.write("\n")
      sys.stdout.flush()
      return _pure_unit
    except OSError as exc:
      return raise_error(_ioerror_from_errno(exc.errno, "writing to stdout"))

  return effect(fn)

def print_stdout(s):
  def fn():
    try:
      sys.stdout.write(s)
      sys.stdout.flush()
      return _pure_unit
    except OSError as exc:
      return raise_error(_ioerror_from_errno(exc.errno, "writing to stdout"))

  return effect(fn)

def print_err(s):
  def fn():
    try:
      sys.stderr.write(s)
      sys.stderr.flush()
      return _pure_unit
    except OSError as exc:
      return raise_error(_ioerror_from_errno(exc.errno, "writing to stderr"))

  return effect(fn)

def print_errln(s):
  def fn():
    try:
      sys.stderr.write(s)
      sys.stderr.write("\n")
      sys.stderr.flush()
      return _pure_unit
    except OSError as exc:
      return raise_error(_ioerror_from_errno(exc.errno, "writing to stderr"))

  return effect(fn)

def _read_utf8_chunk(requested: int) -> Tuple[bool, Union[str, tuple]]:
    """
    Read from standard input (or another binary stream) and return the shortest
    valid UTF-8 string whose byte length is:

      - >= 1 (n=0 behaves like n=1)
      - <= requested + 4

    Behavior:
    - Tries to read up to `requested` bytes first.
    - If decoding fails because we cut a code point at the end, we read up to
      4 more bytes *one at a time* to complete the last character.
    - We never drop bytes once read; if we return a string, it encodes back to
      exactly the bytes we consumed from the stream.
    - Any error (I/O error, still invalid UTF-8 after up to 4 extra bytes)
      returns (False, IOError).
    - If EOF is reached before `requested` bytes but the bytes we did get form
      valid UTF-8, we return that string.
    - If we immediately see EOF, we return "" (the only way to get empty string).
    """

    if requested < 0:
        return (False, _ioerr(
            _IOERR_INVALID_ARGUMENT,
            f"read_stdin_utf8_bytes negative argument: {requested}"
        ))
    if requested == 0:
        # n=0 behaves like n=1 (there is no empty read command)
        requested = 1

    # Use the raw bytes interface to stdin
    stream = getattr(sys.stdin, "buffer", sys.stdin)

    buf = bytearray()

    # Helper: try to decode the current buffer as UTF-8
    def decode_buf() -> Optional[str]:
        try:
            return bytes(buf).decode("utf-8")
        except UnicodeDecodeError:
            return None

    # 1. Try to read up to `requested` bytes
    while len(buf) < requested:
        to_read = requested - len(buf)
        try:
            chunk = stream.read(to_read)
        except OSError as exc:
            return (False, _ioerror_from_errno(exc.errno, "reading from stdin"))

        if chunk is None:
            return (False, _ioerror_other("reading from stdin", 0, "unexpected None from read"))

        if not chunk:  # EOF
            break

        if not isinstance(chunk, (bytes, bytearray)):
            # Stream wasn't binary; this is a misuse, treat as error
            return (False, _ioerror_other("reading from stdin", 0, "stdin is not a binary stream"))

        buf.extend(chunk)

    # 2. First attempt to decode whatever we have
    s = decode_buf()
    if s is not None:
        # Covers:
        #   - Got exactly `requested` bytes and they're valid
        #   - Got fewer than `requested` bytes due to EOF but still valid
        #   - requested == 0 -> empty buffer -> ""
        return (True, s)

    # 3. Decode failed.
    # If we didn't even reach `requested`, we hit EOF with invalid/truncated
    # UTF-8; nothing more to read, so treat as error.
    if len(buf) < requested:
        return (False, _ioerr(_IOERR_INVALID_UTF8, "decoding bytes from stdin"))

    # 4. We have at least `requested` bytes, but they don't decode yet.
    #    Assume we may have cut the last code point. Read up to 4 more bytes,
    #    *one at a time*, retrying decode each time. This guarantees:
    #      - We never exceed requested + 4 bytes.
    #      - We stop as soon as we have the shortest valid UTF-8 prefix.
    extra = 0
    while extra < 4:
        try:
            chunk = stream.read(1)
        except OSError as exc:
            return (False, _ioerror_from_errno(exc.errno, "reading from stdin"))

        if chunk is None:
            return (False, _ioerror_other("reading from stdin", 0, "unexpected None from read"))

        if not chunk:  # EOF
            break

        if not isinstance(chunk, (bytes, bytearray)):
            return (False, _ioerror_other("reading from stdin", 0, "stdin is not a binary stream"))

        buf.extend(chunk)
        extra += 1

        s = decode_buf()
        if s is not None:
            return (True, s)

    # Still invalid after up to 4 extra bytes -> true UTF-8 error
    return (False, _ioerr(_IOERR_INVALID_UTF8, "decoding bytes from stdin"))

def read_stdin_utf8_bytes(cnt):
  def fn():
    ok, value = _read_utf8_chunk(cnt)
    if ok:
      return pure(value)
    else:
      return raise_error(value)

  return effect(fn)

def py_to_bosatsu_list(pylist):
  result = (0,)
  l = len(pylist)
  for idx in range(l):
    result = (1, pylist[l - idx - 1], result)
  return result

def step_fix(arg, fixfn):
  # this is just apply_fix(a, fixfn)
  fixed = lambda a: (4, a, fixfn)
  return fixfn(fixed)(arg)

def _prog_from_args(fn_value, args):
  bosatsu_args = py_to_bosatsu_list([_safe_text(arg) for arg in args])
  if callable(fn_value):
    return fn_value(bosatsu_args)
  if isinstance(fn_value, tuple) and len(fn_value) > 0 and callable(fn_value[0]):
    return fn_value[0](bosatsu_args)
  return fn_value

def _prog_from_main(main):
  return _prog_from_args(main, sys.argv[1:])

# Prog runs on cooperative fibers. One thread runs every fiber of a run,
# so each method of _Run below is one scheduler transition in the sense of
# the TLA+ models in docs/design/prog-concurrency. Host effects stay
# synchronous. Only sleep, joins, cede and compute let another fiber run.
# See docs/src/main/paradox/design-docs/prog_concurrency_design.md.
#
# Tags 6 and 7 are private to the runner. Programs cannot build them.
# Request(op, ...) => (6, op, ...)
# Cancel => (7,) unwinds a canceled fiber
_REQ_CEDE = 0
_REQ_COMPUTE = 1
_REQ_COMPUTE_NOW = 2
_REQ_SLEEP = 3
_REQ_START = 4
_REQ_JOIN_EITHER = 5
_REQ_WAIT_FIBER = 6
_REQ_REQUEST_CANCEL = 7
_REQ_SCOPED = 8

_cancel_prog = (7,)

# Continuation frames. Pure skips recover and Raise skips flat_map.
# Done => (0,)
# FlatMap(fn, tail) => (1, fn, tail)
# Recover(fn, tail) => (2, fn, tail)
# Acquire(use, settle, finish, tail) => (3, ...) acquire runs under the mask
# Use(resource, settle, finish, tail) => (4, ...) the body owes one settle
# Settle(outcome, finish, tail) => (5, ...) settle runs under the mask
# Handler(tail) => (6, tail) a recover handler reached during cancellation
_frame_done = (0,)

# enum Outcome: Canceled, Errored(error), Succeeded(value)
_outcome_canceled = (0,)
# enum WaitMode: Observe, CancelAndWait. All arities are zero, so ints.
_WAIT_CANCEL_AND_WAIT = 1
# enum JoinError: CyclicJoin. A single constructor without fields is unit.
_cyclic_join = ()

_FIBER_RESERVED = 0
_FIBER_READY = 1
_FIBER_RUNNING = 2
_FIBER_PARKED = 3
_FIBER_FINISHED = 4

# Bound each turn so timers and other fibers get service. Discarded
# frames count as work too.
_TURN_STEPS = 1024

class _Fiber:
  __slots__ = (
    "ident", "prog", "stack", "state", "mask", "cancel_requested",
    "canceling", "outcome", "sequence", "owner", "children", "waiting",
    "waiters", "reservations")

  def __init__(self, ident, prog, owner):
    self.ident = ident
    self.prog = prog
    self.stack = _frame_done
    self.state = _FIBER_RESERVED
    # Cancellation is deliverable only while mask is zero.
    self.mask = 0
    self.cancel_requested = False
    # Delivery has started: the fiber can only end Canceled or Errored.
    self.canceling = False
    self.outcome = None
    self.sequence = 0
    # The mandatory wait edge owner -> self, held while self is unfinished.
    self.owner = owner
    self.children = []
    self.waiting = None
    self.waiters = []
    # One list of parked children for each acquisition in progress.
    self.reservations = []

class _Wait:
  # One registration of a parked fiber. Clearing live retires it, so a
  # late wakeup cannot resume a later wait.
  __slots__ = ("fiber", "targets", "live")

  def __init__(self, fiber, targets):
    self.fiber = fiber
    self.targets = targets
    self.live = True

def _as_fiber(value):
  if isinstance(value, _Fiber):
    return value
  raise ValueError(f"invalid Fiber value: {value!r}")

cede = (6, _REQ_CEDE)

def compute(thunk):
  return (6, _REQ_COMPUTE, thunk)

def start_fiber(prog):
  return (6, _REQ_START, prog)

# Owned is a single-field struct, so an Owned value is its Fiber.
def join_either(left, right):
  return (6, _REQ_JOIN_EITHER, _as_fiber(left), _as_fiber(right))

def wait_fiber(fiber, mode):
  return (6, _REQ_WAIT_FIBER, _as_fiber(fiber), mode == _WAIT_CANCEL_AND_WAIT)

def request_cancel(child):
  return (6, _REQ_REQUEST_CANCEL, _as_fiber(child))

def scoped(acquire, use, settle, finish):
  return (6, _REQ_SCOPED, acquire, use, settle, finish)

# A teardown failure is a runner fault, raised from run like the
# scheduler's own protocol violations.
def _teardown_fault(action, cause):
  fault = Exception(f"Prog teardown failed: {action}: {cause!r}")
  fault.__cause__ = cause
  return fault

class _Run:
  def __init__(self, main):
    self.root = _Fiber(0, main, None)
    self.ready = collections.deque()
    self.timers = []
    self.next_ident = 1
    # Publication and timer order.
    self.next_sequence = 1
    # What the run owns, in acquisition order. A dict keeps that order,
    # and this module's set is the Var operation.
    self.handles = {}
    self.children = {}

  def _sequence(self):
    seq = self.next_sequence
    self.next_sequence = seq + 1
    return seq

  def _make_ready(self, f):
    f.state = _FIBER_READY
    self.ready.append(f)

  # Start unwinding. A failure already in flight keeps its typed path
  # through the handlers: it takes precedence over cancellation.
  def _deliver(self, f):
    f.canceling = True
    if f.prog[0] != 1:
      f.prog = _cancel_prog

  def _park(self, f, wait):
    f.waiting = wait
    f.state = _FIBER_PARKED
    for target in wait.targets:
      target.waiters.append(wait)

  # Retire a registration on every target. A timer finds it dead later.
  def _retire(self, wait):
    wait.live = False
    for target in wait.targets:
      target.waiters = [w for w in target.waiters if w is not wait]
    wait.fiber.waiting = None

  def _publish(self, f, outcome):
    f.outcome = outcome
    f.sequence = self._sequence()
    f.state = _FIBER_FINISHED
    f.prog = _pure_unit
    f.stack = _frame_done
    owner = f.owner
    if owner is not None:
      owner.children = [c for c in owner.children if c is not f]
    # Detach the waiter list. Each waiter resumes its request and compares
    # publication numbers then (ProgPair ValidWait).
    woken = f.waiters
    f.waiters = []
    for wait in woken:
      if wait.live:
        self._retire(wait)
        self._make_ready(wait.fiber)

  # The idempotent signal shared by request_cancel and cancel.
  def _request_cancel(self, target):
    if target.outcome is None:
      target.cancel_requested = True
      wait = target.waiting
      if wait is not None and target.mask == 0 and not target.canceling:
        # Detach only this waiter. Its next turn starts unwinding.
        self._retire(wait)
        self._make_ready(target)

  # Adding waiter -> target closes a cycle exactly when target already
  # reaches waiter, including a path of length zero (ProgJoins CheckWait).
  def _reaches(self, target, waiter):
    # This module's set is the Var operation, so keep the visited ids in
    # a dict.
    seen = {}
    todo = [target]
    while todo:
      nxt = todo.pop()
      if nxt is waiter:
        return True
      if nxt.outcome is None and nxt.ident not in seen:
        seen[nxt.ident] = True
        todo.extend(nxt.children)
        if nxt.waiting is not None:
          todo.extend(nxt.waiting.targets)
    return False

  def _start_settle(self, f, body, frame):
    f.mask += 1
    f.stack = (5, body, frame[3], frame[4])
    f.prog = frame[2](frame[1])

  # Decide between delivery and cancellation and apply finish in one
  # transition (ProgScope Handoff).
  def _handoff(self, f, body, settled, finish):
    if f.cancel_requested and f.mask == 0:
      f.canceling = True
    unwinding = f.canceling and f.mask == 0
    if unwinding and body[0] == 2:
      body = _outcome_canceled
    out = finish(body, settled)
    if out[0] == 1:
      f.prog = (1, out[1])
    elif out[0] == 2 and not unwinding:
      f.prog = (0, out[1])
    else:
      # Cancellation at this scope. Once unwinding has started a success
      # cannot be delivered.
      f.cancel_requested = True
      f.canceling = True
      f.prog = _cancel_prog

  def _commit(self, f):
    for child in f.reservations.pop():
      self._make_ready(child)

  # No child code has run and no child outcome is owed.
  def _discard(self, f):
    for child in f.reservations.pop():
      self._publish(child, _outcome_canceled)

  def _succeed(self, f, value):
    frame = f.stack
    tag = frame[0]
    if tag == 0:
      self._publish(f, (2, value))
    elif tag == 3:
      # Install the settlement frame and commit the reserved children
      # before unmasking, even if a request is pending.
      self._commit(f)
      f.stack = (4, value, frame[2], frame[3], frame[4])
      f.mask -= 1
      if f.cancel_requested and f.mask == 0 and not f.canceling:
        # A request that is now deliverable skips the body.
        self._deliver(f)
      else:
        f.prog = frame[1](value)
    elif tag == 4:
      self._start_settle(f, (2, value), frame)
    elif tag == 5:
      f.stack = frame[3]
      f.mask -= 1
      self._handoff(f, frame[1], value, frame[2])
    elif tag == 6:
      # The handler recovered. Resume cancellation and skip the success
      # continuations outside it.
      f.stack = frame[1]
      f.mask -= 1
      f.prog = _cancel_prog
    else:
      raise Exception(f"invalid Prog frame: {tag}")

  def _fail(self, f, err):
    frame = f.stack
    tag = frame[0]
    if tag == 0:
      self._publish(f, (1, err))
    elif tag == 2:
      if f.canceling and f.mask == 0:
        # A real failure crossed a handler during cancellation. Run it
        # masked, including its binds and finalizers.
        f.mask += 1
        f.stack = (6, frame[2])
      else:
        f.stack = frame[2]
      f.prog = frame[1](err)
    elif tag == 3:
      # A failed acquisition owes no release.
      self._discard(f)
      f.stack = frame[4]
      f.mask -= 1
      # A request that waited out the acquisition is deliverable here
      # with the failure in flight. The failure keeps its path, so the
      # handlers it crosses run masked.
      if f.cancel_requested and f.mask == 0 and not f.canceling:
        self._deliver(f)
    elif tag == 4:
      self._start_settle(f, (1, err), frame)
    elif tag == 6:
      f.stack = frame[1]
      f.mask -= 1
    else:
      # settle has type forall f. Prog[f, y]
      raise Exception("Prog protocol violation: settle raised an error")

  def _unwind(self, f):
    frame = f.stack
    tag = frame[0]
    if tag == 0:
      self._publish(f, _outcome_canceled)
    elif tag == 4:
      self._start_settle(f, _outcome_canceled, frame)
    elif tag == 6:
      # Only a finish that cancels inside a masked region can unwind
      # through this frame or an acquisition. The library has none.
      f.stack = frame[1]
      f.mask -= 1
    elif tag == 3:
      self._discard(f)
      f.stack = frame[4]
      f.mask -= 1
    else:
      raise Exception("Prog protocol violation: settle was canceled")

  def _perform(self, f, req):
    op = req[1]
    if op == _REQ_CEDE:
      f.prog = _pure_unit
      self._make_ready(f)
    elif op == _REQ_COMPUTE:
      # There are no compute workers on this backend. Give other fibers a
      # turn, then evaluate here. A cancellation delivered in between
      # removes the job before it runs.
      f.prog = (6, _REQ_COMPUTE_NOW, req[2])
      self._make_ready(f)
    elif op == _REQ_COMPUTE_NOW:
      f.prog = (0, req[2](()))
    elif op == _REQ_SLEEP:
      wait = _Wait(f, ())
      self._park(f, wait)
      heapq.heappush(
        self.timers, (time.monotonic_ns() + req[2], self._sequence(), wait))
    elif op == _REQ_START:
      if not f.reservations:
        raise Exception("Prog protocol violation: start outside an acquisition")
      child = _Fiber(self.next_ident, req[2], f)
      self.next_ident += 1
      f.children.append(child)
      f.reservations[-1].append(child)
      f.prog = (0, child)
    elif op == _REQ_JOIN_EITHER:
      # Inspect both outcomes and register the wait in one transition.
      # The earlier publication wins. When the fiber is woken it runs
      # this request again.
      left = req[2]
      right = req[3]
      lo = left.outcome
      ro = right.outcome
      if lo is not None and (ro is None or left is right or left.sequence < right.sequence):
        f.prog = (0, (0, lo))
      elif ro is not None:
        f.prog = (0, (1, ro))
      else:
        self._park(f, _Wait(f, (left,) if left is right else (left, right)))
    elif op == _REQ_WAIT_FIBER:
      target = req[2]
      if target.outcome is not None:
        f.prog = (0, target.outcome)
      elif self._reaches(target, f):
        # A rejected wait changes nothing.
        f.prog = (1, _cyclic_join)
      else:
        # Validate the edge, register the waiter and signal in one
        # transition.
        if req[3]:
          self._request_cancel(target)
        self._park(f, _Wait(f, (target,)))
    elif op == _REQ_REQUEST_CANCEL:
      self._request_cancel(req[2])
      f.prog = _pure_unit
    elif op == _REQ_SCOPED:
      f.mask += 1
      f.reservations.append([])
      f.stack = (3, req[3], req[4], req[5], f.stack)
      f.prog = req[2]
    else:
      raise Exception(f"invalid Prog request: {op}")

  def _turn(self, f):
    f.state = _FIBER_RUNNING
    # Check on resumption and at each scheduling boundary.
    if f.cancel_requested and f.mask == 0 and not f.canceling:
      self._deliver(f)
    prog = f.prog
    stack = f.stack
    steps = 0
    while steps < _TURN_STEPS:
      steps += 1
      prog_tag = prog[0]
      if prog_tag == 2:
        # flat_map (first because it is most common)
        stack = (1, prog[2], stack)
        prog = prog[1]
        continue
      if prog_tag == 0:
        # pure
        stack_tag = stack[0]
        if stack_tag == 1:
          fn = stack[1]
          stack = stack[2]
          prog = fn(prog[1])
          continue
        if stack_tag == 2:
          # recover, but this isn't an error
          stack = stack[2]
          continue
        f.prog = prog
        f.stack = stack
        self._succeed(f, prog[1])
      elif prog_tag == 5:
        # effect: check before starting one
        if f.cancel_requested and f.mask == 0 and not f.canceling:
          f.canceling = True
          prog = _cancel_prog
        else:
          prog = prog[1]()
        continue
      elif prog_tag == 1:
        # raise
        stack_tag = stack[0]
        if stack_tag == 1:
          # flat_map, but this is an error, just pop
          stack = stack[2]
          continue
        if stack_tag == 2 and not f.canceling:
          recfn = stack[1]
          stack = stack[2]
          prog = recfn(prog[1])
          continue
        f.prog = prog
        f.stack = stack
        self._fail(f, prog[1])
      elif prog_tag == 3:
        # recover
        stack = (2, prog[2], stack)
        prog = prog[1]
        continue
      elif prog_tag == 4:
        # apply_fix
        prog = step_fix(prog[1], prog[2])
        continue
      elif prog_tag == 6:
        if f.cancel_requested and f.mask == 0 and not f.canceling:
          f.canceling = True
          prog = _cancel_prog
          continue
        f.prog = prog
        f.stack = stack
        self._perform(f, prog)
      elif prog_tag == 7:
        stack_tag = stack[0]
        if stack_tag == 1 or stack_tag == 2:
          stack = stack[2]
          continue
        f.prog = prog
        f.stack = stack
        self._unwind(f)
      else:
        raise Exception(f"invalid Prog tag: {prog_tag}")
      # A slow path ran against the fiber's own fields.
      if f.state != _FIBER_RUNNING:
        return
      prog = f.prog
      stack = f.stack

    f.prog = prog
    f.stack = stack
    self._make_ready(f)

  def _fire(self, wait):
    f = wait.fiber
    self._retire(wait)
    f.prog = _pure_unit
    self._make_ready(f)

  # Release what the program left behind. No fiber runs again: either
  # the root has its outcome and every scope has joined its children, or
  # a host fault abandoned them. One failure does not skip the rest.
  # Returns the failures in the order they happened.
  def _teardown(self):
    faults = []
    # Stop the children first, in spawn order, so that no child still
    # uses a handle when it closes, including one lent through UseHandle.
    for child in list(self.children):
      try:
        # No grace period: kill at once. A child that has exited is only
        # collected.
        _stop_core_process(child, True)
      except Exception as exc:
        faults.append(_teardown_fault("killing a child", exc))
        # This child may never exit, so collect it only if it has.
        try:
          _poll_core_process(child)
        except Exception as poll_exc:
          faults.append(_teardown_fault("reaping a child", poll_exc))
        continue
      try:
        _wait_core_process(child)
      except Exception as exc:
        faults.append(_teardown_fault("reaping a child", exc))
    # Newest first.
    for handle in reversed(list(self.handles)):
      try:
        _close_core_handle(handle)
      except Exception as exc:
        faults.append(_teardown_fault("closing a handle", exc))
    # The run is over. It no longer owns a child it could not collect.
    for child in list(self.children):
      _disown_child(child)
    return faults

  # One run: schedule the fibers until the root has its outcome, then
  # tear down. A teardown failure fails the run whatever the root's
  # outcome was.
  def run(self):
    previous = getattr(_scheduling, "run", None)
    _scheduling.run = self
    try:
      try:
        result = self._schedule()
      finally:
        # A host fault that leaves the scheduler abandons its fibers
        # without unwinding them. Tearing down here still bounds the leak
        # to the run. That fault is the run's first failure, so it stays
        # the one reported.
        faults = self._teardown()
    finally:
      _scheduling.run = previous
    if faults:
      raise faults[0]
    return result

  def _schedule(self):
    root = self.root
    ready = self.ready
    timers = self.timers
    self._make_ready(root)
    while root.outcome is None:
      # Deliver every timer that is due, so a busy fiber cannot starve one.
      while timers and (not timers[0][2].live or timers[0][0] <= time.monotonic_ns()):
        wait = heapq.heappop(timers)[2]
        if wait.live:
          self._fire(wait)
      if ready:
        self._turn(ready.popleft())
      elif timers:
        # Keep the deadline in integer nanoseconds. Convert at most a day
        # to host seconds and recheck the clock after each wait. A host
        # failure escapes the run, since sleep has no typed error.
        remaining = timers[0][0] - time.monotonic_ns()
        if remaining > 0:
          time.sleep(min(remaining, 86_400_000_000_000) / 1_000_000_000)
      else:
        # Joins are acyclic and every other wait is a timer.
        raise Exception("Prog protocol violation: no fiber can make progress")

    out = root.outcome
    if out[0] == 2:
      return (True, out[1])
    if out[0] == 1:
      return (False, out[1])
    # Nothing holds the root's fiber, so nothing can cancel it.
    raise Exception("Prog protocol violation: the root fiber was canceled")

def _run_prog_value(arg):
  return _Run(arg).run()

def float32_bits_to_Float64(bits):
  # Use explicit network byte order so this is independent of host endianness.
  raw = int(bits) & 0xFFFFFFFF
  return _struct.unpack(">f", _struct.pack(">I", raw))[0]


def float64_to_float32_bits(value):
  # Return the IEEE754 binary32 bit pattern as an unsigned Int value.
  packed = _struct.pack(">f", float(value))
  return _struct.unpack(">I", packed)[0]

# main: List[String] -> Prog[String, Int]
def run(main):
  ok, value = _run_prog_value(_prog_from_main(main))
  if ok:
    sys.exit(value)
  raise Exception(value)

def run_test(prog_test, args=None):
  run_args = [] if args is None else list(args)
  ok, value = _run_prog_value(_prog_from_args(prog_test, run_args))
  if ok:
    return value
  raise AssertionError(f"ProgTest raised uncaught error: {value!r}")
