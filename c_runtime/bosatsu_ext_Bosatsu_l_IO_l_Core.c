#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "bosatsu_ext_Bosatsu_l_IO_l_Core.h"
#include "bosatsu_ext_Bosatsu_l_Bytes.h"
#include "bosatsu_ext_Bosatsu_l_Prog.h"
#include "bosatsu_ext_Bosatsu_l_Prog_internal.h"

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <gc.h>
#include <limits.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <signal.h>
#if !defined(__linux__)
#include <spawn.h>
#else
#include <pthread.h>
#endif
#include <sys/wait.h>
#if defined(__linux__)
#include <sys/syscall.h>
#endif
#include <time.h>
#include <unistd.h>
#include <uv.h>

#if defined(__APPLE__) || defined(__linux__)
int mkstemps(char *template, int suffixlen);
#endif

// Bosatsu/IO/Error enum variant indices (must match Bosatsu/IO/Error.bosatsu)
enum
{
  BSTS_IOERR_NotFound = 0,
  BSTS_IOERR_AccessDenied = 1,
  BSTS_IOERR_AlreadyExists = 2,
  BSTS_IOERR_NotDirectory = 3,
  BSTS_IOERR_IsDirectory = 4,
  BSTS_IOERR_NotEmpty = 5,
  BSTS_IOERR_TooManyOpenFiles = 6,
  BSTS_IOERR_ReadOnlyFileSystem = 7,
  BSTS_IOERR_CrossDeviceLink = 8,
  BSTS_IOERR_NoSpace = 9,
  BSTS_IOERR_QuotaExceeded = 10,
  BSTS_IOERR_NameTooLong = 11,
  BSTS_IOERR_InvalidArgument = 12,
  BSTS_IOERR_InvalidUtf8 = 13,
  BSTS_IOERR_BadFileDescriptor = 14,
  BSTS_IOERR_Interrupted = 15,
  BSTS_IOERR_WouldBlock = 16,
  BSTS_IOERR_TimedOut = 17,
  BSTS_IOERR_BrokenPipe = 18,
  BSTS_IOERR_Unsupported = 19,
  BSTS_IOERR_Other = 20
};

#define BSTS_POSIX_MODE_MASK 07777
#define BSTS_UV_IO_CHUNK_MAX ((unsigned int)INT_MAX)
#define BSTS_STREAM_TURN_BYTES (64U * 1024)

typedef enum
{
  BSTS_HANDLE_STDIN = 0,
  BSTS_HANDLE_STDOUT = 1,
  BSTS_HANDLE_STDERR = 2,
  BSTS_HANDLE_FILE = 3,
  BSTS_HANDLE_DIR = 4
} BSTS_Handle_Kind;

// A code point is at most 4 bytes, so an incomplete one is at most 3.
#define BSTS_CORE_UTF8_PENDING_MAX 3

// The bytes of an incomplete code point at the end of what read_utf8 read.
// The next read on the handle returns them first.
typedef struct
{
  unsigned char bytes[BSTS_CORE_UTF8_PENDING_MAX];
  unsigned char len;
} BSTS_Core_Utf8_Pending;

typedef struct BSTS_Core_Transfer BSTS_Core_Transfer;
typedef struct BSTS_Core_IO_Operation BSTS_Core_IO_Operation;

typedef enum
{
  BSTS_IO_UNCLASSIFIED,
  BSTS_IO_FILE,
  BSTS_IO_STREAM
} BSTS_Core_IO_Kind;

typedef struct
{
  BSTS_Core_Utf8_Pending utf8_pending;
  BSTS_Core_Transfer *reader;
  BSTS_Core_Transfer *writer;
  _Bool borrowed;
  // What the descriptor was found to be, for the handles that share this
  // state to learn it from.
  BSTS_Core_IO_Kind io_kind;
} BSTS_Core_Handle_State;

typedef struct BSTS_Core_Handle BSTS_Core_Handle;
typedef struct BSTS_Core_Run BSTS_Core_Run;
struct BSTS_Core_Process;

struct BSTS_Core_Handle
{
  BSTS_Handle_Kind kind;
  BSTS_Core_IO_Kind io_kind;
  uv_file file;
  FILE *stdio_file;
  int readable;
  int writable;
  int close_on_close;
  int closed;
  _Bool close_started;
  BSTS_Core_IO_Operation *close_waiters;
  BSTS_Core_Handle_State owned_state;
  BSTS_Core_Handle_State *state;
  // The run that owns this handle and its neighbors in that run's list.
  BSTS_Core_Run *owner;
  BSTS_Core_Handle *newer;
  BSTS_Core_Handle *older;
};

// What one run owns (see "What a run owns" in the Prog concurrency design).
// A handle enters when the loop accepts the result of the operation that
// opened it and leaves when a close is attempted on it. A child enters when
// the loop accepts its spawn and leaves when its exit status is collected.
// Neither depends on the fiber that asked: a fiber canceled meanwhile never
// receives the value, and the run still owns the resource. The standard
// streams and what run_capture uses are never listed.
//
// Only the loop reads or writes the lists. The scheduler keeps this struct
// reachable, and the lists keep every owned handle and child reachable
// after the program has dropped its last reference.
struct BSTS_Core_Run
{
  BSTS_Core_Handle_State stdio[3];
  BSTS_Core_Handle *handles;              // newest first, the order teardown closes them in
  struct BSTS_Core_Process *children;     // in spawn order, the order teardown kills them in
  struct BSTS_Core_Process *last_child;
  int fault; // the first teardown failure, as a libuv error
};

typedef struct
{
  uv_timer_t timer;
  BSTS_Prog_Suspended *suspended;
  BValue remaining_nanos;
  uint64_t started;
  int fault;
} BSTS_Core_Sleep_Request;

#define BSTS_CORE_PROCESS_MAGIC 0x42505350u

// Wait requests link back to the owning process, and the process stores the
// currently pending request, so forward-declare the recursive request type.
typedef struct BSTS_Core_Wait_Request BSTS_Core_Wait_Request;

typedef struct
{
  uv_timer_t timer;
  pid_t pid;
  void *owner;
  void (*finished)(void *, int, int);
} BSTS_Child_Watch;

typedef struct BSTS_Core_Process
{
  uint32_t magic;
  BSTS_Child_Watch *watch;
  int exited;
  int exit_code;
  int term_signal;
  int exit_error;
  BSTS_Core_Wait_Request *waiters;
  BSTS_Core_Handle_State *borrows[3];
  // The run that owns this child and its neighbors in that run's list.
  BSTS_Core_Run *owner;
  struct BSTS_Core_Process *spawned_before;
  struct BSTS_Core_Process *spawned_after;
} BSTS_Core_Process;

static uint64_t bsts_timeout_millis_from_nanos_value(BValue nanos_value);

typedef struct
{
  BValue args;
  BSTS_Core_Process *process;
  pid_t pid;
  char *cmd;
  char **argv;
  char *cwd;
  char **env;
  int argc;
  unsigned int stdio_flags[3];
  uv_file stdio_fds[3];
  uv_file pipe_parent_fds[3];
  uv_file pipe_child_fds[3];
  BSTS_Core_Handle *pipe_parent_handles[3];
  BValue stdio_results[3];
} BSTS_Core_Spawn_Request;

struct BSTS_Core_Wait_Request
{
  BSTS_Core_Process *process;
  BSTS_Core_Wait_Request **previous;
  BSTS_Core_Wait_Request *next;
  BSTS_Prog_Suspended *suspended;
  uv_timer_t timer;
  uint64_t timeout_millis;
  int has_timer;
  BValue result;
  int result_is_error;
  // The error only confirms a withdrawal the runner asked for.
  _Bool interrupted;
};

// IOError text is for people to read, so where it is not UTF-8 we replace the
// bad bytes with U+FFFD rather than lose the error. Contexts can hold OS bytes
// (TMPDIR, a directory entry name), and bsts_contextf truncates to a fixed
// buffer, which can cut a code point of a long path or prefix in two.
static BValue bsts_ioerror_text(const char *text)
{
  return bsts_string_from_utf8_lossy(strlen(text), text);
}

static BValue bsts_ioerror_context(const char *context)
{
  if (!context)
  {
    context = "";
  }
  return bsts_ioerror_text(context);
}

static BValue bsts_ioerror_known(int variant, const char *context)
{
  return alloc_enum1(variant, bsts_ioerror_context(context));
}

static BValue bsts_ioerror_other(const char *context, int code, const char *msg)
{
  if (!msg)
  {
    msg = "unknown error";
  }
  BValue ctxv = bsts_ioerror_context(context);
  // strerror text depends on the C locale
  BValue msgv = bsts_ioerror_text(msg);
  BValue codev = bsts_integer_from_int(code);
  return alloc_enum3(BSTS_IOERR_Other, ctxv, codev, msgv);
}

static BValue bsts_ioerror_from_errno(int err, const char *context)
{
  switch (err)
  {
#ifdef ENOENT
  case ENOENT:
    return bsts_ioerror_known(BSTS_IOERR_NotFound, context);
#endif
#ifdef EACCES
  case EACCES:
    return bsts_ioerror_known(BSTS_IOERR_AccessDenied, context);
#endif
#ifdef EEXIST
  case EEXIST:
    return bsts_ioerror_known(BSTS_IOERR_AlreadyExists, context);
#endif
#ifdef ENOTDIR
  case ENOTDIR:
    return bsts_ioerror_known(BSTS_IOERR_NotDirectory, context);
#endif
#ifdef EISDIR
  case EISDIR:
    return bsts_ioerror_known(BSTS_IOERR_IsDirectory, context);
#endif
#ifdef ENOTEMPTY
  case ENOTEMPTY:
    return bsts_ioerror_known(BSTS_IOERR_NotEmpty, context);
#endif
#ifdef EMFILE
  case EMFILE:
    return bsts_ioerror_known(BSTS_IOERR_TooManyOpenFiles, context);
#endif
#ifdef EROFS
  case EROFS:
    return bsts_ioerror_known(BSTS_IOERR_ReadOnlyFileSystem, context);
#endif
#ifdef EXDEV
  case EXDEV:
    return bsts_ioerror_known(BSTS_IOERR_CrossDeviceLink, context);
#endif
#ifdef ENOSPC
  case ENOSPC:
    return bsts_ioerror_known(BSTS_IOERR_NoSpace, context);
#endif
#ifdef EDQUOT
  case EDQUOT:
    return bsts_ioerror_known(BSTS_IOERR_QuotaExceeded, context);
#endif
#ifdef ENAMETOOLONG
  case ENAMETOOLONG:
    return bsts_ioerror_known(BSTS_IOERR_NameTooLong, context);
#endif
#ifdef EINVAL
  case EINVAL:
    return bsts_ioerror_known(BSTS_IOERR_InvalidArgument, context);
#endif
#ifdef EILSEQ
  case EILSEQ:
    return bsts_ioerror_known(BSTS_IOERR_InvalidUtf8, context);
#endif
#ifdef EBADF
  case EBADF:
    return bsts_ioerror_known(BSTS_IOERR_BadFileDescriptor, context);
#endif
#ifdef EINTR
  case EINTR:
    return bsts_ioerror_known(BSTS_IOERR_Interrupted, context);
#endif
#ifdef EAGAIN
  case EAGAIN:
    return bsts_ioerror_known(BSTS_IOERR_WouldBlock, context);
#endif
#if defined(EWOULDBLOCK) && (!defined(EAGAIN) || (EWOULDBLOCK != EAGAIN))
  case EWOULDBLOCK:
    return bsts_ioerror_known(BSTS_IOERR_WouldBlock, context);
#endif
#ifdef ETIMEDOUT
  case ETIMEDOUT:
    return bsts_ioerror_known(BSTS_IOERR_TimedOut, context);
#endif
#ifdef EPIPE
  case EPIPE:
    return bsts_ioerror_known(BSTS_IOERR_BrokenPipe, context);
#endif
#ifdef EOPNOTSUPP
  case EOPNOTSUPP:
    return bsts_ioerror_known(BSTS_IOERR_Unsupported, context);
#endif
#if defined(ENOTSUP) && (!defined(EOPNOTSUPP) || (ENOTSUP != EOPNOTSUPP))
  case ENOTSUP:
    return bsts_ioerror_known(BSTS_IOERR_Unsupported, context);
#endif
  default:
    return bsts_ioerror_other(context, err, strerror(err));
  }
}

static BValue bsts_ioerror_from_errno_default(int err, const char *context)
{
  if (err == 0)
  {
#ifdef EIO
    err = EIO;
#else
    return bsts_ioerror_other(context, 0, "unknown error");
#endif
  }
  return bsts_ioerror_from_errno(err, context);
}

static BValue bsts_ioerror_from_uv(int err, const char *context)
{
  if (err < 0)
  {
    return bsts_ioerror_from_errno(-err, context);
  }
  return bsts_ioerror_from_errno_default(err, context);
}

static inline BValue bsts_ioerror_invalid_argument(const char *context)
{
  return bsts_ioerror_known(BSTS_IOERR_InvalidArgument, context);
}

static inline BValue bsts_ioerror_invalid_utf8(const char *context)
{
  return bsts_ioerror_known(BSTS_IOERR_InvalidUtf8, context);
}

static inline BValue bsts_ioerror_bad_fd(const char *context)
{
  return bsts_ioerror_known(BSTS_IOERR_BadFileDescriptor, context);
}

static inline BValue bsts_ioerror_unsupported(const char *context)
{
  return bsts_ioerror_known(BSTS_IOERR_Unsupported, context);
}

static int bsts_core_teardown(void *io_state, BSTS_Prog_Teardown_Phase phase);

// The run's state, created on first use together with its teardown.
static BSTS_Core_Run *bsts_core_run(BSTS_Prog_Suspended *suspended)
{
  void **slot = bsts_Bosatsu_Prog_io_state(suspended);
  if (*slot == NULL)
  {
    *slot = GC_malloc(sizeof(BSTS_Core_Run));
    if (*slot == NULL)
      abort();
    bsts_Bosatsu_Prog_on_teardown(suspended, bsts_core_teardown);
  }
  return *slot;
}

static void bsts_core_bind_handle(BSTS_Prog_Suspended *suspended, BSTS_Core_Handle *handle)
{
  if (handle->kind <= BSTS_HANDLE_STDERR)
  {
    handle->state = &bsts_core_run(suspended)->stdio[handle->kind];
    // A program makes a new handle each time it names stdin, stdout or
    // stderr. The run found out what the descriptor is for the first of
    // them, on a worker, and the rest need not go there to ask again.
    if (handle->io_kind == BSTS_IO_UNCLASSIFIED)
      handle->io_kind = handle->state->io_kind;
  }
}

// The run owns an open descriptor that a close would release. The standard
// streams have close_on_close zero and stay with the process.
static void bsts_core_own_handle(BSTS_Core_Run *run, BSTS_Core_Handle *handle)
{
  if (!handle->close_on_close || handle->closed || handle->owner != NULL)
    return;
  handle->owner = run;
  handle->newer = NULL;
  handle->older = run->handles;
  if (run->handles != NULL)
    run->handles->newer = handle;
  run->handles = handle;
}

static void bsts_core_disown_handle(BSTS_Core_Handle *handle)
{
  BSTS_Core_Run *run = handle->owner;
  if (run == NULL)
    return;
  if (handle->newer != NULL)
    handle->newer->older = handle->older;
  else
    run->handles = handle->older;
  if (handle->older != NULL)
    handle->older->newer = handle->newer;
  // A handle the program still holds must not keep its neighbors reachable.
  handle->owner = NULL;
  handle->newer = NULL;
  handle->older = NULL;
}

static BValue bsts_core_busy_error(void)
{
  return bsts_ioerror_known(BSTS_IOERR_WouldBlock, "handle is busy");
}

static _Bool bsts_core_transfer_uses(BSTS_Core_Transfer *transfer, BSTS_Core_Handle *handle);
static void bsts_core_transfer_close(BSTS_Core_Transfer *transfer, BSTS_Core_Handle *handle);

struct BSTS_Core_IO_Operation
{
  BValue args;
  BValue (*work)(BValue);
  // For an operation that opens a handle: finds it in the successful value.
  BValue (*opened)(BValue);
  BSTS_Core_Handle *handle;
  BSTS_Prog_Suspended *suspended;
  BSTS_Core_IO_Operation *next;
  _Bool closing;
  _Bool close_attempted;
};

static BValue bsts_core_io_worker_error(int status)
{
  return bsts_ioerror_from_uv(status, "dispatching native IO");
}

static BValue bsts_core_io_work(BValue arg)
{
  BSTS_Core_IO_Operation *operation = BSTS_PTR(BSTS_Core_IO_Operation, arg);
  return operation->work(operation->args);
}

static BValue bsts_core_close_work(BValue arg)
{
  BSTS_Core_IO_Operation *operation = BSTS_PTR(BSTS_Core_IO_Operation, arg);
  operation->close_attempted = 1;
  return operation->work(operation->args);
}

static void bsts_core_close_complete(BSTS_Prog_Suspended *suspended, BValue result)
{
  BSTS_Core_IO_Operation *operation =
      BSTS_PTR(BSTS_Core_IO_Operation, bsts_Bosatsu_Prog_suspended_request(suspended));
  BSTS_Core_Handle *handle = operation->handle;
  if (operation->close_attempted)
  {
    // Even a reported close failure can release the native descriptor, so
    // the attempt ends the run's ownership too. A close that never reached
    // the worker leaves the handle open and owned.
    handle->closed = 1;
    if (handle->close_on_close)
      handle->file = -1;
    bsts_core_disown_handle(handle);
  }
  BSTS_Core_IO_Operation *waiter = handle->close_waiters;
  handle->close_waiters = NULL;
  handle->close_started = 0;
  while (waiter != NULL)
  {
    bsts_Bosatsu_Prog_suspended_result(waiter->suspended, result);
    waiter = waiter->next;
  }
}

// The worker opened a descriptor and the loop accepts it here, so this is
// where the run starts to own it. That comes before the result is offered
// to the fiber: a fiber canceled while the open ran drops the value on its
// next turn, and the descriptor is then closed when the run ends.
static void bsts_core_open_complete(BSTS_Prog_Suspended *suspended, BValue result)
{
  BSTS_Core_IO_Operation *operation =
      BSTS_PTR(BSTS_Core_IO_Operation, bsts_Bosatsu_Prog_suspended_request(suspended));
  if (get_variant(result) == 0)
  {
    BValue handle = operation->opened(get_enum_index(result, 0));
    bsts_core_own_handle(bsts_core_run(suspended), BSTS_PTR(BSTS_Core_Handle, handle));
  }
  bsts_Bosatsu_Prog_suspended_result(suspended, result);
}

static void bsts_core_maybe_close(BSTS_Core_Handle *handle)
{
  if (handle == NULL || handle->close_waiters == NULL || handle->close_started)
    return;
  BSTS_Core_Handle_State *state = handle->state;
  if (bsts_core_transfer_uses(state->reader, handle) || bsts_core_transfer_uses(state->writer, handle))
    return;

  handle->close_started = 1;
  BSTS_Prog_Suspended *suspended = handle->close_waiters->suspended;
  int status = bsts_Bosatsu_Prog_suspended_submit_io(
      suspended, bsts_core_close_work, bsts_core_io_worker_error, bsts_core_close_complete);
  if (status < 0)
  {
    bsts_core_close_complete(suspended, bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_core_io_worker_error(status)));
  }
}

static BValue bsts_core_flush_effect(BValue handle_value);

static int bsts_core_io_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_IO_Operation *operation =
      BSTS_PTR(BSTS_Core_IO_Operation, bsts_Bosatsu_Prog_suspended_request(suspended));
  BSTS_Core_Handle *handle = operation->handle;
  if (handle != NULL)
  {
    bsts_core_bind_handle(suspended, handle);
    BSTS_Core_Handle_State *state = handle->state;
    if (operation->closing)
    {
      if (handle->closed && handle->close_waiters == NULL)
      {
        bsts_Bosatsu_Prog_suspended_success(suspended, bsts_unit_value());
        return 0;
      }
      if (state->borrowed)
      {
        bsts_Bosatsu_Prog_suspended_error(suspended, bsts_core_busy_error());
        return 0;
      }
      operation->suspended = suspended;
      operation->next = handle->close_waiters;
      handle->close_waiters = operation;
      if (operation->next == NULL)
      {
        bsts_core_transfer_close(state->reader, handle);
        bsts_core_transfer_close(state->writer, handle);
        bsts_core_maybe_close(handle);
      }
      return 0;
    }
    if (handle->closed || handle->close_waiters != NULL)
    {
      bsts_Bosatsu_Prog_suspended_error(suspended, bsts_ioerror_bad_fd("handle is closed or closing"));
      return 0;
    }
    if (state->borrowed || state->reader || state->writer)
    {
      bsts_Bosatsu_Prog_suspended_error(suspended, bsts_core_busy_error());
      return 0;
    }
    // A flush needs no worker. The runtime keeps no buffer for a descriptor
    // it opened, and its own writes to a standard stream go to the
    // descriptor, past stdio. So stdio's buffer holds only what trace and
    // the test runner printed, and it is almost always empty. Those print
    // from this thread and already wait here when the buffer fills, so the
    // flush waits for nothing that they would not.
    if (operation->work == bsts_core_flush_effect)
    {
      bsts_Bosatsu_Prog_suspended_result(suspended, bsts_core_flush_effect(operation->args));
      return 0;
    }
  }
  int status = bsts_Bosatsu_Prog_suspended_submit_io(
      suspended, bsts_core_io_work, bsts_core_io_worker_error,
      operation->opened != NULL ? bsts_core_open_complete : bsts_Bosatsu_Prog_suspended_result);
  if (status < 0)
  {
    bsts_Bosatsu_Prog_suspended_error(suspended, bsts_core_io_worker_error(status));
  }
  return 0;
}

static BValue bsts_core_io_suspend(BValue arg)
{
  return bsts_Bosatsu_Prog_suspend(arg, bsts_core_io_start);
}

static BValue bsts_core_io_operation(
    BValue args, BValue (*work)(BValue), BValue (*opened)(BValue), BValue handle, _Bool closing)
{
  BSTS_Core_IO_Operation *operation = GC_malloc(sizeof(*operation));
  if (operation == NULL)
  {
    perror("GC_malloc failure in bsts_core_io_effect");
    abort();
  }
  operation->args = args;
  operation->work = work;
  operation->opened = opened;
  operation->handle = handle ? BSTS_PTR(BSTS_Core_Handle, handle) : NULL;
  operation->closing = closing;
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_io_suspend);
  return bsts_prog_effect(BSTS_VALUE_FROM_PTR(operation), &effect);
}

static BValue bsts_core_io_handle_effect(BValue args, BValue (*work)(BValue), BValue handle, _Bool closing)
{
  return bsts_core_io_operation(args, work, NULL, handle, closing);
}

static BValue bsts_core_io_effect(BValue args, BValue (*work)(BValue))
{
  return bsts_core_io_operation(args, work, NULL, (BValue)0, 0);
}

static BValue bsts_core_opened_handle(BValue handle)
{
  return handle;
}

// TempFile(path, handle)
static BValue bsts_core_opened_temp_file(BValue temp_file)
{
  return get_struct_index(temp_file, 1);
}

// An operation whose successful value carries a handle the run then owns.
static BValue bsts_core_open_effect(BValue args, BValue (*work)(BValue), BValue (*opened)(BValue))
{
  return bsts_core_io_operation(args, work, opened, (BValue)0, 0);
}

static BSTS_Core_Handle *bsts_core_unbox_handle(BValue handle)
{
  return BSTS_PTR(BSTS_Core_Handle, handle);
}

static BValue bsts_core_make_handle(
    BSTS_Handle_Kind kind,
    uv_file file,
    FILE *stdio_file,
    int readable,
    int writable,
    int close_on_close)
{
  // This allocation does not cross an unboxed Bosatsu object: all inputs are
  // primitive or native handles, and the returned handle is rooted by callers.
  BSTS_Core_Handle *h = (BSTS_Core_Handle *)GC_malloc(sizeof(BSTS_Core_Handle));
  if (h == NULL)
  {
    perror("GC_malloc failure in bsts_core_make_handle");
    abort();
  }
  h->kind = kind;
  h->file = file;
  h->stdio_file = stdio_file;
  h->readable = readable;
  h->writable = writable;
  h->close_on_close = close_on_close;
  h->closed = 0;
  h->io_kind = BSTS_IO_UNCLASSIFIED;
  h->state = &h->owned_state;
  return BSTS_VALUE_FROM_PTR(h);
}

static BSTS_Core_Utf8_Pending *bsts_core_utf8_pending(BSTS_Core_Handle *handle)
{
  return &handle->state->utf8_pending;
}

static void bsts_core_utf8_pending_set(BSTS_Core_Utf8_Pending *pending, const char *bytes, size_t len)
{
  // callers pass at most BSTS_CORE_UTF8_PENDING_MAX bytes
  memcpy(pending->bytes, bytes, len);
  pending->len = (unsigned char)len;
}

static ssize_t bsts_core_uv_fs_cleanup_start_result(int start, uv_fs_t *req, const char *context)
{
  ssize_t result = (start < 0) ? (ssize_t)start : req->result;
  uv_fs_req_cleanup(req);
  if (result < 0)
  {
    errno = -((int)result);
    (void)context;
    return -1;
  }
  return result;
}

static unsigned int bsts_core_uv_io_chunk_size(size_t len)
{
  return (len > (size_t)BSTS_UV_IO_CHUNK_MAX)
      ? BSTS_UV_IO_CHUNK_MAX
      : (unsigned int)len;
}

unsigned int bsts_core_test_uv_io_chunk_size(size_t len)
{
  return bsts_core_uv_io_chunk_size(len);
}

uint64_t bsts_core_test_timeout_millis_from_nanos(BValue nanos_value)
{
  return bsts_timeout_millis_from_nanos_value(nanos_value);
}

// An incomplete UTF-8 character belongs to the next read. Restore the
// logical cursor before mutating a seekable read/write file.
static int bsts_core_rewind_pending(BSTS_Core_Handle *handle)
{
  if (handle->kind == BSTS_HANDLE_FILE && handle->state->utf8_pending.len)
  {
    if (lseek(handle->file, -(off_t)handle->state->utf8_pending.len, SEEK_CUR) == (off_t)-1)
      return -1;
    handle->state->utf8_pending.len = 0;
  }
  return 0;
}

// Only for NUL-terminated OS arguments. The caller must check for NULL
// (EINVAL for embedded NUL, ENOMEM for allocation failure) and free the
// returned copy on success. Neither String nor a byte slice is a C string.
static char *bsts_copy_os_arg(const void *data, size_t len)
{
  if (len && memchr(data, 0, len))
  {
    errno = EINVAL;
    return NULL;
  }
  char *out = malloc(len + 1);
  if (!out)
  {
    errno = ENOMEM;
    return NULL;
  }
  if (len)
  {
    memcpy(out, data, len);
  }
  out[len] = '\0';
  return out;
}

// Same ownership and error contract as bsts_copy_os_arg.
static char *bsts_string_to_cstr(BValue str)
{
  BSTS_String_View view = bsts_string_view_ref(&str);
  return bsts_copy_os_arg(view.bytes, view.len);
}

static void bsts_core_free_spawn_request_strings(BSTS_Core_Spawn_Request *request)
{
  if (request->argv != NULL)
  {
    for (int i = 0; i < request->argc; i++)
    {
      free(request->argv[i]);
    }
    free(request->argv);
    request->argv = NULL;
  }
  free(request->cwd);
  request->cwd = NULL;
  if (request->env != NULL)
  {
    for (size_t i = 0; request->env[i] != NULL; i++)
      free(request->env[i]);
    free(request->env);
    request->env = NULL;
  }
  free(request->cmd);
  request->cmd = NULL;
}

static int bsts_core_list_length(BValue list, int *out)
{
  int len = 0;
  BValue cursor = list;
  while (1)
  {
    ENUM_TAG tag = get_variant_tagless(cursor, 1);
    if (tag == 0)
    {
      *out = len;
      return 1;
    }
    if (tag != 1 || len == INT_MAX)
    {
      return 0;
    }
    len++;
    cursor = bsts_list_tail(cursor);
  }
}

static int bsts_core_process_args_to_argv(
    BValue cmd_value,
    BValue args_value,
    BSTS_Core_Spawn_Request *request)
{
  int arg_count = 0;
  if (!bsts_core_list_length(args_value, &arg_count))
  {
    return 0;
  }

  request->cmd = bsts_string_to_cstr(cmd_value);
  if (request->cmd == NULL)
  {
    return 0;
  }

  request->argc = arg_count + 1;
  request->argv = (char **)calloc((size_t)request->argc + 1U, sizeof(char *));
  if (request->argv == NULL)
  {
    return 0;
  }

  request->argv[0] = bsts_string_to_cstr(cmd_value);
  if (request->argv[0] == NULL)
  {
    return 0;
  }

  BValue cursor = args_value;
  for (int i = 1; i < request->argc; i++)
  {
    request->argv[i] = bsts_string_to_cstr(bsts_list_head(cursor));
    if (request->argv[i] == NULL)
    {
      return 0;
    }
    cursor = bsts_list_tail(cursor);
  }
  request->argv[request->argc] = NULL;
  return 1;
}

static void bsts_core_close_fd_if_open(uv_file *fd)
{
  if (*fd >= 0)
  {
    int open_fd = *fd;
    *fd = -1;
    (void)close(open_fd);
  }
}

static void bsts_core_spawn_close_child_pipe_ends(BSTS_Core_Spawn_Request *request)
{
  for (int i = 0; i < 3; i++)
  {
    bsts_core_close_fd_if_open(&request->pipe_child_fds[i]);
  }
}

static void bsts_core_spawn_close_parent_pipe_ends(BSTS_Core_Spawn_Request *request)
{
  for (int i = 0; i < 3; i++)
  {
    bsts_core_close_fd_if_open(&request->pipe_parent_fds[i]);
    if (request->pipe_parent_handles[i] != NULL)
    {
      request->pipe_parent_handles[i]->closed = 1;
      request->pipe_parent_handles[i]->file = -1;
    }
  }
}

static int bsts_core_set_close_on_exec(uv_file fd)
{
  int flags = fcntl((int)fd, F_GETFD);
  if (flags < 0)
  {
    return -1;
  }
  return fcntl((int)fd, F_SETFD, flags | FD_CLOEXEC);
}

static int bsts_core_pipe_cloexec(int fds[2])
{
#if defined(__linux__) && defined(SYS_pipe2) && defined(O_CLOEXEC)
  if (syscall(SYS_pipe2, fds, O_CLOEXEC) == 0)
  {
    return 0;
  }
  if (errno != ENOSYS)
  {
    return -1;
  }
#endif

  if (pipe(fds) != 0)
  {
    return -1;
  }
  if (bsts_core_set_close_on_exec((uv_file)fds[0]) != 0 ||
      bsts_core_set_close_on_exec((uv_file)fds[1]) != 0)
  {
    int saved_errno = errno;
    (void)close(fds[0]);
    (void)close(fds[1]);
    errno = saved_errno;
    return -1;
  }
  return 0;
}

static int bsts_core_spawn_pipe_for_stdio(BSTS_Core_Spawn_Request *request, int index)
{
  int fds[2] = {-1, -1};
  if (bsts_core_pipe_cloexec(fds) != 0)
  {
    return 0;
  }

  int parent_index = (index == 0) ? 1 : 0;
  int child_index = (index == 0) ? 0 : 1;
  uv_file parent_fd = (uv_file)fds[parent_index];
  uv_file child_fd = (uv_file)fds[child_index];

  int parent_readable = (index != 0);
  int parent_writable = (index == 0);
  BValue handle_value = bsts_core_make_handle(
      BSTS_HANDLE_FILE,
      parent_fd,
      NULL,
      parent_readable,
      parent_writable,
      1);
  request->pipe_parent_fds[index] = parent_fd;
  request->pipe_child_fds[index] = child_fd;
  request->pipe_parent_handles[index] = bsts_core_unbox_handle(handle_value);
  request->pipe_parent_handles[index]->io_kind = BSTS_IO_STREAM;
  request->stdio_results[index] = bsts_option_some(handle_value);
  request->stdio_flags[index] = UV_INHERIT_FD;
  request->stdio_fds[index] = child_fd;
  return 1;
}

static int bsts_core_spawn_use_handle_for_stdio(
    BSTS_Core_Spawn_Request *request,
    int index,
    BValue stdio_value,
    BValue *error)
{
  BValue handle_value = get_tagless_index(stdio_value, 0);
  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    *error = bsts_ioerror_bad_fd("spawn stdio handle is closed");
    return 0;
  }
  if (index == 0 && !handle->readable)
  {
    *error = bsts_ioerror_bad_fd("spawn stdin handle must be readable");
    return 0;
  }
  if (index != 0 && !handle->writable)
  {
    *error = bsts_ioerror_bad_fd("spawn output handle must be writable");
    return 0;
  }
  if (index == 0)
  {
    // read_utf8 can retain the beginning of a multibyte scalar. Restore
    // those bytes to the cursor inherited by the child, or refuse a pipe
    // whose pending bytes would otherwise be silently skipped.
    BSTS_Core_Utf8_Pending *pending = bsts_core_utf8_pending(handle);
    if (pending->len)
    {
      if (lseek(handle->file, -(off_t)pending->len, SEEK_CUR) == (off_t)-1)
      {
        *error = bsts_ioerror_unsupported("cannot borrow stdin with pending UTF-8 bytes");
        return 0;
      }
      pending->len = 0;
    }
  }

  request->stdio_flags[index] = UV_INHERIT_FD;
  request->stdio_fds[index] = handle->file;
  request->stdio_results[index] = bsts_option_none();
  return 1;
}

static int bsts_core_decode_stdio_config(
    BValue stdio_config,
    BSTS_Core_Spawn_Request *request,
    BValue *error)
{
  for (int i = 0; i < 3; i++)
  {
    BValue stdio_value = get_struct_index(stdio_config, i);
    request->stdio_results[i] = bsts_option_none();
    switch (get_variant_tagless(stdio_value, 3))
    {
    case 0: // Inherit
      request->stdio_flags[i] = UV_INHERIT_FD;
      request->stdio_fds[i] = (uv_file)i;
      break;
    case 1: // Pipe
      if (!bsts_core_spawn_pipe_for_stdio(request, i))
      {
        *error = bsts_ioerror_from_errno_default(errno, "creating process stdio pipe");
        return 0;
      }
      break;
    case 2: // Null
      request->stdio_flags[i] = UV_IGNORE;
      break;
    case 3: // UseHandle
      if (!bsts_core_spawn_use_handle_for_stdio(request, i, stdio_value, error))
      {
        return 0;
      }
      break;
    default:
      *error = bsts_ioerror_invalid_argument("spawn stdio config has invalid Stdio tag");
      return 0;
    }
  }
  return 1;
}

// Same ownership and error contract as bsts_copy_os_arg. Reject empty
// paths too, and use only the bytes inside the slice.
static char *bsts_path_to_cstr(BValue path)
{
  BSTS_Bytes bytes = bsts_bytes_view(&path);
  if (bytes.len == 0)
  {
    errno = EINVAL;
    return NULL;
  }
  return bsts_copy_os_arg(bytes.data, bytes.len);
}

static BValue bsts_path_from_cstr(const char *path)
{
  size_t len = strlen(path);
  // These paths came from a successful OS call and fit in a Bytes value.
  uint8_t *data = GC_malloc_atomic(BSTS_BUFFER_BYTES(len));
  if (!data)
  {
    abort();
  }
  memcpy(data, path, len);
  return bsts_bytes_wrap(data, len);
}

static int bsts_read_chunk_size(BValue value, int *out)
{
  BValue zero = bsts_integer_from_int(0);
  if (bsts_integer_cmp(value, zero) <= 0)
  {
    return 0;
  }
  // A short read is legal. Do not allocate gigabytes for a large hint.
  const int max_chunk = 65536;
  if (bsts_integer_cmp(value, bsts_integer_from_int(max_chunk)) > 0)
  {
    *out = max_chunk;
  }
  else
  {
    *out = (int)bsts_integer_to_int32(value);
  }
  return 1;
}

static int bsts_option_int(BValue option, _Bool *is_some, BValue *out_value)
{
  ENUM_TAG tag = get_variant_tagless(option, 1);
  if (tag == 0)
  {
    *is_some = 0;
    *out_value = bsts_integer_from_int(0);
    return 1;
  }
  if (tag == 1)
  {
    *is_some = 1;
    *out_value = bsts_option_get(option);
    return 1;
  }
  return 0;
}

static int bsts_option_path(BValue option, _Bool *is_some, char **out_path)
{
  ENUM_TAG tag = get_variant_tagless(option, 1);
  if (tag == 0)
  {
    *is_some = 0;
    *out_path = NULL;
    return 1;
  }
  if (tag == 1)
  {
    BValue path_value = bsts_option_get(option);
    // bsts_path_to_cstr allocates with malloc; caller owns *out_path and must free it.
    char *path = bsts_path_to_cstr(path_value);
    if (!path)
    {
      return 0;
    }
    *is_some = 1;
    *out_path = path;
    return 1;
  }
  return 0;
}

static int bsts_temp_name_part_valid(const char *part)
{
  if (!part)
  {
    return 0;
  }

  const unsigned char *p = (const unsigned char *)part;
  while (*p != '\0')
  {
    if ((*p < 32U) || (*p == (unsigned char)'/') || (*p == (unsigned char)'\\'))
    {
      return 0;
    }
    p++;
  }
  return 1;
}

static char *bsts_normalize_temp_prefix(const char *prefix)
{
  const char *source = prefix;
  if (!source || source[0] == '\0')
  {
    source = "tmp";
  }

  size_t src_len = strlen(source);
  size_t out_len = (src_len >= 3U) ? src_len : 3U;
  // Returned buffer is malloc-owned by caller; freed in create_temp_file/create_temp_dir paths.
  char *out = (char *)malloc(out_len + 1U);
  if (!out)
  {
#ifdef ENOMEM
    errno = ENOMEM;
#else
    errno = 0;
#endif
    return NULL;
  }

  memcpy(out, source, src_len);
  for (size_t i = src_len; i < out_len; i++)
  {
    out[i] = '_';
  }
  out[out_len] = '\0';
  return out;
}

static const char *bsts_nonempty_env(const char *name)
{
  const char *value = getenv(name);
  if (value && value[0] != '\0')
  {
    return value;
  }
  return NULL;
}

static const char *bsts_default_tmp_dir(void)
{
  const char *env_tmp = bsts_nonempty_env("TMPDIR");
  if (!env_tmp)
  {
    env_tmp = bsts_nonempty_env("TMP");
  }
  if (!env_tmp)
  {
    env_tmp = bsts_nonempty_env("TEMP");
  }
  if (env_tmp)
  {
    return env_tmp;
  }
#ifdef P_tmpdir
  return P_tmpdir;
#else
  return "/tmp";
#endif
}

static char *bsts_make_temp_template(
    const char *dir,
    const char *prefix,
    const char *suffix)
{
  const char *base_dir = dir;
  if (!base_dir)
  {
    base_dir = bsts_default_tmp_dir();
  }

  size_t dir_len = strlen(base_dir);
  size_t prefix_len = strlen(prefix);
  size_t suffix_len = strlen(suffix);
  int needs_sep = (dir_len > 0U && base_dir[dir_len - 1U] != '/');
  size_t total_len = dir_len + (size_t)(needs_sep ? 1 : 0) + prefix_len + 6U + suffix_len;
  // Returned buffer is malloc-owned by caller; freed after mkstemp/mkstemps/mkdtemp.
  char *template = (char *)malloc(total_len + 1U);
  if (!template)
  {
#ifdef ENOMEM
    errno = ENOMEM;
#else
    errno = 0;
#endif
    return NULL;
  }

  size_t offset = 0U;
  if (dir_len > 0U)
  {
    memcpy(template + offset, base_dir, dir_len);
    offset += dir_len;
  }
  if (needs_sep)
  {
    template[offset++] = '/';
  }
  if (prefix_len > 0U)
  {
    memcpy(template + offset, prefix, prefix_len);
    offset += prefix_len;
  }
  memcpy(template + offset, "XXXXXX", 6U);
  offset += 6U;
  if (suffix_len > 0U)
  {
    memcpy(template + offset, suffix, suffix_len);
    offset += suffix_len;
  }
  template[offset] = '\0';
  return template;
}

// POSIX names can contain arbitrary bytes. On Windows restrict the
// current path representation to Unicode, including the default temp dir.
static int bsts_os_path_supported(const char *path)
{
#ifdef _WIN32
  return bsts_utf8_is_valid(path, strlen(path));
#else
  (void)path;
  return 1;
#endif
}

static int bsts_join_path(char **out_path, const char *base, const char *name)
{
  size_t base_len = strlen(base);
  size_t name_len = strlen(name);
  int need_sep = (base_len > 0 && base[base_len - 1] != '/');
  size_t total = base_len + (size_t)(need_sep ? 1 : 0) + name_len;
  if (total > INT_MAX)
  {
    errno = ENAMETOOLONG;
    return 0;
  }
  // The caller frees the joined path.
  char *joined = (char *)malloc(total + 1);
  if (!joined)
  {
#ifdef ENOMEM
    errno = ENOMEM;
#else
    errno = 0;
#endif
    return 0;
  }

  memcpy(joined, base, base_len);
  size_t offset = base_len;
  if (need_sep)
  {
    joined[offset++] = '/';
  }
  memcpy(joined + offset, name, name_len);
  joined[total] = '\0';
  *out_path = joined;
  return 1;
}

static void bsts_contextf(char *out, size_t out_size, const char *fmt, ...)
{
  if (out_size == 0U)
  {
    return;
  }
  va_list args;
  va_start(args, fmt);
  int written = vsnprintf(out, out_size, fmt, args);
  va_end(args);
  if (written < 0)
  {
    out[0] = '\0';
  }
}

static int bsts_cmp_cstr(const void *left, const void *right)
{
  const char *l = *(const char *const *)left;
  const char *r = *(const char *const *)right;
  return strcmp(l, r);
}

static int bsts_posix_mode_arg(BValue value, int *out)
{
  BValue zero = bsts_integer_from_int(0);
  if (bsts_integer_cmp(value, zero) < 0)
  {
    return 0;
  }

  BValue max_mode = bsts_integer_from_int(BSTS_POSIX_MODE_MASK);
  if (bsts_integer_cmp(value, max_mode) > 0)
  {
    return 0;
  }

  *out = (int)bsts_integer_to_int32(value);
  return 1;
}

typedef enum
{
  BSTS_READ_UTF8,
  BSTS_READ_BYTES,
  BSTS_WRITE_UTF8,
  BSTS_WRITE_BYTES,
  BSTS_READ_ALL_BYTES,
  BSTS_COPY_BYTES
} BSTS_Core_Transfer_Kind;

typedef struct
{
  uv_poll_t poll;
  BSTS_Core_Transfer *transfer;
  int fd;
  ssize_t result;
} BSTS_Core_Ready;

struct BSTS_Core_Transfer
{
  BValue args;
  BSTS_Core_Transfer_Kind kind;
  BSTS_Prog_Suspended *suspended;
  BSTS_Core_Handle *src;
  BSTS_Core_Handle *dst;
  BSTS_Core_IO_Kind src_kind;
  BSTS_Core_IO_Kind dst_kind;
  BSTS_Core_Ready *ready;
  BValue error;
  BValue total;
  BValue limit;
  uint8_t *buffer;
  uint8_t *acc;
  size_t used;
  size_t capacity;
  size_t max_chunk;
  size_t length;
  size_t cursor;
  _Bool bounded;
  _Bool writing;
  _Bool withdrawn;
  // Set once the transfer has asked a stream without waiting for it.
  _Bool asked;
  // The error only confirms the withdrawal. A failure of the operation
  // itself is never marked, so it still reaches the program.
  _Bool interrupted;
};

static const char *bsts_core_transfer_context(const BSTS_Core_Transfer *t)
{
  if (t->kind == BSTS_READ_UTF8)
    return "reading utf8";
  if (t->kind == BSTS_WRITE_UTF8)
    return "writing utf8";
  return t->writing ? "writing bytes" : "reading bytes";
}

static void bsts_core_transfer_finish(BSTS_Core_Transfer *t, BValue value)
{
  if (t->src != NULL && t->src->state->reader == t)
    t->src->state->reader = NULL;
  if (t->dst != NULL && t->dst->state->writer == t)
    t->dst->state->writer = NULL;
  bsts_Bosatsu_Prog_suspended_on_cancel(t->suspended, NULL);
  if (t->interrupted)
  {
    bsts_Bosatsu_Prog_suspended_interrupted(t->suspended, t->error);
  }
  else if (t->error)
  {
    bsts_Bosatsu_Prog_suspended_error(t->suspended, t->error);
  }
  else
  {
    bsts_Bosatsu_Prog_suspended_success(t->suspended, value);
  }
  bsts_core_maybe_close(t->src);
  if (t->dst != t->src)
    bsts_core_maybe_close(t->dst);
}

static void bsts_core_transfer_abort(BSTS_Core_Transfer *t, BValue error)
{
  if (t->kind == BSTS_READ_UTF8)
  {
    BSTS_Core_Utf8_Pending *pending = bsts_core_utf8_pending(t->src);
    bsts_core_utf8_pending_set(pending, (const char *)t->buffer, t->used);
  }
  t->error = error;
  bsts_core_transfer_finish(t, bsts_unit_value());
}

static void bsts_core_transfer_step(BSTS_Core_Transfer *t);

static BValue bsts_core_transfer_bytes(uint8_t *data, size_t size, size_t capacity)
{
  if (size == 0)
    return bsts_bytes_empty();
  // A small short read should not keep its entire request buffer alive. One
  // that fits an immediate is copied out of the buffer by bsts_bytes_wrap.
  if (size > BSTS_TINY_BYTES_MAX_LEN && size < capacity / 2)
  {
    data = GC_realloc(data, BSTS_BUFFER_BYTES(size));
    if (data == NULL)
      abort();
  }
  return bsts_bytes_wrap(data, size);
}

static void bsts_core_transfer_result(BSTS_Core_Transfer *t, ssize_t count)
{
  if (count < 0)
  {
    bsts_core_transfer_abort(t, bsts_ioerror_from_uv((int)count, bsts_core_transfer_context(t)));
    return;
  }
  if (t->writing)
  {
    if (count == 0)
    {
      bsts_core_transfer_abort(t, bsts_ioerror_from_uv(UV_EIO, bsts_core_transfer_context(t)));
      return;
    }
    t->cursor += (size_t)count;
    if (t->cursor == t->length)
    {
      if (t->kind != BSTS_COPY_BYTES)
      {
        bsts_core_transfer_finish(t, bsts_unit_value());
        return;
      }
      t->total = bsts_integer_add(t->total, bsts_integer_from_int((int)t->length));
      t->writing = 0;
    }
    bsts_core_transfer_step(t);
    return;
  }

  if (t->kind == BSTS_READ_UTF8)
  {
    if (count == 0)
    {
      if (t->used != 0)
        t->error = bsts_ioerror_invalid_utf8("decoding bytes from handle: input ends inside a code point");
      bsts_core_transfer_finish(t, bsts_option_none());
      return;
    }
    t->used += (size_t)count;
    size_t complete = 0;
    if (!bsts_utf8_is_valid_prefix((const char *)t->buffer, t->used, &complete))
    {
      t->error = bsts_ioerror_invalid_utf8("decoding bytes from handle");
      bsts_core_transfer_finish(t, bsts_unit_value());
    }
    else if (complete != 0)
    {
      bsts_core_utf8_pending_set(bsts_core_utf8_pending(t->src),
          (const char *)t->buffer + complete, t->used - complete);
      BValue text = bsts_string_from_utf8_bytes_copy(complete, (const char *)t->buffer);
      bsts_core_transfer_finish(t, bsts_option_some(text));
    }
    else
    {
      bsts_core_transfer_step(t);
    }
    return;
  }

  if (t->kind == BSTS_READ_BYTES)
  {
    BValue result = count == 0
        ? bsts_option_none()
        : bsts_option_some(bsts_core_transfer_bytes(t->buffer, (size_t)count, t->max_chunk));
    bsts_core_transfer_finish(t, result);
    return;
  }
  if (count == 0)
  {
    BValue result = t->kind == BSTS_COPY_BYTES ? t->total
        : bsts_core_transfer_bytes(t->acc, t->used, t->capacity);
    bsts_core_transfer_finish(t, result);
    return;
  }
  if (t->kind == BSTS_COPY_BYTES)
  {
    t->length = (size_t)count;
    t->cursor = 0;
    t->writing = 1;
    bsts_core_transfer_step(t);
    return;
  }

  if ((size_t)count > (size_t)INT_MAX - t->used)
  {
    bsts_core_transfer_abort(t, bsts_ioerror_invalid_argument("read_all_bytes result too large"));
    return;
  }
  size_t needed = t->used + (size_t)count;
  if (needed > t->capacity)
  {
    size_t grown = t->capacity > INT_MAX / 2 ? INT_MAX : t->capacity * 2;
    t->capacity = needed > grown ? needed : grown;
    t->acc = t->acc == NULL ? GC_malloc_atomic(BSTS_BUFFER_BYTES(t->capacity)) : GC_realloc(t->acc, BSTS_BUFFER_BYTES(t->capacity));
    if (t->acc == NULL)
      abort();
  }
  memcpy(t->acc + t->used, t->buffer, (size_t)count);
  t->used = needed;
  bsts_core_transfer_step(t);
}

static ssize_t bsts_core_transfer_syscall(BSTS_Core_Transfer *t, int fd, size_t amount)
{
  ssize_t result;
  if (t->writing)
  {
    if (t->kind == BSTS_WRITE_UTF8)
    {
      BValue value = get_struct_index(t->args, 1);
      BSTS_String_View view = bsts_string_view_ref(&value);
      result = write(fd, view.bytes + t->cursor, amount);
      GC_reachable_here(value);
    }
    else if (t->kind == BSTS_WRITE_BYTES)
    {
      // Like the String above, a short Bytes is an immediate whose bytes
      // are in the word itself, so the view is taken from a copy of the
      // word each time and not kept in the transfer.
      BValue value = get_struct_index(t->args, 1);
      BSTS_Bytes bytes = bsts_bytes_view(&value);
      result = write(fd, bytes.data + t->cursor, amount);
      GC_reachable_here(value);
    }
    else
    {
      // A copy writes what it just read into its own buffer.
      result = write(fd, t->buffer + t->cursor, amount);
    }
  }
  else
  {
    size_t offset = t->kind == BSTS_READ_UTF8 ? t->used : 0;
    result = read(fd, t->buffer + offset, amount);
  }
  return result < 0 ? uv_translate_sys_error(errno) : result;
}

// One read or write on a stream that cannot wait, of at most a turn's bytes.
// With O_NONBLOCK set the kernel moves what it can at once, or answers
// UV_EAGAIN when the stream is not ready. dup shares the file status flags,
// and so does a process that inherited the descriptor, so the caller's flags
// are back before this returns: before another request can run or a child
// can borrow the descriptor.
static ssize_t bsts_core_stream_syscall(BSTS_Core_Transfer *t, int fd)
{
  int flags = fcntl(fd, F_GETFL);
  _Bool blocking = flags >= 0 && (flags & O_NONBLOCK) == 0;
  if (flags < 0 || (blocking && fcntl(fd, F_SETFL, flags | O_NONBLOCK) < 0))
    return uv_translate_sys_error(errno);
  size_t amount = t->length - t->cursor;
  ssize_t result = bsts_core_transfer_syscall(t, fd,
      amount < BSTS_STREAM_TURN_BYTES ? amount : BSTS_STREAM_TURN_BYTES);
  if (blocking && fcntl(fd, F_SETFL, flags) < 0)
    return uv_translate_sys_error(errno);
  return result;
}

static BValue bsts_core_transfer_work(BValue arg)
{
  BSTS_Core_Transfer *t = BSTS_PTR(BSTS_Core_Transfer, arg);
  BSTS_Core_Handle *h = t->writing ? t->dst : t->src;
  ssize_t result = t->writing && t->cursor == 0 && bsts_core_rewind_pending(h) < 0
      ? uv_translate_sys_error(errno)
      : bsts_core_transfer_syscall(t, h->file, bsts_core_uv_io_chunk_size(t->length - t->cursor));
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int((int)result));
}

static void bsts_core_transfer_work_done(BSTS_Prog_Suspended *suspended, BValue result)
{
  BSTS_Core_Transfer *t = BSTS_PTR(BSTS_Core_Transfer, bsts_Bosatsu_Prog_suspended_request(suspended));
  if (get_variant(result) != 0)
  {
    bsts_core_transfer_abort(t, get_enum_index(result, 0));
  }
  else
  {
    bsts_core_transfer_result(t, bsts_integer_to_int32(get_enum_index(result, 0)));
  }
}

static void bsts_core_ready_closed(uv_handle_t *handle)
{
  BSTS_Core_Ready *ready = handle->data;
  BSTS_Core_Transfer *t = ready->transfer;
  bsts_core_close_fd_if_open(&ready->fd);
  t->ready = NULL;
  if (t->error)
  {
    bsts_core_transfer_abort(t, t->error);
  }
  else
  {
    if (t->withdrawn && ready->result == UV_EINTR)
    {
      // The watcher stopped only because the cancel hook asked it to.
      t->interrupted = 1;
    }
    bsts_core_transfer_result(t, ready->result);
  }
}

static void bsts_core_ready_stop(BSTS_Core_Ready *ready, ssize_t result)
{
  ready->result = result;
  uv_close((uv_handle_t *)&ready->poll, bsts_core_ready_closed);
}

static void bsts_core_transfer_cancel(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Transfer *t = BSTS_PTR(BSTS_Core_Transfer, bsts_Bosatsu_Prog_suspended_request(suspended));
  // A syscall may have accepted a prefix and be closing its watcher. Let
  // that result settle, then stop before submitting another chunk.
  t->withdrawn = 1;
  if (t->ready != NULL && !uv_is_closing((uv_handle_t *)&t->ready->poll))
  {
    bsts_core_ready_stop(t->ready, UV_EINTR);
  }
}

static _Bool bsts_core_transfer_uses(BSTS_Core_Transfer *t, BSTS_Core_Handle *handle)
{
  return t != NULL && (t->src == handle || t->dst == handle);
}

static void bsts_core_transfer_close(BSTS_Core_Transfer *t, BSTS_Core_Handle *handle)
{
  if (bsts_core_transfer_uses(t, handle))
  {
    if (t->ready != NULL && uv_is_closing((uv_handle_t *)&t->ready->poll) && t->ready->result < 0)
      return;
    t->error = bsts_ioerror_bad_fd("closing handle with pending IO");
    if (t->ready != NULL && !uv_is_closing((uv_handle_t *)&t->ready->poll))
      bsts_core_ready_stop(t->ready, UV_EBADF);
  }
}

static void bsts_core_ready_poll(uv_poll_t *poll, int status, int events)
{
  (void)events;
  BSTS_Core_Ready *ready = poll->data;
  BSTS_Core_Transfer *t = ready->transfer;
  // libuv reports POLLERR as UV_EBADF even for an open pipe whose
  // readers have gone away. Probe the owned descriptor nonblocking
  // so the syscall can report EPIPE or the socket's specific error.
  if (status < 0 && status != UV_EBADF)
  {
    bsts_core_ready_stop(ready, status);
    return;
  }

  ssize_t result = bsts_core_stream_syscall(t, ready->fd);
  if (result == UV_EAGAIN || result == UV_EINTR)
  {
    // libuv already stopped the watcher when reporting POLLERR.
    if (status < 0)
      bsts_core_ready_stop(ready, status);
  }
  else
  {
    bsts_core_ready_stop(ready, result);
  }
}

static void bsts_core_transfer_poll(BSTS_Core_Transfer *t, BSTS_Core_Handle *h)
{
  BSTS_Core_Ready *ready = GC_malloc(sizeof(*ready));
  if (ready == NULL)
    abort();
  ready->transfer = t;
  ready->fd = fcntl(h->file, F_DUPFD_CLOEXEC, 3);
  if (ready->fd < 0)
  {
    bsts_core_transfer_abort(t, bsts_ioerror_from_errno_default(errno, "duplicating stream descriptor"));
    return;
  }

  int flags = fcntl(ready->fd, F_GETFL);
  int status = flags < 0 ? uv_translate_sys_error(errno)
      : uv_poll_init(bsts_Bosatsu_Prog_suspended_loop(t->suspended), &ready->poll, ready->fd);
  if (status < 0)
  {
    bsts_core_close_fd_if_open(&ready->fd);
    bsts_core_transfer_abort(t, bsts_ioerror_from_uv(status, "watching stream readiness"));
    return;
  }
  ready->poll.data = ready;
  t->ready = ready;
  // libuv makes the descriptor nonblocking when it initializes the watcher.
  status = fcntl(ready->fd, F_SETFL, flags) < 0 ? uv_translate_sys_error(errno)
      : uv_poll_start(&ready->poll, t->writing ? UV_WRITABLE : UV_READABLE, bsts_core_ready_poll);
  if (status < 0)
  {
    bsts_core_ready_stop(ready, status);
  }
}

static void bsts_core_transfer_step(BSTS_Core_Transfer *t)
{
  if (t->error)
  {
    bsts_core_transfer_abort(t, t->error);
    return;
  }
  if (t->withdrawn)
  {
    t->interrupted = 1;
    bsts_core_transfer_abort(t, bsts_ioerror_from_uv(UV_EINTR, bsts_core_transfer_context(t)));
    return;
  }
  if (!t->writing)
  {
    t->length = t->max_chunk;
    t->cursor = 0;
    if (t->bounded)
    {
      BValue remaining = bsts_integer_add(t->limit, bsts_integer_negate(t->total));
      if (bsts_integer_cmp(remaining, bsts_integer_from_int(0)) == 0)
      {
        bsts_core_transfer_finish(t, t->total);
        return;
      }
      if (bsts_integer_cmp(remaining, bsts_integer_from_int((int)t->max_chunk)) < 0)
        t->length = (size_t)bsts_integer_to_int32(remaining);
    }

    BSTS_Core_Utf8_Pending *pending = bsts_core_utf8_pending(t->src);
    if (t->kind != BSTS_READ_UTF8 && pending->len != 0)
    {
      size_t take = pending->len < t->length ? pending->len : t->length;
      memcpy(t->buffer, pending->bytes, take);
      memmove(pending->bytes, pending->bytes + take, pending->len - take);
      pending->len -= (unsigned char)take;
      bsts_core_transfer_result(t, (ssize_t)take);
      return;
    }
  }
  BSTS_Core_Handle *h = t->writing ? t->dst : t->src;
  if (h->io_kind == BSTS_IO_STREAM)
  {
    // Ask the stream once before waiting for it. A pipe or terminal with
    // room takes the write, and one with bytes waiting gives them, inside
    // the turn that asked: no watcher, and no trip through the event loop.
    // Only the kernel knows whether a stream is ready, and a nonblocking
    // call is how it says so without making the loop thread wait. A
    // transfer asks once, so a copy between two ready streams still hands
    // the loop its turns, and a result here cannot start another ask
    // beneath it.
    if (!t->asked)
    {
      t->asked = 1;
      ssize_t result = bsts_core_stream_syscall(t, h->file);
      if (result != UV_EAGAIN && result != UV_EINTR)
      {
        bsts_core_transfer_result(t, result);
        return;
      }
    }
    bsts_core_transfer_poll(t, h);
    return;
  }
  int status = bsts_Bosatsu_Prog_suspended_submit_io(
      t->suspended, bsts_core_transfer_work, bsts_core_io_worker_error, bsts_core_transfer_work_done);
  if (status < 0)
    bsts_core_transfer_abort(t, bsts_core_io_worker_error(status));
}

static int bsts_core_transfer_classify(BSTS_Core_Handle *h, BSTS_Core_IO_Kind *kind)
{
  if (h == NULL)
    return 0;
  *kind = h->io_kind;
  if (*kind != BSTS_IO_UNCLASSIFIED)
    return 0;
  struct stat st;
  if (fstat(h->file, &st) < 0)
    return uv_translate_sys_error(errno);
  *kind = S_ISFIFO(st.st_mode) || S_ISSOCK(st.st_mode) || isatty(h->file)
      ? BSTS_IO_STREAM : BSTS_IO_FILE;
  return 0;
}

static BValue bsts_core_transfer_setup(BValue arg)
{
  BSTS_Core_Transfer *t = BSTS_PTR(BSTS_Core_Transfer, arg);
  int status = bsts_core_transfer_classify(t->src, &t->src_kind);
  if (status == 0)
    status = bsts_core_transfer_classify(t->dst, &t->dst_kind);
  return status < 0
      ? bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_from_uv(status, "preparing handle IO"))
      : bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static void bsts_core_transfer_setup_done(BSTS_Prog_Suspended *suspended, BValue result)
{
  BSTS_Core_Transfer *t = BSTS_PTR(BSTS_Core_Transfer, bsts_Bosatsu_Prog_suspended_request(suspended));
  if (get_variant(result) != 0)
  {
    t->error = get_enum_index(result, 0);
    bsts_core_transfer_finish(t, bsts_unit_value());
    return;
  }
  if (t->src != NULL && t->src_kind != BSTS_IO_UNCLASSIFIED)
    t->src->io_kind = t->src->state->io_kind = t->src_kind;
  if (t->dst != NULL && t->dst_kind != BSTS_IO_UNCLASSIFIED)
    t->dst->io_kind = t->dst->state->io_kind = t->dst_kind;
  if (t->error || t->withdrawn)
  {
    if (!t->error)
    {
      t->interrupted = 1;
      t->error = bsts_ioerror_from_uv(UV_EINTR, bsts_core_transfer_context(t));
    }
    bsts_core_transfer_finish(t, bsts_unit_value());
    return;
  }
  if (t->src != NULL)
  {
    if (t->src->io_kind == BSTS_IO_STREAM && t->max_chunk > BSTS_STREAM_TURN_BYTES)
      t->max_chunk = BSTS_STREAM_TURN_BYTES;
    t->buffer = GC_malloc_atomic(BSTS_BUFFER_BYTES(t->max_chunk + (t->kind == BSTS_READ_UTF8 ? BSTS_CORE_UTF8_PENDING_MAX : 0)));
    if (t->buffer == NULL)
      abort();
  }
  if (t->kind == BSTS_READ_UTF8)
  {
    BSTS_Core_Utf8_Pending *pending = bsts_core_utf8_pending(t->src);
    t->used = pending->len;
    memcpy(t->buffer, pending->bytes, t->used);
    pending->len = 0;
  }
  bsts_core_transfer_step(t);
}

static BValue bsts_core_transfer_check(BSTS_Prog_Suspended *suspended, BSTS_Core_Handle *h, _Bool reading)
{
  if (h == NULL)
    return (BValue)0;
  if (h->closed || h->close_waiters != NULL)
    return bsts_ioerror_bad_fd(reading ? "reading from closed handle" : "writing to closed handle");
  if (reading ? !h->readable : !h->writable)
    return bsts_ioerror_bad_fd(reading ? "reading from write-only handle" : "writing to read-only handle");
  bsts_core_bind_handle(suspended, h);
  BSTS_Core_Handle_State *state = h->state;
  if (state->borrowed || (reading ? state->reader != NULL : state->writer != NULL) ||
      (h->io_kind != BSTS_IO_STREAM && (state->reader || state->writer)))
    return bsts_core_busy_error();
  return (BValue)0;
}

static int bsts_core_transfer_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Transfer *t = BSTS_PTR(BSTS_Core_Transfer, bsts_Bosatsu_Prog_suspended_request(suspended));
  t->suspended = suspended;
  BValue first = get_struct_index(t->args, 0);
  t->writing = t->kind == BSTS_WRITE_UTF8 || t->kind == BSTS_WRITE_BYTES;
  t->src = t->writing ? NULL : bsts_core_unbox_handle(first);
  if (t->kind == BSTS_COPY_BYTES || t->writing)
    t->dst = bsts_core_unbox_handle(t->writing ? first : get_struct_index(t->args, 1));
  BValue error = bsts_core_transfer_check(suspended, t->src, 1);
  if (!error)
    error = bsts_core_transfer_check(suspended, t->dst, 0);
  if (error)
  {
    bsts_Bosatsu_Prog_suspended_error(suspended, error);
    return 0;
  }

  if (t->writing)
  {
    BValue value = get_struct_index(t->args, 1);
    if (t->kind == BSTS_WRITE_UTF8)
    {
      BSTS_String_View view = bsts_string_view_ref(&value);
      t->length = view.len;
    }
    else
    {
      t->length = bsts_bytes_view(&value).len;
    }
    if (t->length == 0)
    {
      bsts_Bosatsu_Prog_suspended_success(suspended, bsts_unit_value());
      return 0;
    }
  }
  else
  {
    int chunk = 0;
    if (!bsts_read_chunk_size(get_struct_index(t->args, t->kind == BSTS_COPY_BYTES ? 2 : 1), &chunk))
    {
      const char *contexts[] = {"read_utf8 max_chars must be > 0", "read_bytes max_bytes must be > 0",
          NULL, NULL, "read_all_bytes chunk_size must be > 0", "copy_bytes chunk_size must be > 0"};
      bsts_Bosatsu_Prog_suspended_error(suspended, bsts_ioerror_invalid_argument(contexts[t->kind]));
      return 0;
    }
    t->total = bsts_integer_from_int(0);
    if (t->kind == BSTS_COPY_BYTES)
    {
      if (!bsts_option_int(get_struct_index(t->args, 3), &t->bounded, &t->limit))
      {
        bsts_Bosatsu_Prog_suspended_error(suspended,
            bsts_ioerror_invalid_argument("copy_bytes max_total must be Option[Int]"));
        return 0;
      }
      if (t->bounded && bsts_integer_cmp(t->limit, t->total) <= 0)
      {
        if (bsts_integer_cmp(t->limit, t->total) == 0)
          bsts_Bosatsu_Prog_suspended_success(suspended, t->total);
        else
          bsts_Bosatsu_Prog_suspended_error(suspended,
              bsts_ioerror_invalid_argument("copy_bytes max_total must be >= 0"));
        return 0;
      }
    }
    t->max_chunk = (size_t)chunk;
  }

  if (t->src != NULL)
    t->src->state->reader = t;
  if (t->dst != NULL)
    t->dst->state->writer = t;
  bsts_Bosatsu_Prog_suspended_on_cancel(suspended, bsts_core_transfer_cancel);
  if ((t->src != NULL && t->src->io_kind == BSTS_IO_UNCLASSIFIED) ||
      (t->dst != NULL && t->dst->io_kind == BSTS_IO_UNCLASSIFIED))
  {
    int status = bsts_Bosatsu_Prog_suspended_submit_io(
        suspended, bsts_core_transfer_setup, bsts_core_io_worker_error, bsts_core_transfer_setup_done);
    if (status < 0)
    {
      t->error = bsts_core_io_worker_error(status);
      bsts_core_transfer_finish(t, bsts_unit_value());
    }
  }
  else
  {
    bsts_core_transfer_setup_done(suspended, bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value()));
  }
  return 0;
}

static BValue bsts_core_transfer_prepare(BValue args)
{
  BSTS_Core_Transfer *t = GC_malloc(sizeof(*t));
  if (t == NULL)
    abort();
  t->kind = get_variant(get_struct_index(args, 0));
  t->args = get_struct_index(args, 1);
  return bsts_Bosatsu_Prog_suspend(BSTS_VALUE_FROM_PTR(t), bsts_core_transfer_start);
}

static BValue bsts_core_transfer(BSTS_Core_Transfer_Kind kind, BValue args)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_transfer_prepare);
  return bsts_prog_effect(alloc_struct2(alloc_enum0(kind), args), &effect);
}

static BValue bsts_core_flush_effect(BValue handle_value)
{
  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("flushing closed handle"));
  }

  if (!handle->writable)
  {
    return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
  }

  if (!handle->close_on_close)
  {
    // Process-owned standard streams keep stdio buffering; libuv owns only runtime file descriptors.
    errno = 0;
    if (handle->stdio_file != NULL && fflush(handle->stdio_file) != 0)
    {
      return bsts_glob_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "flushing handle"));
    }
    return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
  }

  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_core_close_effect(BValue handle_value)
{
  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->close_on_close)
  {
    uv_fs_t req;
    int status = uv_fs_close(NULL, &req, handle->file, NULL);
    uv_fs_req_cleanup(&req);
    if (status < 0)
    {
      return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_from_uv(status, "closing handle"));
    }
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

// File and directory operations use the descriptor from the original open.
// AT_FDCWD is reserved for ordinary paths, never an emulation of *_at.
static BValue file_ok(BValue value)
{
  return bsts_glob_Bosatsu_l_Prog_l_pure(value);
}

static BValue file_error(int err, const char *context)
{
  BValue error = (err == ENOTSUP || err == ENOSYS)
      ? bsts_ioerror_unsupported(context)
      : bsts_ioerror_from_errno_default(err, context);
  return bsts_glob_Bosatsu_l_Prog_l_raise__error(error);
}

static BValue file_result(int rc, const char *context)
{
  return rc < 0 ? file_error(errno, context) : file_ok(bsts_unit_value());
}

static int dir_fd(BValue value)
{
  BSTS_Core_Handle *h = bsts_core_unbox_handle(value);
  if (h->closed || h->kind != BSTS_HANDLE_DIR)
  {
    errno = h->closed ? EBADF : ENOTDIR;
    return -1;
  }
  return h->file;
}

static int creation_bits(BValue mode, int directory)
{
  switch (get_variant_tagless(mode, 2))
  {
  case 0: return directory ? 0700 : 0600;
  case 1: return directory ? 0777 : 0666;
  case 2:
  {
    int bits;
    if (bsts_posix_mode_arg(get_tagless_index(mode, 0), &bits) && bits <= 0777)
      return bits;
    errno = ENOTSUP;
    return -1;
  }
  default: errno = EINVAL; return -1;
  }
}

static char *entry_path(BValue path)
{
  char *str = bsts_path_to_cstr(path);
  if (str)
  {
    size_t len = strlen(str);
    size_t root = strspn(str, "/");
    while (len > root && str[len - 1] == '/')
      str[--len] = 0;
  }
  return str;
}

// follow resolves a final symlink by ordinary lookup, for trusted paths.
static BValue open_entry(int parent, BValue name, BValue mode, int directory, int follow)
{
  if (parent == -1) return file_error(errno, "open_at");
  int flags = O_CLOEXEC | (follow ? 0 : O_NOFOLLOW), readable = 0, writable = 0, bits = 0;
  if (directory) flags |= O_RDONLY | O_DIRECTORY;
  else
  {
    switch (get_variant(mode))
    {
    case 0: flags |= O_RDONLY; readable = 1; break;
    case 1: flags |= O_WRONLY; writable = 1; break;
    case 2: flags |= O_RDWR; readable = writable = 1; break;
    case 3: flags |= O_WRONLY | O_APPEND; writable = 1; break;
    case 4:
    case 5:
      bits = creation_bits(get_enum_index(mode, 0), 0);
      if (bits < 0) return file_error(errno, "file permissions");
      flags |= O_WRONLY | O_CREAT | (get_variant(mode) == 4 ? O_APPEND : O_EXCL);
      writable = 1;
      break;
    default: return file_error(EINVAL, "open mode");
    }
  }
  char *path = directory ? entry_path(name) : bsts_path_to_cstr(name);
  if (!path) return file_error(errno, "open path");
  int fd = openat(parent, path, flags, (mode_t)bits);
  int err = errno;
  free(path);
  if (fd < 0) return file_error(err, directory ? "open_dir" : (follow ? "open_file_follow" : "open_file"));
  return file_ok(bsts_core_make_handle(directory ? BSTS_HANDLE_DIR : BSTS_HANDLE_FILE,
      fd, NULL, readable, writable, 1));
}

static BValue bsts_core_open_file_effect(BValue pair)
{
  return open_entry(AT_FDCWD, get_struct_index(pair, 0), get_struct_index(pair, 1), 0, 0);
}

static BValue bsts_core_open_file_follow_effect(BValue pair)
{
  return open_entry(AT_FDCWD, get_struct_index(pair, 0), get_struct_index(pair, 1), 0, 1);
}

static BValue bsts_core_open_at_effect(BValue args)
{
  return open_entry(dir_fd(get_struct_index(args, 0)), get_struct_index(args, 1), get_struct_index(args, 2), 0, 0);
}

static BValue bsts_core_open_dir_effect(BValue path)
{
  return open_entry(AT_FDCWD, path, 0, 1, 0);
}

static BValue bsts_core_open_dir_at_effect(BValue pair)
{
  return open_entry(dir_fd(get_struct_index(pair, 0)), get_struct_index(pair, 1), 0, 1, 0);
}

// The runtime test can hold a draw in flight until another fiber's
// timer fires, without depending on the speed of the host generator.
void (*bsts_core_test_random_started)(void) = NULL;

static BValue bsts_core_random_bytes_work(BValue count)
{
  int len = bsts_integer_to_int32(count);
  if (len == 0) return file_ok(bsts_bytes_empty());

  // Run synchronously on our IO worker, never on libuv's thread pool.
  uint8_t *data = bsts_bytes_alloc_data((size_t)len);
  if (bsts_core_test_random_started != NULL)
    bsts_core_test_random_started();
  int rc = uv_random(NULL, NULL, data, (size_t)len, 0, NULL);
  if (rc < 0) return file_error(-rc, "random_bytes");
  return file_ok(bsts_bytes_wrap(data, (size_t)len));
}

static BValue bsts_core_random_bytes_effect(BValue count)
{
  if (bsts_integer_cmp(count, bsts_integer_from_int(0)) < 0 ||
      bsts_integer_cmp(count, bsts_integer_from_int(INT32_MAX)) > 0)
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_invalid_argument("random_bytes count"));
  return bsts_core_io_effect(count, bsts_core_random_bytes_work);
}

static BValue bsts_core_list_dir_at_effect(BValue parent)
{
  int fd = dir_fd(parent);
  if (fd < 0) return file_error(errno, "list_dir_at");
  // A dup would share the directory offset across multiple listings.
  int scan = openat(fd, ".", O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  if (scan < 0) return file_error(errno, "opening directory stream");
  DIR *dir = fdopendir(scan);
  if (!dir)
  {
    int err = errno;
    close(scan);
    return file_error(err, "opening directory stream");
  }
  char **names = NULL;
  size_t count = 0, capacity = 0;
  int err = 0;
  for (;;)
  {
    errno = 0;
    struct dirent *entry = readdir(dir);
    if (!entry) { err = errno; break; }
    const char *name = entry->d_name;
    if (!strcmp(name, ".") || !strcmp(name, "..")) continue;
    if (count == capacity)
    {
      if (capacity > SIZE_MAX / sizeof(char *) / 2) { err = ENOMEM; break; }
      capacity = capacity ? capacity * 2 : 16;
      char **next = realloc(names, capacity * sizeof(char *));
      if (!next) { err = ENOMEM; break; }
      names = next;
    }
    names[count] = strdup(name);
    if (!names[count]) { err = ENOMEM; break; }
    count++;
  }
  if (closedir(dir) != 0 && !err) err = errno;
  if (!err && count > 1) qsort(names, count, sizeof(char *), bsts_cmp_cstr);
  BValue result = bsts_list_empty();
  while (count)
  {
    char *name = names[--count];
    if (!err) result = bsts_list_cons(bsts_path_from_cstr(name), result);
    free(name);
  }
  free(names);
  return err ? file_error(err, "list_dir_at") : file_ok(result);
}

static BValue bsts_core_create_temp_file_effect(BValue args3)
{
  BValue dir_option = get_struct_index(args3, 0);
  BValue prefix_value = get_struct_index(args3, 1);
  BValue suffix_value = get_struct_index(args3, 2);
  ENUM_TAG dir_tag = get_variant_tagless(dir_option, 1);
  const char *dir_tag_context = "<invalid dir option>";
  if (dir_tag == 0)
  {
    dir_tag_context = "<default-temp-dir>";
  }
  else if (dir_tag == 1)
  {
    dir_tag_context = "<provided-dir>";
  }

  char context[768];
  char *prefix_raw = bsts_string_to_cstr(prefix_value);
  if (!prefix_raw)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=<invalid String>, suffix=<unknown>): decoding prefix failed",
        dir_tag_context);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  char *suffix_raw = bsts_string_to_cstr(suffix_value);
  if (!suffix_raw)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=%s, suffix=<invalid String>): decoding suffix failed",
        dir_tag_context,
        prefix_raw);
    free(prefix_raw);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  if (!bsts_temp_name_part_valid(prefix_raw))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=%s, suffix=%s): invalid temp file prefix",
        dir_tag_context,
        prefix_raw,
        suffix_raw);
    free(prefix_raw);
    free(suffix_raw);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument(context));
  }
  if (!bsts_temp_name_part_valid(suffix_raw))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=%s, suffix=%s): invalid temp file suffix",
        dir_tag_context,
        prefix_raw,
        suffix_raw);
    free(prefix_raw);
    free(suffix_raw);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument(context));
  }

  _Bool has_dir = 0;
  char *dir_path = NULL;
  if (!bsts_option_path(dir_option, &has_dir, &dir_path))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=<invalid Path option>, prefix=%s, suffix=%s): invalid temp file dir",
        prefix_raw,
        suffix_raw);
    free(prefix_raw);
    free(suffix_raw);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument(context));
  }
  const char *dir_for_context = has_dir ? dir_path : bsts_default_tmp_dir();

  char *prefix_norm = bsts_normalize_temp_prefix(prefix_raw);
  if (!prefix_norm)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=%s, suffix=%s): normalize temp prefix failed",
        dir_for_context,
        prefix_raw,
        suffix_raw);
    free(prefix_raw);
    free(suffix_raw);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  char *template_path = bsts_make_temp_template(
      has_dir ? dir_path : NULL,
      prefix_norm,
      suffix_raw);
  if (!template_path)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=%s, suffix=%s): build temp template failed",
        dir_for_context,
        prefix_raw,
        suffix_raw);
    free(prefix_raw);
    free(suffix_raw);
    free(prefix_norm);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  if (!bsts_os_path_supported(template_path))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=%s, suffix=%s): temp path template=%s is not UTF-8",
        dir_for_context,
        prefix_raw,
        suffix_raw,
        template_path);
    free(prefix_raw);
    free(suffix_raw);
    free(prefix_norm);
    free(template_path);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_utf8(context));
  }

  errno = 0;
  int fd = -1;
  if (suffix_raw[0] == '\0')
  {
    fd = mkstemp(template_path);
  }
  else
  {
#if defined(__APPLE__) || defined(__linux__)
    fd = mkstemps(template_path, (int)strlen(suffix_raw));
#else
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=%s, suffix=%s): suffix support requires mkstemps",
        dir_for_context,
        prefix_raw,
        suffix_raw);
    free(prefix_raw);
    free(suffix_raw);
    free(prefix_norm);
    free(template_path);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_unsupported(context));
#endif
  }

  if (fd >= 0 && fcntl(fd, F_SETFD, FD_CLOEXEC) < 0)
  {
    int saved = errno;
    close(fd);
    unlink(template_path);
    fd = -1;
    errno = saved;
  }
  if (fd < 0)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=%s, prefix=%s, suffix=%s): creating temp file from template=%s failed",
        dir_for_context,
        prefix_raw,
        suffix_raw,
        template_path);
    BValue err = bsts_ioerror_from_errno_default(errno, context);
    free(prefix_raw);
    free(suffix_raw);
    free(prefix_norm);
    free(template_path);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(err);
  }

  BValue path_out = bsts_path_from_cstr(template_path);
  BValue handle_out = bsts_core_make_handle(BSTS_HANDLE_FILE, (uv_file)fd, NULL, 1, 1, 1);
  BValue out = alloc_struct2(path_out, handle_out);

  // mkstemp/mkstemps provide the compatibility name contract; the returned handle is uv_file-backed.
  free(prefix_raw);
  free(suffix_raw);
  free(prefix_norm);
  free(template_path);
  if (dir_path)
  {
    free(dir_path);
  }

  return bsts_glob_Bosatsu_l_Prog_l_pure(out);
}

static BValue bsts_core_create_temp_dir_effect(BValue pair)
{
  BValue dir_option = get_struct_index(pair, 0);
  BValue prefix_value = get_struct_index(pair, 1);
  ENUM_TAG dir_tag = get_variant_tagless(dir_option, 1);
  const char *dir_tag_context = "<invalid dir option>";
  if (dir_tag == 0)
  {
    dir_tag_context = "<default-temp-dir>";
  }
  else if (dir_tag == 1)
  {
    dir_tag_context = "<provided-dir>";
  }

  char context[768];
  char *prefix_raw = bsts_string_to_cstr(prefix_value);
  if (!prefix_raw)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_dir(dir=%s, prefix=<invalid String>): decoding prefix failed",
        dir_tag_context);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  if (!bsts_temp_name_part_valid(prefix_raw))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_dir(dir=%s, prefix=%s): invalid temp dir prefix",
        dir_tag_context,
        prefix_raw);
    free(prefix_raw);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument(context));
  }

  _Bool has_dir = 0;
  char *dir_path = NULL;
  if (!bsts_option_path(dir_option, &has_dir, &dir_path))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_dir(dir=<invalid Path option>, prefix=%s): invalid temp dir",
        prefix_raw);
    free(prefix_raw);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument(context));
  }
  const char *dir_for_context = has_dir ? dir_path : bsts_default_tmp_dir();

  char *prefix_norm = bsts_normalize_temp_prefix(prefix_raw);
  if (!prefix_norm)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_dir(dir=%s, prefix=%s): normalize temp prefix failed",
        dir_for_context,
        prefix_raw);
    free(prefix_raw);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  char *template_path = bsts_make_temp_template(
      has_dir ? dir_path : NULL,
      prefix_norm,
      "");
  if (!template_path)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_dir(dir=%s, prefix=%s): build temp template failed",
        dir_for_context,
        prefix_raw);
    free(prefix_raw);
    free(prefix_norm);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  if (!bsts_os_path_supported(template_path))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_dir(dir=%s, prefix=%s): temp path template=%s is not UTF-8",
        dir_for_context,
        prefix_raw,
        template_path);
    free(prefix_raw);
    free(prefix_norm);
    free(template_path);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_utf8(context));
  }

  errno = 0;
  /* libuv has no mkdtemp equivalent that preserves the prefix contract. */
  char *created = mkdtemp(template_path);
  if (!created)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_dir(dir=%s, prefix=%s): mkdtemp(template=%s) failed",
        dir_for_context,
        prefix_raw,
        template_path);
    BValue err = bsts_ioerror_from_errno_default(errno, context);
    free(prefix_raw);
    free(prefix_norm);
    free(template_path);
    if (dir_path)
    {
      free(dir_path);
    }
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(err);
  }

  BValue out = bsts_path_from_cstr(created);
  // Release malloc-owned temporary buffers now that the Bosatsu Path is built.
  free(prefix_raw);
  free(prefix_norm);
  free(template_path);
  if (dir_path)
  {
    free(dir_path);
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(out);
}

static BValue bsts_core_list_dir_effect(BValue path_value)
{
  char *path = bsts_path_to_cstr(path_value);
  if (!path)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "listing directory"));
  }

  uv_fs_t req;
  int scan_start = uv_fs_scandir(NULL, &req, path, 0, NULL);
  if (scan_start < 0)
  {
    ssize_t result = bsts_core_uv_fs_cleanup_start_result(scan_start, &req, "listing directory");
    (void)result;
    BValue err = bsts_ioerror_from_errno_default(errno, "listing directory");
    free(path);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(err);
  }
  if (req.result < 0)
  {
    ssize_t result = bsts_core_uv_fs_cleanup_start_result(scan_start, &req, "listing directory");
    (void)result;
    BValue err = bsts_ioerror_from_errno_default(errno, "listing directory");
    free(path);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(err);
  }

  size_t cap = 16;
  size_t count = 0;
  char **items = (char **)malloc(sizeof(char *) * cap);
  if (!items)
  {
    uv_fs_req_cleanup(&req);
    free(path);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "allocating directory list"));
  }

  uv_dirent_t entry;
  int next_status = 0;
  while ((next_status = uv_fs_scandir_next(&req, &entry)) != UV_EOF)
  {
    if (next_status < 0)
    {
      int saved_errno = -next_status;
      for (size_t i = 0; i < count; i++)
      {
        free(items[i]);
      }
      free(items);
      uv_fs_req_cleanup(&req);
      free(path);
      errno = saved_errno;
      return bsts_glob_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "reading directory entry"));
    }

    const char *name = entry.name;
    if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0)
    {
      continue;
    }

    if (!bsts_os_path_supported(name))
    {
      // name points into req, so build the context before the cleanup
      char context[1024];
      bsts_contextf(
          context,
          sizeof(context),
          "listing directory %s: entry name is not UTF-8: %s",
          path,
          name);
      for (size_t i = 0; i < count; i++)
      {
        free(items[i]);
      }
      free(items);
      uv_fs_req_cleanup(&req);
      free(path);
      return bsts_glob_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_invalid_utf8(context));
    }

    if (count == cap)
    {
      size_t next_cap = cap * 2;
      char **next_items = (char **)realloc(items, sizeof(char *) * next_cap);
      if (!next_items)
      {
        for (size_t i = 0; i < count; i++)
        {
          free(items[i]);
        }
        free(items);
        uv_fs_req_cleanup(&req);
        free(path);
        return bsts_glob_Bosatsu_l_Prog_l_raise__error(
            bsts_ioerror_from_errno_default(errno, "growing directory list"));
      }
      items = next_items;
      cap = next_cap;
    }

    char *joined = NULL;
    if (!bsts_join_path(&joined, path, name))
    {
      for (size_t i = 0; i < count; i++)
      {
        free(items[i]);
      }
      free(items);
      uv_fs_req_cleanup(&req);
      free(path);
      return bsts_glob_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "joining child path"));
    }

    items[count++] = joined;
  }

  uv_fs_req_cleanup(&req);

  free(path);
  qsort(items, count, sizeof(char *), bsts_cmp_cstr);

  BValue result = bsts_list_empty();
  for (size_t idx = count; idx > 0; idx--)
  {
    BValue child = bsts_path_from_cstr(items[idx - 1]);
    result = bsts_list_cons(child, result);
  }

  for (size_t i = 0; i < count; i++)
  {
    free(items[i]);
  }
  free(items);

  return bsts_glob_Bosatsu_l_Prog_l_pure(result);
}

static BValue file_stat_value(struct stat st)
{
  int kind_tag;
  if (S_ISREG(st.st_mode))
  {
    kind_tag = 0; // File
  }
  else if (S_ISDIR(st.st_mode))
  {
    kind_tag = 1; // Dir
  }
  else if (S_ISLNK(st.st_mode))
  {
    kind_tag = 2; // Symlink
  }
  else
  {
    kind_tag = 3; // Other
  }

  BValue kind = bsts_tag_value((ENUM_TAG)kind_tag);
  BValue size_bytes = bsts_integer_from_int64((int64_t)st.st_size);

#if defined(__APPLE__)
  struct timespec mt = st.st_mtimespec;
#else
  struct timespec mt = st.st_mtim;
#endif
  int64_t sec = (int64_t)mt.tv_sec;
  long nsec = mt.tv_nsec;

  BValue sec_i = bsts_integer_from_int64(sec);
  BValue billion = bsts_integer_from_int(1000000000);
  BValue nsec_i = bsts_integer_from_int((int32_t)nsec);
  BValue mtime = bsts_integer_add(bsts_integer_times(sec_i, billion), nsec_i);
  BValue posix_mode = bsts_option_some(
      bsts_integer_from_int((int32_t)(st.st_mode & BSTS_POSIX_MODE_MASK)));

  BValue stat_value = alloc_struct4(kind, size_bytes, mtime, posix_mode);
  return stat_value;
}

static BValue stat_entry(int fd, BValue name)
{
  if (fd == -1) return file_error(errno, "stat_at");
  char *path = entry_path(name);
  if (!path) return file_error(errno, "stat");
  struct stat st;
  int rc = fstatat(fd, path, &st, AT_SYMLINK_NOFOLLOW);
  int err = errno;
  free(path);
  if (rc == 0) return file_ok(bsts_option_some(file_stat_value(st)));
  return err == ENOENT ? file_ok(bsts_option_none()) : file_error(err, "stat");
}

static BValue bsts_core_stat_effect(BValue path)
{
  return stat_entry(AT_FDCWD, path);
}

static BValue bsts_core_stat_at_effect(BValue pair)
{
  return stat_entry(dir_fd(get_struct_index(pair, 0)), get_struct_index(pair, 1));
}

static BValue bsts_core_canonicalize_effect(BValue path)
{
  char *input = bsts_path_to_cstr(path);
  if (!input) return file_error(errno, "canonicalize");
#if defined(__APPLE__)
  // Darwin realpath can reduce regular-file/.. to its parent even
  // though the original path fails lookup with ENOTDIR.
  struct stat st;
  if (stat(input, &st) < 0)
  {
    int err = errno;
    free(input);
    return file_error(err, "canonicalize");
  }
#endif
  char *resolved = realpath(input, NULL);
  int err = errno;
  free(input);
  if (!resolved) return file_error(err, "canonicalize");
  BValue result = bsts_path_from_cstr(resolved);
  free(resolved);
  return file_ok(result);
}

static BValue create_hard_link_entry(int src_fd, BValue src, int dst_fd, BValue dst, const char *op)
{
  char *existing = bsts_path_to_cstr(src);
  if (!existing) return file_error(errno, op);
  char *link = bsts_path_to_cstr(dst);
  // Zero flags link the entry itself even where link() follows a symlink.
  int rc = link ? linkat(src_fd, existing, dst_fd, link, 0) : -1;
  int err = errno;
  free(link);
  free(existing);
  return rc < 0 ? file_error(err, op) : file_ok(bsts_unit_value());
}

static BValue bsts_core_create_hard_link_effect(BValue pair)
{
  return create_hard_link_entry(AT_FDCWD, get_struct_index(pair, 0),
      AT_FDCWD, get_struct_index(pair, 1), "create_hard_link");
}

static BValue bsts_core_create_hard_link_at_effect(BValue args)
{
  int from = dir_fd(get_struct_index(args, 0));
  if (from < 0) return file_error(errno, "create_hard_link_at");
  int to = dir_fd(get_struct_index(args, 2));
  if (to < 0) return file_error(errno, "create_hard_link_at");
  return create_hard_link_entry(from, get_struct_index(args, 1),
      to, get_struct_index(args, 3), "create_hard_link_at");
}

static BValue create_symlink_entry(int fd, BValue name, BValue target, const char *op)
{
  if (fd == -1) return file_error(errno, op);
  char *link_path = bsts_path_to_cstr(name);
  if (!link_path) return file_error(errno, op);
  char *target_path = bsts_path_to_cstr(target);
  int rc = target_path ? symlinkat(target_path, fd, link_path) : -1;
  int err = errno;
  free(target_path);
  free(link_path);
  return rc < 0 ? file_error(err, op) : file_ok(bsts_unit_value());
}

static BValue bsts_core_create_symlink_effect(BValue pair)
{
  return create_symlink_entry(AT_FDCWD, get_struct_index(pair, 1),
      get_struct_index(pair, 0), "create_symlink");
}

static BValue bsts_core_create_symlink_at_effect(BValue args)
{
  return create_symlink_entry(dir_fd(get_struct_index(args, 0)),
      get_struct_index(args, 1), get_struct_index(args, 2), "create_symlink_at");
}

static BValue read_link_entry(int fd, BValue name, const char *op)
{
  if (fd == -1) return file_error(errno, op);
  char *path = bsts_path_to_cstr(name);
  if (!path) return file_error(errno, op);
  size_t capacity = 256;
  BValue result;
  for (;;)
  {
    char *buffer = malloc(capacity + 1);
    if (!buffer)
    {
      result = file_error(ENOMEM, op);
      break;
    }
    ssize_t len = readlinkat(fd, path, buffer, capacity);
    if (len < 0)
      result = file_error(errno, op);
    else if ((size_t)len < capacity)
    {
      buffer[len] = '\0';
      result = file_ok(bsts_path_from_cstr(buffer));
    }
    else if (capacity > INT_MAX / 2)
      result = file_error(ENAMETOOLONG, op);
    else
    {
      // A full buffer might be truncated. Use only the bytes from the
      // final successful read and never consult a separate stat result.
      free(buffer);
      capacity *= 2;
      continue;
    }
    free(buffer);
    break;
  }
  free(path);
  return result;
}

static BValue bsts_core_read_link_effect(BValue path)
{
  return read_link_entry(AT_FDCWD, path, "read_link");
}

static BValue bsts_core_read_link_at_effect(BValue pair)
{
  return read_link_entry(dir_fd(get_struct_index(pair, 0)), get_struct_index(pair, 1), "read_link_at");
}

static int handle_stat(BValue value, struct stat *st)
{
  BSTS_Core_Handle *h = bsts_core_unbox_handle(value);
  if (h->closed) { errno = EBADF; return -1; }
  return fstat(h->file, st);
}

static BValue bsts_core_stat_handle_effect(BValue handle)
{
  struct stat st;
  if (handle_stat(handle, &st) < 0) return file_error(errno, "stat_handle");
  return file_ok(file_stat_value(st));
}

static BValue bsts_core_same_file_effect(BValue pair)
{
  struct stat a, b;
  if (handle_stat(get_struct_index(pair, 0), &a) < 0 ||
      handle_stat(get_struct_index(pair, 1), &b) < 0)
    return file_error(errno, "same_file");
  return file_ok(bsts_bool(a.st_dev == b.st_dev && a.st_ino == b.st_ino));
}

static BValue bsts_core_set_mode_effect(BValue pair)
{
  BSTS_Core_Handle *h = bsts_core_unbox_handle(get_struct_index(pair, 0));
  if (h->closed) return file_error(EBADF, "set_mode");
  int bits;
  if (!bsts_posix_mode_arg(get_struct_index(pair, 1), &bits)) return file_error(EINVAL, "set_mode");
  return file_result(fchmod(h->file, (mode_t)bits), "set_mode");
}

static _Bool mtime_times(BValue instant, struct timespec times[2])
{
  // Floor division keeps tv_nsec nonnegative even before the epoch.
  // Only the seconds need to fit time_t, not the full nanosecond count.
  BValue parts = bsts_integer_div_mod(instant, bsts_integer_from_int(1000000000));
  BValue seconds = get_struct_index(parts, 0);
  time_t sec = (time_t)bsts_integer_to_low_uint64(seconds);
  if (bsts_integer_cmp(seconds, bsts_integer_from_int64((int64_t)sec)) != 0) return 0;
  times[0] = (struct timespec){.tv_nsec = UTIME_OMIT};
  times[1] = (struct timespec){.tv_sec = sec,
      .tv_nsec = (long)bsts_integer_to_low_uint64(get_struct_index(parts, 1))};
  return 1;
}

static BValue bsts_core_set_mtime_effect(BValue pair)
{
  BSTS_Core_Handle *h = bsts_core_unbox_handle(get_struct_index(pair, 0));
  if (h->closed) return file_error(EBADF, "set_mtime");
  struct timespec times[2];
  if (!mtime_times(get_struct_index(pair, 1), times)) return file_error(EINVAL, "set_mtime");
  return file_result(futimens(h->file, times), "set_mtime");
}

static BValue bsts_core_set_mtime_at_effect(BValue args)
{
  int fd = dir_fd(get_struct_index(args, 0));
  if (fd < 0) return file_error(errno, "set_mtime_at");
  struct timespec times[2];
  if (!mtime_times(get_struct_index(args, 2), times)) return file_error(EINVAL, "set_mtime_at");
  char *path = bsts_path_to_cstr(get_struct_index(args, 1));
  if (!path) return file_error(errno, "set_mtime_at");
  int rc = utimensat(fd, path, times, AT_SYMLINK_NOFOLLOW);
  int err = errno;
  free(path);
  return rc < 0 ? file_error(err, "set_mtime_at") : file_ok(bsts_unit_value());
}

static BValue file_position(BValue pair, int truncate_file)
{
  BSTS_Core_Handle *h = bsts_core_unbox_handle(get_struct_index(pair, 0));
  if (h->closed || (truncate_file && !h->writable)) return file_error(EBADF, "file position");
  if (h->kind != BSTS_HANDLE_FILE) return file_error(ENOTSUP, "file position");
  BValue n = get_struct_index(pair, 1);
  if (bsts_integer_cmp(n, bsts_integer_from_int(0)) < 0 ||
      bsts_integer_cmp(n, bsts_integer_from_int64(INT64_MAX)) > 0)
    return file_error(EINVAL, "file position");
  int64_t offset = (int64_t)bsts_integer_to_low_uint64(n);
  if ((off_t)offset != offset) return file_error(EINVAL, "file position");
  if (truncate_file)
  {
    if (bsts_core_rewind_pending(h) < 0) return file_error(errno, "truncate");
    return file_result(ftruncate(h->file, (off_t)offset), "truncate");
  }
  if (lseek(h->file, (off_t)offset, SEEK_SET) < 0) return file_error(errno, "seek");
  h->io_kind = BSTS_IO_UNCLASSIFIED;
  h->state = &h->owned_state;
  return file_ok(bsts_unit_value());
}

static BValue bsts_core_seek_effect(BValue pair) { return file_position(pair, 0); }
static BValue bsts_core_truncate_effect(BValue pair) { return file_position(pair, 1); }

static BValue bsts_core_sync_effect(BValue value)
{
  BSTS_Core_Handle *h = bsts_core_unbox_handle(value);
  return h->closed ? file_error(EBADF, "sync") : file_result(fsync(h->file), "sync");
}

static BValue create_directory(int parent, BValue name, BValue mode)
{
  if (parent == -1) return file_error(errno, "create_dir_at");
  int bits = creation_bits(mode, 1);
  if (bits < 0) return file_error(errno, "directory permissions");
  char *path = entry_path(name);
  if (!path) return file_error(errno, "create_dir");
  int rc = mkdirat(parent, path, (mode_t)bits);
  int err = errno;
  free(path);
  return rc < 0 ? file_error(err, "create_dir") : file_ok(bsts_unit_value());
}

static BValue bsts_core_create_dir_effect(BValue pair)
{
  return create_directory(AT_FDCWD, get_struct_index(pair, 0), get_struct_index(pair, 1));
}

static BValue bsts_core_create_dir_at_effect(BValue args)
{
  return create_directory(dir_fd(get_struct_index(args, 0)), get_struct_index(args, 1), get_struct_index(args, 2));
}

static BValue remove_entry(int parent, BValue name, BValue directory)
{
  if (parent == -1) return file_error(errno, "remove_at");
  char *path = entry_path(name);
  if (!path) return file_error(errno, "remove");
  int rc = unlinkat(parent, path, bsts_bool_value(directory) ? AT_REMOVEDIR : 0);
  int err = errno;
  free(path);
  return rc < 0 ? file_error(err, "remove") : file_ok(bsts_unit_value());
}

static BValue bsts_core_remove_effect(BValue pair)
{
  return remove_entry(AT_FDCWD, get_struct_index(pair, 0), get_struct_index(pair, 1));
}

static BValue bsts_core_remove_at_effect(BValue args)
{
  return remove_entry(dir_fd(get_struct_index(args, 0)), get_struct_index(args, 1), get_struct_index(args, 2));
}

static BValue rename_entry(int from_fd, BValue src, int to_fd, BValue dst, BValue mode)
{
  char *a = bsts_path_to_cstr(src);
  if (!a) return file_error(errno, "rename source");
  char *b = bsts_path_to_cstr(dst);
  if (!b) { int err = errno; free(a); return file_error(err, "rename target"); }
  int rc;
  if (bsts_tag_of(mode) == 1)
    rc = renameat(from_fd, a, to_fd, b);
  else
  {
#if defined(__APPLE__) && defined(RENAME_EXCL)
    rc = renameatx_np(from_fd, a, to_fd, b, RENAME_EXCL);
#elif defined(__linux__) && defined(SYS_renameat2)
    // RENAME_NOREPLACE is 1 in the Linux syscall ABI.
    rc = (int)syscall(SYS_renameat2, from_fd, a, to_fd, b, 1U);
#else
    errno = ENOTSUP;
    rc = -1;
#endif
  }
  int err = errno;
  free(a);
  free(b);
  return rc < 0 ? file_error(err, "rename") : file_ok(bsts_unit_value());
}

static BValue bsts_core_rename_effect(BValue args)
{
  return rename_entry(AT_FDCWD, get_struct_index(args, 0), AT_FDCWD,
      get_struct_index(args, 1), get_struct_index(args, 2));
}

static BValue bsts_core_rename_at_effect(BValue args)
{
  int source = dir_fd(get_struct_index(args, 0));
  if (source < 0) return file_error(errno, "rename source");
  int target = dir_fd(get_struct_index(args, 2));
  if (target < 0) return file_error(errno, "rename target");
  return rename_entry(source, get_struct_index(args, 1), target,
      get_struct_index(args, 3), get_struct_index(args, 4));
}

// get_env's result for the variable name, which is set to value. A value that
// is not UTF-8 raises InvalidUtf8 rather than coming back with U+FFFD in place
// of the bad bytes: that would be a different value, and a path in it would
// name a different file, or none. The caller can recover from the error.
static BValue bsts_core_env_value_result(const char *name, const char *value)
{
  size_t len = strlen(value);
  if (!bsts_utf8_is_valid(value, len))
  {
    char context[512];
    bsts_contextf(context, sizeof(context), "get_env(%s): value is not UTF-8", name);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_utf8(context));
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(
      bsts_option_some(bsts_string_from_utf8_bytes_copy(len, value)));
}

static BValue bsts_core_env_names_effect(BValue unit)
{
  (void)unit;
  uv_env_item_t *items;
  int count;
  int rc = uv_os_environ(&items, &count);
  if (rc < 0)
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_from_uv(rc, "env_names"));

  BValue names = bsts_list_empty();
  for (int i = count; i > 0; i--)
  {
    const char *name = items[i - 1].name;
    size_t len = strlen(name);
    if (!bsts_utf8_is_valid(name, len))
    {
      uv_os_free_environ(items, count);
      return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_invalid_utf8("env_names"));
    }
    names = bsts_list_cons(bsts_string_from_utf8_bytes_copy(len, name), names);
  }
  uv_os_free_environ(items, count);
  return bsts_glob_Bosatsu_l_Prog_l_pure(names);
}

static char *bsts_core_env_entry(const char *name, size_t n, const char *value, size_t len)
{
  char *entry = malloc(n + len + 2);
  if (entry != NULL)
  {
    memcpy(entry, name, n);
    entry[n] = '=';
    if (len)
      memcpy(entry + n + 1, value, len);
    entry[n + len + 1] = 0;
  }
  return entry;
}

// Keep inherited values as native bytes. Only user-supplied edits pass
// through Bosatsu strings. An allocated empty array means replace with {}.
static int bsts_core_child_env(BSTS_Core_Spawn_Request *req, int replace, BValue edits)
{
  int len;
  if (!bsts_core_list_length(edits, &len))
    return UV_EINVAL;
  if (!replace && len == 0)
    return 0;

  uv_env_item_t *items = NULL;
  int count = 0;
  if (!replace)
  {
    int rc = uv_os_environ(&items, &count);
    if (rc < 0)
      return rc;
  }

  int result = UV_ENOMEM;
  size_t used = 0;
  req->env = calloc((size_t)count + len + 1, sizeof(char *));
  if (req->env == NULL)
    goto done;
  for (int i = 0; i < count; i++)
  {
    char *name = items[i].name;
    char *value = items[i].value;
    req->env[used] = bsts_core_env_entry(name, strlen(name), value, strlen(value));
    if (req->env[used] == NULL)
      goto done;
    used++;
  }

  for (; !bsts_list_is_empty(edits); edits = bsts_list_tail(edits))
  {
    BValue edit = bsts_list_head(edits);
    BValue key = get_struct_index(edit, 0);
    BValue opt = get_struct_index(edit, 1);
    BSTS_String_View name = bsts_string_view_ref(&key);
    if (!replace)
    {
      for (size_t i = 0; i < used; )
      {
        char *item = req->env[i];
        if (strncmp(item, name.bytes, name.len) == 0 && item[name.len] == '=')
        {
          free(item);
          req->env[i] = req->env[--used];
          req->env[used] = NULL;
        }
        else i++;
      }
    }
    if (bsts_option_is_some(opt))
    {
      BValue value = bsts_option_get(opt);
      BSTS_String_View val = bsts_string_view_ref(&value);
      req->env[used] = bsts_core_env_entry(name.bytes, name.len, val.bytes, val.len);
      if (req->env[used] == NULL)
        goto done;
      used++;
    }
  }
  result = 0;
done:
  if (items != NULL)
    uv_os_free_environ(items, count);
  return result;
}

static int bsts_core_prepare_command(BSTS_Core_Spawn_Request *req, BValue command)
{
  errno = 0;
  if (!bsts_core_process_args_to_argv(get_struct_index(command, 0), get_struct_index(command, 1), req))
    return errno == EINVAL ? UV_EINVAL : UV_ENOMEM;
  _Bool has_cwd;
  if (!bsts_option_path(get_struct_index(command, 2), &has_cwd, &req->cwd))
    return errno == EINVAL ? UV_EINVAL : UV_ENOMEM;
  return bsts_core_child_env(req, bsts_bool_value(get_struct_index(command, 3)), get_struct_index(command, 4));
}

static BValue bsts_core_get_env_effect(BValue name_value)
{
  char *name = bsts_string_to_cstr(name_value);
  if (!name)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "reading environment"));
  }

  char stack_value[256];
  size_t size = sizeof(stack_value);
  int getenv_result = uv_os_getenv(name, stack_value, &size);
  if (getenv_result == UV_ENOENT)
  {
    free(name);
    return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_option_none());
  }

  if (getenv_result == UV_ENOBUFS)
  {
    size_t heap_capacity = size;
    char *heap_value = (char *)malloc(heap_capacity);
    if (!heap_value)
    {
      free(name);
      return bsts_glob_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "reading environment"));
    }

    size = heap_capacity;
    getenv_result = uv_os_getenv(name, heap_value, &size);
    if (getenv_result != 0)
    {
      free(name);
      free(heap_value);
      return bsts_glob_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_uv(getenv_result, "reading environment"));
    }

    BValue heap_result = bsts_core_env_value_result(name, heap_value);
    free(name);
    free(heap_value);
    return heap_result;
  }

  if (getenv_result != 0)
  {
    free(name);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(getenv_result, "reading environment"));
  }

  BValue stack_result = bsts_core_env_value_result(name, stack_value);
  free(name);
  return stack_result;
}

static BSTS_Core_Process *bsts_core_unbox_process(BValue process_value)
{
  if ((process_value & (BValue)0x1) != (BValue)0x0)
  {
    return NULL;
  }
  BSTS_Core_Process *process = BSTS_PTR(BSTS_Core_Process, process_value);
  if (process == NULL || process->magic != BSTS_CORE_PROCESS_MAGIC)
  {
    return NULL;
  }
  return process;
}

static BValue bsts_core_exit_code(int status, int signal_number)
{
  return bsts_integer_from_int(signal_number ? 128 + signal_number : status);
}

static BValue bsts_core_process_exit_value(BSTS_Core_Process *process)
{
  return bsts_core_exit_code(process->exit_code, process->term_signal);
}

static BValue bsts_core_stop_sent(void)
{
  return bsts_tag_value(0);
}

static BValue bsts_core_already_exited(void)
{
  return bsts_tag_value(1);
}

static BValue bsts_core_process_exit_option(BSTS_Core_Process *process)
{
  return bsts_option_some(bsts_core_process_exit_value(process));
}

// Keep the owner rooted until it is done with its last waitpid result.
static void bsts_child_watch_closed(uv_handle_t *handle)
{
  GC_free(handle->data);
}

static void bsts_child_watch_close(BSTS_Child_Watch *watch)
{
  uv_close((uv_handle_t *)&watch->timer, bsts_child_watch_closed);
}

// Hand the owner the one result of this watch and retire it.
static void bsts_child_watch_finish(BSTS_Child_Watch *watch, int error, int status)
{
  watch->pid = 0;
  watch->finished(watch->owner, error, error == 0 ? status : 0);
  bsts_child_watch_close(watch);
}

// Collect the child's exit status if it has one. With block set, wait for
// it: the watch has finished when this returns.
static void bsts_child_watch_reap(BSTS_Child_Watch *watch, _Bool block)
{
  if (watch == NULL || watch->pid <= 0)
  {
    return;
  }
  int status = 0;
  pid_t result;
  _Bool pending;
  do
  {
    result = waitpid(watch->pid, &status, block ? 0 : WNOHANG);
    pending = result == 0 || (result > 0 && !WIFEXITED(status) && !WIFSIGNALED(status)) ||
        (result < 0 && errno == EINTR);
  } while (pending && block);
  if (pending)
  {
    return;
  }
  bsts_child_watch_finish(watch, result < 0 ? uv_translate_sys_error(errno) : 0, status);
}

static void bsts_child_watch_refresh(BSTS_Child_Watch *watch)
{
  bsts_child_watch_reap(watch, 0);
}

static void bsts_child_watch_tick(uv_timer_t *timer)
{
  bsts_child_watch_refresh(timer->data);
}

static int bsts_child_watch_new(
    uv_loop_t *loop, void *owner, void (*finished)(void *, int, int), BSTS_Child_Watch **out)
{
  BSTS_Child_Watch *watch = GC_malloc_uncollectable(sizeof(*watch));
  if (watch == NULL)
  {
    return UV_ENOMEM;
  }
  int rc = uv_timer_init(loop, &watch->timer);
  if (rc < 0)
  {
    GC_free(watch);
    return rc;
  }
  watch->timer.data = watch;
  watch->pid = 0;
  watch->owner = owner;
  watch->finished = finished;
  // Arm the watcher before submitting launch so every returned pid has a
  // reaper. After a successful launch, keep the watcher referenced until
  // waitpid reaps the child, even if the program drops the Process. A
  // fiber waiting for the exit relies on this to keep the loop alive. Run
  // teardown stops and reaps a child the root left running.
  uv_update_time(loop);
  rc = uv_timer_start(&watch->timer, bsts_child_watch_tick, 5, 5);
  if (rc < 0)
  {
    bsts_child_watch_close(watch);
    return rc;
  }
  *out = watch;
  return 0;
}

static void bsts_core_wait_link(BSTS_Core_Wait_Request *request)
{
  BSTS_Core_Wait_Request **head = &request->process->waiters;
  request->previous = head;
  request->next = *head;
  if (request->next != NULL)
    request->next->previous = &request->next;
  *head = request;
}

static void bsts_core_wait_unlink(BSTS_Core_Wait_Request *request)
{
  if (request->previous != NULL)
  {
    *request->previous = request->next;
    if (request->next != NULL)
      request->next->previous = request->previous;
    request->previous = NULL;
    request->next = NULL;
  }
}

static void bsts_core_process_release_borrows(BSTS_Core_Process *process)
{
  for (int i = 0; i < 3; i++)
  {
    if (process->borrows[i] != NULL)
    {
      process->borrows[i]->borrowed = 0;
      process->borrows[i] = NULL;
    }
  }
}

static void bsts_core_wait_publish(BSTS_Core_Wait_Request *request)
{
  if (request->interrupted)
  {
    bsts_Bosatsu_Prog_suspended_interrupted(request->suspended, request->result);
  }
  else if (request->result_is_error)
  {
    bsts_Bosatsu_Prog_suspended_error(request->suspended, request->result);
  }
  else
  {
    bsts_Bosatsu_Prog_suspended_success(request->suspended, request->result);
  }
}

static void bsts_core_wait_timeout_close_cb(uv_handle_t *handle)
{
  BSTS_Core_Wait_Request *request = (BSTS_Core_Wait_Request *)handle->data;
  bsts_core_wait_publish(request);
}

static void bsts_core_wait_request_finish(
    BSTS_Core_Wait_Request *request, _Bool is_error, BValue result)
{
  bsts_core_wait_unlink(request);
  bsts_Bosatsu_Prog_suspended_on_cancel(request->suspended, NULL);
  request->process = NULL;
  request->result = result;
  request->result_is_error = is_error;
  if (request->has_timer)
  {
    uv_close((uv_handle_t *)&request->timer, bsts_core_wait_timeout_close_cb);
  }
  else
  {
    bsts_core_wait_publish(request);
  }
}

// The run owns a launched child until its exit status has been collected.
static void bsts_core_own_process(BSTS_Core_Run *run, BSTS_Core_Process *process)
{
  process->owner = run;
  process->spawned_after = NULL;
  process->spawned_before = run->last_child;
  if (run->last_child != NULL)
    run->last_child->spawned_after = process;
  else
    run->children = process;
  run->last_child = process;
}

static void bsts_core_disown_process(BSTS_Core_Process *process)
{
  BSTS_Core_Run *run = process->owner;
  if (run == NULL)
    return;
  if (process->spawned_before != NULL)
    process->spawned_before->spawned_after = process->spawned_after;
  else
    run->children = process->spawned_after;
  if (process->spawned_after != NULL)
    process->spawned_after->spawned_before = process->spawned_before;
  else
    run->last_child = process->spawned_before;
  // A Process the program still holds must not keep its neighbors reachable.
  process->owner = NULL;
  process->spawned_before = NULL;
  process->spawned_after = NULL;
}

// Every collection of a spawned child ends here: wait, wait_timeout, poll,
// terminate and kill through their refresh, the watcher's own tick, and
// run teardown.
static void bsts_core_process_exited(void *owner, int error, int status)
{
  BSTS_Core_Process *process = owner;
  process->watch = NULL;
  process->exited = 1;
  process->exit_error = error;
  process->exit_code = WIFEXITED(status) ? WEXITSTATUS(status) : 0;
  process->term_signal = WIFSIGNALED(status) ? WTERMSIG(status) : 0;

  bsts_core_disown_process(process);
  bsts_core_process_release_borrows(process);
  while (process->waiters != NULL)
  {
    BSTS_Core_Wait_Request *request = process->waiters;
    BValue result = error < 0
        ? bsts_ioerror_from_uv(error, "waiting for process exit")
        : request->has_timer ? bsts_core_process_exit_option(process) : bsts_core_process_exit_value(process);
    bsts_core_wait_request_finish(request, error < 0, result);
  }
}

// The runtime tests observe the order of teardown through this hook. It is
// NULL in every other program. The number is a pid or a descriptor.
typedef enum
{
  BSTS_CORE_TEARDOWN_KILL,
  BSTS_CORE_TEARDOWN_COLLECT,
  BSTS_CORE_TEARDOWN_CLOSE
} BSTS_Core_Teardown_Event;

void (*bsts_core_test_teardown_event)(int event, long number) = NULL;

static void bsts_core_teardown_event(BSTS_Core_Teardown_Event event, long number)
{
  if (bsts_core_test_teardown_event != NULL)
    bsts_core_test_teardown_event((int)event, number);
}

// A failed kill, wait or close is a runner fault. The run reports the first
// one, the way the scheduler reports its own faults, and the rest of the
// teardown still runs.
static void bsts_core_teardown_fault(BSTS_Core_Run *run, int status, const char *action, long number)
{
  if (run->fault != 0)
    return;
  run->fault = status;
  // A failed wait reports ECHILD, which libuv has no name for, and
  // uv_strerror allocates the text of an unnamed error without freeing it.
  char reason[128];
  fprintf(stderr, "bosatsu Prog execution fault: %s %ld at run exit failed: %s\n",
      action, number, uv_strerror_r(status, reason, sizeof(reason)));
}

// A child that has exited is only collected. Any other is killed at once:
// there is no grace period to consult here, and a program that wants an
// orderly stop uses with_command.
static void bsts_core_teardown_kill(BSTS_Core_Run *run, BSTS_Core_Process *process)
{
  BSTS_Child_Watch *watch = process->watch;
  pid_t pid = watch->pid;
  bsts_child_watch_reap(watch, 0);
  if (process->exited)
  {
    bsts_core_teardown_event(BSTS_CORE_TEARDOWN_COLLECT, (long)pid);
    if (process->exit_error < 0)
      bsts_core_teardown_fault(run, process->exit_error, "collecting child", (long)pid);
    return;
  }
  bsts_core_teardown_event(BSTS_CORE_TEARDOWN_KILL, (long)pid);
  int status = uv_kill(pid, SIGKILL);
  if (status < 0)
  {
    // Nothing will end this child now, so waiting for it could keep the
    // run from ever returning. Give it up as a failed collection, which
    // also releases the handles it borrowed.
    bsts_core_teardown_fault(run, status, "killing child", (long)pid);
    bsts_child_watch_finish(watch, status, 0);
  }
}

// Wait for a killed child and collect it. The run no longer owns it after.
static void bsts_core_teardown_collect(BSTS_Core_Run *run, BSTS_Core_Process *process)
{
  pid_t pid = process->watch->pid;
  bsts_child_watch_reap(process->watch, 1);
  bsts_core_teardown_event(BSTS_CORE_TEARDOWN_COLLECT, (long)pid);
  if (process->exit_error < 0)
    bsts_core_teardown_fault(run, process->exit_error, "collecting child", (long)pid);
}

// Kill every remaining child in spawn order, then wait for each. No fiber
// is running, so blocking the loop here delays nothing, and when this
// returns the run owns no child and no handle is borrowed.
static void bsts_core_teardown_children(BSTS_Core_Run *run)
{
  BSTS_Core_Process *next;
  for (BSTS_Core_Process *process = run->children; process != NULL; process = next)
  {
    next = process->spawned_after;
    bsts_core_teardown_kill(run, process);
  }
  while (run->children != NULL)
  {
    bsts_core_teardown_collect(run, run->children);
  }
}

// Close each remaining handle once, newest first. The loop has delivered
// its last native request, so no worker or readiness watcher is using
// these descriptors. A halted run can leave a transfer or a close parked
// on a handle. Its fiber never runs again, and marking the handle closed
// keeps any later use of it from reaching the descriptor number.
static void bsts_core_teardown_handles(BSTS_Core_Run *run)
{
  while (run->handles != NULL)
  {
    BSTS_Core_Handle *handle = run->handles;
    uv_file file = handle->file;
    bsts_core_disown_handle(handle);
    handle->closed = 1;
    handle->file = -1;
    bsts_core_teardown_event(BSTS_CORE_TEARDOWN_CLOSE, (long)file);
    uv_fs_t req;
    int status = uv_fs_close(NULL, &req, file, NULL);
    uv_fs_req_cleanup(&req);
    if (status < 0)
      bsts_core_teardown_fault(run, status, "closing descriptor", (long)file);
  }
}

static int bsts_core_teardown(void *io_state, BSTS_Prog_Teardown_Phase phase)
{
  BSTS_Core_Run *run = io_state;
  // The children go first in either phase: a handle that a child borrowed
  // through UseHandle is closed only after that child is gone.
  bsts_core_teardown_children(run);
  if (phase == BSTS_PROG_TEARDOWN_RELEASE)
    bsts_core_teardown_handles(run);
  return run->fault;
}

static BValue bsts_core_process_spawn_result(BSTS_Core_Spawn_Request *request)
{
  return alloc_struct4(
      BSTS_VALUE_FROM_PTR(request->process),
      request->stdio_results[0],
      request->stdio_results[1],
      request->stdio_results[2]);
}

extern char **environ;

typedef struct
{
  const char *cmd;
  char **argv;
  char **env;
  const char *path;
  char *candidate;
} BSTS_Core_Executable;

static int bsts_core_prepare_executable(
    const BSTS_Core_Spawn_Request *request, BSTS_Core_Executable *exec)
{
  exec->cmd = request->cmd;
  exec->argv = request->argv;
  exec->env = request->env == NULL ? environ : request->env;
  if (strchr(exec->cmd, '/') != NULL || exec->cmd[0] == '\0')
    return 0;

  exec->path = "/usr/bin:/bin";
  for (char **entry = exec->env; entry != NULL && *entry != NULL; entry++)
  {
    if (strncmp(*entry, "PATH=", 5) == 0)
    {
      exec->path = *entry + 5;
      break;
    }
  }
  size_t name_len = strlen(exec->cmd);
  size_t path_len = strlen(exec->path);
  if (name_len > SIZE_MAX - 2 || path_len > SIZE_MAX - name_len - 2)
    return ENOMEM;
  exec->candidate = malloc(path_len + name_len + 2);
  return exec->candidate == NULL ? ENOMEM : 0;
}

// The Linux child also calls this after fork. Candidate storage is already
// allocated, and the Linux attempt uses execve to keep argv literal.
static int bsts_core_try_executable(
    const BSTS_Core_Executable *exec, int (*attempt)(const char *, void *), void *context)
{
  const char *path = exec->path;
  if (path == NULL)
    return attempt(exec->cmd, context);

  int seen_access_denied = 0;
  size_t name_len = strlen(exec->cmd);
  char *candidate = exec->candidate;
  for (;;)
  {
    const char *end = strchr(path, ':');
    size_t dir_len = end == NULL ? strlen(path) : (size_t)(end - path);
    memcpy(candidate, path, dir_len);
    if (dir_len != 0)
      candidate[dir_len++] = '/';
    memcpy(candidate + dir_len, exec->cmd, name_len + 1);

    int status = attempt(candidate, context);
    if (status != EACCES && status != ENOENT && status != ENOTDIR)
      return status;
    seen_access_denied |= status == EACCES;
    if (end == NULL)
      return seen_access_denied ? EACCES : ENOENT;
    path = end + 1;
  }
}

#if defined(__linux__)
typedef struct
{
  const BSTS_Core_Executable *exec;
  const char *cwd;
  int stdio_fds[3];
  pid_t pid;
  int status;
} BSTS_Core_Fork_Launch;

static int bsts_core_execve(const char *candidate, void *context)
{
  const BSTS_Core_Executable *exec = context;
  execve(candidate, exec->argv, exec->env);
  return errno;
}

static int bsts_core_exec_child(BSTS_Core_Fork_Launch *launch)
{
  if (launch->cwd != NULL && chdir(launch->cwd) < 0)
    return errno;

  for (int i = 0; i < 3; i++)
  {
    int fd = launch->stdio_fds[i];
    if (fd >= 0)
    {
      // A self-mapping must clear close-on-exec, as posix_spawn does.
      if ((fd == i ? fcntl(i, F_SETFD, 0) : dup2(fd, i)) < 0)
        return errno;
    }
    else
    {
      fd = open("/dev/null", i == 0 ? O_RDONLY : O_WRONLY);
      if (fd < 0)
        return errno;
      if (fd != i)
      {
        int rc = dup2(fd, i);
        int error = errno;
        (void)close(fd);
        if (rc < 0)
          return error;
      }
    }
  }

  // The worker masked signals before fork. Reset the runtime's handlers
  // before unmasking in the child, including a possible ignored SIGPIPE.
  struct sigaction action = { .sa_handler = SIG_DFL };
  sigset_t empty;
  sigemptyset(&action.sa_mask);
  sigemptyset(&empty);
  for (int sig = 1; sig < NSIG; sig++)
  {
    if (sig != SIGKILL && sig != SIGSTOP && sigaction(sig, &action, NULL) < 0 && errno != EINVAL)
      return errno;
  }
  if (sigprocmask(SIG_SETMASK, &empty, NULL) < 0)
    return errno;

  return bsts_core_try_executable(launch->exec, bsts_core_execve, (void *)launch->exec);
}

static int bsts_core_read_exec_status(int fd, pid_t pid)
{
  // Exec closes the write end. Only the child setup/error path writes an
  // errno. A real program that exits with 127 still launches successfully.
  int error;
  ssize_t got;
  do
  {
    got = read(fd, &error, sizeof(error));
  } while (got < 0 && errno == EINTR);
  if (got == 0)
    return 0;

  if (got != (ssize_t)sizeof(error))
  {
    error = got < 0 ? errno : EIO;
    (void)kill(pid, SIGKILL);
  }
  // A failed launch has no Process owner. Reap it before returning the
  // error. For success, the loop takes ownership and reaps via WNOHANG.
  while (waitpid(pid, NULL, 0) < 0 && errno == EINTR)
  {
  }
  return error;
}

// Serialize fork until the parent closes its status writer. Otherwise
// a sibling launch could inherit that writer and delay our exec acknowledgement.
// Release the lock before reading the status pipe so each launch waits only
// for its own child to exec or report a setup error.
static pthread_mutex_t bsts_core_fork_lock = PTHREAD_MUTEX_INITIALIZER;

static void *bsts_core_fork_launch(void *data)
{
  BSTS_Core_Fork_Launch *launch = data;
  launch->status = pthread_mutex_lock(&bsts_core_fork_lock);
  if (launch->status != 0)
    return NULL;

  int fds[2];
  if (bsts_core_pipe_cloexec(fds) < 0)
  {
    launch->status = errno;
    (void)pthread_mutex_unlock(&bsts_core_fork_lock);
    return NULL;
  }

  // The parent can start with closed standard descriptors. Keep the
  // child's error fd above the range that its stdio setup may replace.
  if (fds[1] < 3)
  {
    int fd = fcntl(fds[1], F_DUPFD_CLOEXEC, 3);
    launch->status = fd < 0 ? errno : 0;
    (void)close(fds[1]);
    fds[1] = fd;
  }

  sigset_t all, saved;
  sigfillset(&all);
  if (launch->status == 0)
  {
    launch->status = pthread_sigmask(SIG_SETMASK, &all, &saved);
    if (launch->status == 0)
    {
      launch->pid = fork();
      if (launch->pid == 0)
      {
        // Other threads disappeared at fork. Use only async-signal-safe
        // calls here, through execve or the errno write and _exit.
        (void)close(fds[0]);
        int error = bsts_core_exec_child(launch);
        while (write(fds[1], &error, sizeof(error)) < 0 && errno == EINTR)
        {
        }
        _exit(127);
      }
      launch->status = launch->pid < 0 ? errno : 0;
      (void)pthread_sigmask(SIG_SETMASK, &saved, NULL);
    }
  }

  bsts_core_close_fd_if_open(&fds[1]);
  (void)pthread_mutex_unlock(&bsts_core_fork_lock);
  if (launch->status == 0)
    launch->status = bsts_core_read_exec_status(fds[0], launch->pid);
  (void)close(fds[0]);
  return NULL;
}

static int bsts_core_launch_native(BSTS_Core_Spawn_Request *request, BSTS_Core_Executable *exec)
{
  BSTS_Core_Fork_Launch launch = { .exec = exec, .cwd = request->cwd };
  int owned_fds[3] = {-1, -1, -1};
  for (int i = 0; i < 3 && launch.status == 0; i++)
  {
    launch.stdio_fds[i] = -1;
    if (request->stdio_flags[i] == UV_INHERIT_FD)
    {
      int source = request->stdio_fds[i];
      // Preserve crossed stdio sources before dup2 overwrites them.
      // Check self-mappings before the status pipe can reuse a closed fd.
      if (source != i && source >= 0 && source < 3)
      {
        owned_fds[i] = fcntl(source, F_DUPFD_CLOEXEC, 3);
        source = owned_fds[i];
        if (source < 0)
          launch.status = errno;
      }
      else if ((source == i || source < 0) && fcntl(source, F_GETFD) < 0)
      {
        launch.status = errno;
      }
      launch.stdio_fds[i] = source;
    }
  }

  // All command data used here is native storage. This worker can sleep
  // during exec acknowledgement without requiring Boehm to scan it or
  // deliver suspend signals while the worker has masked signals for fork.
  if (launch.status == 0)
    GC_do_blocking(bsts_core_fork_launch, &launch);
  for (int i = 0; i < 3; i++)
    bsts_core_close_fd_if_open(&owned_fds[i]);
  if (launch.status == 0)
    request->pid = launch.pid;
  return launch.status;
}
#else
typedef struct
{
  BSTS_Core_Spawn_Request *request;
  const BSTS_Core_Executable *exec;
  posix_spawn_file_actions_t *actions;
  posix_spawnattr_t *attrs;
} BSTS_Core_Posix_Spawn;

static int bsts_core_posix_spawn(const char *candidate, void *context)
{
  BSTS_Core_Posix_Spawn *launch = context;
  return posix_spawn(&launch->request->pid, candidate, launch->actions, launch->attrs,
      launch->exec->argv, launch->exec->env);
}

static int bsts_core_launch_native(BSTS_Core_Spawn_Request *request, BSTS_Core_Executable *exec)
{
  posix_spawn_file_actions_t actions;
  int status = posix_spawn_file_actions_init(&actions);
  if (status != 0)
  {
    return status;
  }
  if (request->cwd != NULL)
  {
#if defined(__APPLE__)
    // The older spelling also works with macOS deployment targets below 26.
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wdeprecated-declarations"
#endif
    status = posix_spawn_file_actions_addchdir_np(&actions, request->cwd);
#if defined(__APPLE__)
#pragma GCC diagnostic pop
#endif
  }

  int fds[3] = {-1, -1, -1};
  for (int i = 0; i < 3 && status == 0; i++)
  {
    if (request->stdio_flags[i] == UV_INHERIT_FD)
    {
      int source = request->stdio_fds[i];
      // Preserve a source in stdio before actions overwrite any of those fds.
      if (source < 3 && source != i)
      {
        fds[i] = fcntl(source, F_DUPFD_CLOEXEC, 3);
        if (fds[i] < 0)
        {
          status = errno;
          break;
        }
        source = fds[i];
      }
      status = posix_spawn_file_actions_adddup2(&actions, source, i);
    }
    else
    {
      status = posix_spawn_file_actions_addopen(&actions, i, "/dev/null", i == 0 ? O_RDONLY : O_WRONLY, 0);
    }
  }

  posix_spawnattr_t attrs;
  if (status == 0)
  {
    status = posix_spawnattr_init(&attrs);
    if (status == 0)
    {
      sigset_t signals, mask;
      sigfillset(&signals);
      sigemptyset(&mask);
      short flags = POSIX_SPAWN_SETSIGDEF | POSIX_SPAWN_SETSIGMASK;
#ifdef POSIX_SPAWN_CLOEXEC_DEFAULT
      flags |= POSIX_SPAWN_CLOEXEC_DEFAULT;
#endif
      status = posix_spawnattr_setflags(&attrs, flags);
      if (status == 0)
        status = posix_spawnattr_setsigdefault(&attrs, &signals);
      if (status == 0)
        status = posix_spawnattr_setsigmask(&attrs, &mask);
      if (status == 0)
      {
        BSTS_Core_Posix_Spawn launch = { request, exec, &actions, &attrs };
        status = bsts_core_try_executable(exec, bsts_core_posix_spawn, &launch);
      }
      posix_spawnattr_destroy(&attrs);
    }
  }
  posix_spawn_file_actions_destroy(&actions);
  for (int i = 0; i < 3; i++)
    bsts_core_close_fd_if_open(&fds[i]);
  return status;
}
#endif

static int bsts_core_launch(BSTS_Core_Spawn_Request *request)
{
  BSTS_Core_Executable exec = {0};
  int status = bsts_core_prepare_executable(request, &exec);
  if (status == 0)
    status = bsts_core_launch_native(request, &exec);
  free(exec.candidate);
  return uv_translate_sys_error(status);
}

static BValue bsts_core_spawn_work(BValue arg)
{
  BSTS_Core_Spawn_Request *request = BSTS_PTR(BSTS_Core_Spawn_Request, arg);
  BValue error = (BValue)0;
  int status = bsts_core_prepare_command(request, get_struct_index(request->args, 0));
  if (status < 0)
  {
    error = bsts_ioerror_from_uv(status, "building process arguments");
  }
  else if (bsts_core_decode_stdio_config(get_struct_index(request->args, 1), request, &error))
  {
    status = bsts_core_launch(request);
    if (status < 0)
      error = bsts_ioerror_from_uv(status, "spawning process");
  }
  else
  {
    status = UV_EINVAL;
  }
  bsts_core_spawn_close_child_pipe_ends(request);
  bsts_core_free_spawn_request_strings(request);
  if (status < 0)
  {
    bsts_core_spawn_close_parent_pipe_ends(request);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        error ? error : bsts_ioerror_from_uv(status, "spawning process"));
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_core_process_spawn_result(request));
}

// Hand off the launched pid to the loop before resuming spawn. The worker
// is available for another launch while the earlier child is still running.
// If the child is still running, an explicit wait parks a separate
// continuation until the watcher records exit.
//
// The loop accepts the launch here, so the run owns the child and the
// parent end of each Pipe from this point, before the result is offered to
// the fiber. A fiber canceled during the launch drops the SpawnResult, and
// run teardown then stops the child and closes the pipes.
static void bsts_core_spawn_complete(BSTS_Prog_Suspended *suspended, BValue result)
{
  BSTS_Core_Spawn_Request *request =
      BSTS_PTR(BSTS_Core_Spawn_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  if (get_variant(result) == 0)
  {
    BSTS_Core_Run *run = bsts_core_run(suspended);
    BSTS_Core_Process *process = request->process;
    for (int i = 0; i < 3; i++)
    {
      if (request->pipe_parent_handles[i] != NULL)
        bsts_core_own_handle(run, request->pipe_parent_handles[i]);
    }
    process->watch->pid = request->pid;
    uv_ref((uv_handle_t *)&process->watch->timer);
    bsts_core_own_process(run, process);
    bsts_child_watch_refresh(process->watch);
  }
  else
  {
    if (request->process->watch != NULL)
    {
      bsts_child_watch_close(request->process->watch);
      request->process->watch = NULL;
    }
    bsts_core_process_release_borrows(request->process);
  }
  bsts_Bosatsu_Prog_suspended_result(suspended, result);
}

static BValue bsts_core_spawn_reserve_borrows(
    BSTS_Prog_Suspended *suspended, BSTS_Core_Spawn_Request *request)
{
  BValue stdio = get_struct_index(request->args, 1);
  for (int i = 0; i < 3; i++)
  {
    BValue mode = get_struct_index(stdio, i);
    if (get_variant_tagless(mode, 3) != 3) // UseHandle
      continue;
    BSTS_Core_Handle *h = bsts_core_unbox_handle(get_tagless_index(mode, 0));
    if (h->closed || h->close_waiters != NULL || (i == 0 ? !h->readable : !h->writable))
      return bsts_ioerror_bad_fd("invalid handle for process stdio");
    bsts_core_bind_handle(suspended, h);
    BSTS_Core_Handle_State *state = h->state;
    _Bool owned = 0;
    for (int prior = 0; prior < i; prior++)
      owned |= request->process->borrows[prior] == state;
    if (owned)
      continue;
    if (state->borrowed || state->reader || state->writer)
      return bsts_core_busy_error();
    state->borrowed = 1;
    request->process->borrows[i] = state;
  }
  return (BValue)0;
}

static int bsts_core_spawn_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Spawn_Request *request =
      BSTS_PTR(BSTS_Core_Spawn_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  BValue borrow_error = bsts_core_spawn_reserve_borrows(suspended, request);
  if (borrow_error)
  {
    bsts_core_spawn_complete(suspended, bsts_glob_Bosatsu_l_Prog_l_raise__error(borrow_error));
    return 0;
  }
  int status = bsts_child_watch_new(bsts_Bosatsu_Prog_suspended_loop(suspended), request->process,
      bsts_core_process_exited, &request->process->watch);
  if (status == 0)
  {
    // The watcher holds the loop open only for a child that exists. Until
    // the launch is accepted the worker pool does that. A halted run never
    // starts a queued launch, and its loop must still end.
    uv_unref((uv_handle_t *)&request->process->watch->timer);
    status = bsts_Bosatsu_Prog_suspended_submit_io(
        suspended, bsts_core_spawn_work, bsts_core_io_worker_error, bsts_core_spawn_complete);
  }
  if (status < 0)
    bsts_core_spawn_complete(suspended, bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(status, "starting process launch")));
  return 0;
}

static BValue bsts_core_spawn_effect(BValue pair)
{
  BSTS_Core_Spawn_Request *request = GC_malloc(sizeof(*request));
  BSTS_Core_Process *process = GC_malloc(sizeof(*process));
  if (request == NULL || process == NULL)
  {
    perror("GC_malloc failure in bsts_core_spawn_effect");
    abort();
  }
  memset(request, 0, sizeof(*request));
  memset(process, 0, sizeof(*process));
  request->args = pair;
  request->process = process;
  process->magic = BSTS_CORE_PROCESS_MAGIC;
  for (int i = 0; i < 3; i++)
  {
    request->stdio_fds[i] = -1;
    request->pipe_parent_fds[i] = -1;
    request->pipe_child_fds[i] = -1;
    request->stdio_results[i] = bsts_option_none();
  }
  return bsts_Bosatsu_Prog_suspend(BSTS_VALUE_FROM_PTR(request), bsts_core_spawn_start);
}

// RunError and FailureReason tags in Bosatsu/IO/Core.
enum
{
  BSTS_RUN_StartFailed = 0,
  BSTS_RUN_RunFailed = 1
};

enum
{
  BSTS_CAPTURE_DeadlineExpired = 0,
  BSTS_CAPTURE_IdleExpired = 1,
  BSTS_CAPTURE_OutputLimitExceeded = 2,
  BSTS_CAPTURE_CommunicationFailed = 3
};

// A suspended capture owns its process, pipes and timer until the last
// close callback. No callback blocks the Prog loop waiting for another pipe.
typedef struct
{
  uint8_t *data;
  int size;
  int capacity;
} BSTS_Capture_Buffer;

typedef struct
{
  BSTS_Prog_Suspended *suspended;
  BValue args;
  BSTS_Child_Watch *watch;
  pid_t pid;
  uv_timer_t timer;
  uv_pipe_t outputs[2];
  uv_file output_fds[2];
  uv_poll_t writer;
  int input_fd;
  // How much of the input has been sent. It counts up to the length of a
  // Bytes value, which can pass INT_MAX.
  size_t sent;
  int handles;
  int started;
  int exited;
  int failed;
  BValue status;
  BValue failure;
  uint64_t start;
  uint64_t progress;
  uint64_t total;
  uint64_t idle;
  uint64_t grace;
  int remaining;
  BSTS_Capture_Buffer buffers[2];
  char scratch[16384];
} BSTS_Capture;

static BValue bsts_capture_bytes(BSTS_Capture_Buffer *buf)
{
  return buf->size ? bsts_bytes_wrap(buf->data, (size_t)buf->size) : bsts_bytes_empty();
}

static void bsts_capture_closed(uv_handle_t *handle);

static void bsts_capture_handle_done(BSTS_Capture *c)
{
  // The timer is always the first handle opened and last one closed.
  if (--c->handles == 1)
  {
    uv_close((uv_handle_t *)&c->timer, bsts_capture_closed);
    return;
  }
  if (c->handles != 0)
    return;

  if (!c->started)
  {
    bsts_Bosatsu_Prog_suspended_error(c->suspended, alloc_enum1(BSTS_RUN_StartFailed, c->failure));
    return;
  }
  BValue out = bsts_capture_bytes(&c->buffers[0]);
  BValue err = bsts_capture_bytes(&c->buffers[1]);
  if (c->failed)
  {
    BValue partial = alloc_struct3(c->status ? bsts_option_some(c->status) : bsts_option_none(), out, err);
    bsts_Bosatsu_Prog_suspended_error(c->suspended, alloc_enum2(BSTS_RUN_RunFailed, c->failure, partial));
  }
  else
    bsts_Bosatsu_Prog_suspended_success(c->suspended, alloc_struct3(c->status, out, err));
}

static void bsts_capture_closed(uv_handle_t *handle)
{
  BSTS_Capture *c = handle->data;
  if (handle == (uv_handle_t *)&c->writer)
  {
    bsts_core_close_fd_if_open(&c->input_fd);
  }
  bsts_capture_handle_done(c);
}

static void bsts_capture_close_io(BSTS_Capture *c)
{
  for (int i = 0; i < 2; i++)
  {
    uv_handle_t *pipe = (uv_handle_t *)&c->outputs[i];
    if (pipe->data && !uv_is_closing(pipe))
      uv_close(pipe, bsts_capture_closed);
  }
  uv_handle_t *writer = (uv_handle_t *)&c->writer;
  if (writer->data && !uv_is_closing(writer))
    uv_close(writer, bsts_capture_closed);
}

static void bsts_capture_kill(uv_timer_t *timer)
{
  BSTS_Capture *c = timer->data;
  if (!c->exited)
    uv_kill(c->watch->pid, SIGKILL);
}

static void bsts_capture_fail(BSTS_Capture *c, BValue reason)
{
  if (c->failed)
    return;
  c->failed = 1;
  c->failure = reason;
  uv_timer_stop(&c->timer);
  bsts_capture_close_io(c);
  if (!c->exited)
  {
    uv_kill(c->watch->pid, SIGTERM);
    if (!c->grace || uv_timer_start(&c->timer, bsts_capture_kill, c->grace, 0) < 0)
      bsts_capture_kill(&c->timer);
  }
}

static void bsts_capture_io_error(BSTS_Capture *c, int rc)
{
  BValue error = bsts_ioerror_from_uv(rc, "communicating with child");
  bsts_capture_fail(c, alloc_tagless1(error));
}

static void bsts_capture_timeout(uv_timer_t *timer)
{
  BSTS_Capture *c = timer->data;
  uint64_t now = uv_now(timer->loop);
  uint64_t elapsed = now - c->start;
  uint64_t silent = now - c->progress;
  if (elapsed >= c->total)
    bsts_capture_fail(c, alloc_enum0(BSTS_CAPTURE_DeadlineExpired));
  else if (silent >= c->idle)
    bsts_capture_fail(c, alloc_enum0(BSTS_CAPTURE_IdleExpired));
  else
  {
    // Recent output may have moved the idle deadline since we armed it.
    uint64_t next = c->total - elapsed;
    if (c->idle - silent < next)
      next = c->idle - silent;
    int rc = uv_timer_start(timer, bsts_capture_timeout, next, 0);
    if (rc < 0)
      bsts_capture_io_error(c, rc);
  }
}

static void bsts_capture_exit(void *owner, int error, int status)
{
  BSTS_Capture *c = owner;
  c->watch = NULL;
  c->exited = 1;
  if (error < 0)
  {
    bsts_capture_io_error(c, error);
  }
  else
  {
    int exit_status = WIFEXITED(status) ? WEXITSTATUS(status) : 0;
    int signal_number = WIFSIGNALED(status) ? WTERMSIG(status) : 0;
    c->status = bsts_core_exit_code(exit_status, signal_number);
  }
  bsts_capture_handle_done(c);
}

static void bsts_capture_alloc(uv_handle_t *handle, size_t suggested, uv_buf_t *buf)
{
  (void)suggested;
  BSTS_Capture *c = handle->data;
  *buf = uv_buf_init(c->scratch, sizeof(c->scratch));
}

static void bsts_capture_read(uv_stream_t *stream, ssize_t count, const uv_buf_t *buf)
{
  BSTS_Capture *c = stream->data;
  if (count == UV_EOF)
    uv_close((uv_handle_t *)stream, bsts_capture_closed);
  else if (count < 0)
    bsts_capture_io_error(c, (int)count);
  else if (count > 0)
  {
    c->progress = uv_now(stream->loop);
    BSTS_Capture_Buffer *dest = &c->buffers[stream == (uv_stream_t *)&c->outputs[1]];
    int keep = count > c->remaining ? c->remaining : (int)count;
    int needed = dest->size + keep;
    if (needed > dest->capacity)
    {
      int capacity = dest->capacity > INT_MAX / 2 ? INT_MAX : 2 * dest->capacity;
      if (capacity < needed)
        capacity = needed;
      uint8_t *data = GC_malloc_atomic(BSTS_BUFFER_BYTES(capacity));
      if (!data)
      {
        bsts_capture_io_error(c, UV_ENOMEM);
        return;
      }
      if (dest->size)
        memcpy(data, dest->data, (size_t)dest->size);
      dest->data = data;
      dest->capacity = capacity;
    }
    if (keep)
      memcpy(dest->data + dest->size, buf->base, (size_t)keep);
    dest->size = needed;
    c->remaining -= keep;
    if (count > keep)
      bsts_capture_fail(c, alloc_enum0(BSTS_CAPTURE_OutputLimitExceeded));
  }
}

static size_t bsts_capture_input_len(BValue bytes)
{
  return bsts_bytes_view(&bytes).len;
}

// A nonblocking socketpair lets us suppress SIGPIPE per write. This
// also avoids invoking an embedding application's custom signal handler.
static void bsts_capture_write(uv_poll_t *poll, int status, int events)
{
  (void)events;
  BSTS_Capture *c = poll->data;
  if (status < 0)
  {
    bsts_capture_io_error(c, status);
    return;
  }
  // The view is taken from this copy of the word on every call: a short
  // Bytes is an immediate whose bytes are in the word itself.
  BValue input = bsts_option_get(get_struct_index(c->args, 1));
  BSTS_Bytes bytes = bsts_bytes_view(&input);
  ssize_t sent = send(c->input_fd, bytes.data + c->sent,
                      bytes.len - c->sent, MSG_NOSIGNAL);
  if (sent < 0)
  {
    if (errno != EAGAIN && errno != EWOULDBLOCK && errno != EINTR)
      bsts_capture_io_error(c, uv_translate_sys_error(errno));
    return;
  }
  c->sent += (size_t)sent;
  if (c->sent == bytes.len)
    uv_close((uv_handle_t *)poll, bsts_capture_closed);
}

static uint64_t bsts_capture_limit(BValue option)
{
  return get_variant_tagless(option, 1) ? bsts_timeout_millis_from_nanos_value(bsts_option_get(option)) : UINT64_MAX;
}

static BValue bsts_capture_launch(BValue arg)
{
  BSTS_Capture *c = BSTS_PTR(BSTS_Capture, arg);
  BSTS_Core_Spawn_Request command = {0};
  int rc = bsts_core_prepare_command(&command, get_struct_index(c->args, 0));
  int child_fds[3] = {-1, -1, -1};
  for (int i = 0; i < 2 && rc == 0; i++)
  {
    int fds[2];
    if (bsts_core_pipe_cloexec(fds) < 0)
    {
      rc = uv_translate_sys_error(errno);
      break;
    }
    c->output_fds[i] = fds[0];
    child_fds[i + 1] = fds[1];
  }

  BValue input = get_struct_index(c->args, 1);
  if (rc == 0 && get_variant_tagless(input, 1) && bsts_capture_input_len(bsts_option_get(input)))
  {
    uv_os_sock_t fds[2];
    rc = uv_socketpair(SOCK_STREAM, 0, fds, UV_NONBLOCK_PIPE, 0);
    if (rc == 0)
    {
      c->input_fd = fds[0];
      child_fds[0] = fds[1];
    }
  }
  if (rc == 0)
  {
    for (int i = 0; i < 3; i++)
    {
      command.stdio_flags[i] = child_fds[i] < 0 ? UV_IGNORE : UV_INHERIT_FD;
      command.stdio_fds[i] = child_fds[i];
    }
    rc = bsts_core_launch(&command);
  }
  for (int i = 0; i < 3; i++)
    bsts_core_close_fd_if_open(&child_fds[i]);
  bsts_core_free_spawn_request_strings(&command);

  if (rc < 0)
  {
    bsts_core_close_fd_if_open(&c->input_fd);
    bsts_core_close_fd_if_open(&c->output_fds[0]);
    bsts_core_close_fd_if_open(&c->output_fds[1]);
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_from_uv(rc, "spawning process"));
  }
  c->pid = command.pid;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static void bsts_capture_launch_complete(BSTS_Prog_Suspended *suspended, BValue result)
{
  BSTS_Capture *c = BSTS_PTR(BSTS_Capture, bsts_Bosatsu_Prog_suspended_request(suspended));
  if (get_variant(result) != 0)
  {
    c->failure = get_enum_index(result, 0);
    if (c->watch != NULL)
    {
      bsts_child_watch_close(c->watch);
      c->watch = NULL;
      bsts_capture_handle_done(c);
    }
    else if (c->handles != 0)
    {
      uv_close((uv_handle_t *)&c->timer, bsts_capture_closed);
    }
    else
    {
      bsts_Bosatsu_Prog_suspended_error(suspended, alloc_enum1(BSTS_RUN_StartFailed, c->failure));
    }
    return;
  }

  c->watch->pid = c->pid;
  c->started = 1;
  uv_loop_t *loop = bsts_Bosatsu_Prog_suspended_loop(suspended);
  int rc = 0;
  for (int i = 0; i < 2 && rc == 0; i++)
  {
    rc = uv_pipe_init(loop, &c->outputs[i], 0);
    if (rc < 0)
      break;
    c->outputs[i].data = c;
    c->handles++;
    rc = uv_pipe_open(&c->outputs[i], c->output_fds[i]);
    if (rc == 0)
    {
      c->output_fds[i] = -1;
      rc = uv_read_start((uv_stream_t *)&c->outputs[i], bsts_capture_alloc, bsts_capture_read);
    }
  }
  if (rc == 0 && c->input_fd >= 0)
  {
    rc = uv_poll_init_socket(loop, &c->writer, c->input_fd);
    if (rc == 0)
    {
      c->writer.data = c;
      c->handles++;
      rc = uv_poll_start(&c->writer, UV_WRITABLE, bsts_capture_write);
    }
  }
  if (rc < 0)
  {
    // These private pipe and socket ends have no synchronous flush on close.
    if (c->writer.data == NULL)
      bsts_core_close_fd_if_open(&c->input_fd);
    bsts_core_close_fd_if_open(&c->output_fds[0]);
    bsts_core_close_fd_if_open(&c->output_fds[1]);
    bsts_capture_io_error(c, rc);
  }
  else if (c->total != UINT64_MAX || c->idle != UINT64_MAX)
  {
    uv_update_time(loop);
    bsts_capture_timeout(&c->timer);
  }
}

static int bsts_capture_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Capture *c = BSTS_PTR(BSTS_Capture, bsts_Bosatsu_Prog_suspended_request(suspended));
  uv_loop_t *loop = bsts_Bosatsu_Prog_suspended_loop(suspended);
  c->suspended = suspended;
  uv_update_time(loop);
  c->start = c->progress = uv_now(loop);
  BValue limits = get_struct_index(c->args, 2);
  c->total = bsts_capture_limit(get_struct_index(limits, 0));
  c->idle = bsts_capture_limit(get_struct_index(limits, 1));
  c->grace = bsts_timeout_millis_from_nanos_value(get_struct_index(limits, 2));
  c->remaining = bsts_integer_to_int32(get_struct_index(limits, 3));

  int rc = uv_timer_init(loop, &c->timer);
  if (rc == 0)
  {
    c->timer.data = c;
    c->handles++;
    rc = bsts_child_watch_new(loop, c, bsts_capture_exit, &c->watch);
  }
  if (rc == 0)
  {
    c->handles++;
    rc = bsts_Bosatsu_Prog_suspended_submit_io(
        suspended, bsts_capture_launch, bsts_core_io_worker_error, bsts_capture_launch_complete);
  }
  if (rc < 0)
    bsts_capture_launch_complete(suspended, bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(rc, "starting capture launch")));
  return 0;
}

static BValue bsts_capture_effect(BValue args)
{
  BSTS_Capture *c = GC_malloc(sizeof(BSTS_Capture));
  if (c == NULL)
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        alloc_enum1(BSTS_RUN_StartFailed, bsts_ioerror_from_uv(UV_ENOMEM, "allocating capture")));
  memset(c, 0, sizeof(*c));
  c->args = args;
  c->input_fd = -1;
  c->output_fds[0] = -1;
  c->output_fds[1] = -1;
  return bsts_Bosatsu_Prog_suspend(BSTS_VALUE_FROM_PTR(c), bsts_capture_start);
}

BValue bsts_glob_Bosatsu_l_IO_l_Process_l_native__capture__prepared(BValue cmd, BValue input, BValue limits)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_capture_effect);
  return bsts_prog_effect(alloc_struct3(cmd, input, limits), &effect);
}

static void bsts_core_wait_timeout_timer_cb(uv_timer_t *timer)
{
  BSTS_Core_Wait_Request *request = timer->data;
  bsts_child_watch_refresh(request->process->watch);
  if (request->process != NULL)
    bsts_core_wait_request_finish(request, 0, bsts_option_none());
}

static void bsts_core_wait_cancel(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Wait_Request *request =
      BSTS_PTR(BSTS_Core_Wait_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  request->interrupted = 1;
  bsts_core_wait_request_finish(request, 1, bsts_ioerror_from_uv(UV_EINTR, "waiting for process exit"));
}

static int bsts_core_wait_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Wait_Request *request =
      BSTS_PTR(BSTS_Core_Wait_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  request->suspended = suspended;
  BSTS_Core_Process *process = request->process;
  bsts_child_watch_refresh(process->watch);
  if (process->exited)
  {
    BValue result = process->exit_error < 0
        ? bsts_ioerror_from_uv(process->exit_error, "waiting for process exit")
        : request->timeout_millis ? bsts_core_process_exit_option(process) : bsts_core_process_exit_value(process);
    bsts_core_wait_request_finish(request, process->exit_error < 0, result);
    return 0;
  }
  if (request->timeout_millis)
  {
    int status = uv_timer_init(bsts_Bosatsu_Prog_suspended_loop(suspended), &request->timer);
    if (status == 0)
    {
      request->has_timer = 1;
      request->timer.data = request;
      uv_update_time(request->timer.loop);
      status = uv_timer_start(&request->timer, bsts_core_wait_timeout_timer_cb, request->timeout_millis, 0);
    }
    if (status != 0)
    {
      bsts_core_wait_request_finish(
          request, 1, bsts_ioerror_from_uv(status, "starting process wait timeout timer"));
      return 0;
    }
  }
  bsts_core_wait_link(request);
  bsts_Bosatsu_Prog_suspended_on_cancel(suspended, bsts_core_wait_cancel);
  return 0;
}

static BValue bsts_core_wait_suspend(BSTS_Core_Process *process, uint64_t timeout)
{
  BSTS_Core_Wait_Request *request = GC_malloc(sizeof(*request));
  if (request == NULL)
    abort();
  request->process = process;
  request->timeout_millis = timeout;
  return bsts_Bosatsu_Prog_suspend(BSTS_VALUE_FROM_PTR(request), bsts_core_wait_start);
}

static BValue bsts_core_wait_effect(BValue process)
{
  BSTS_Core_Process *state = bsts_core_unbox_process(process);
  if (state == NULL)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_bad_fd("waiting on invalid process"));
  }
  return bsts_core_wait_suspend(state, 0);
}

static BValue bsts_core_poll_effect(BValue process)
{
  BSTS_Core_Process *process_state = bsts_core_unbox_process(process);
  if (process_state == NULL)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("polling invalid process"));
  }

  bsts_child_watch_refresh(process_state->watch);
  if (process_state->exit_error < 0)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(process_state->exit_error, "waiting for process exit"));
  }

  BValue result = process_state->exited
      ? bsts_core_process_exit_option(process_state)
      : bsts_option_none();
  GC_reachable_here(process);
  return bsts_glob_Bosatsu_l_Prog_l_pure(result);
}

static BValue bsts_core_stop_process_effect(BValue args2)
{
  BValue process = get_struct_index(args2, 0);
  BValue signal_value = get_struct_index(args2, 1);
  BSTS_Core_Process *process_state = bsts_core_unbox_process(process);
  if (process_state == NULL)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("stopping invalid process"));
  }

  bsts_child_watch_refresh(process_state->watch);
  if (process_state->exit_error < 0)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(process_state->exit_error, "waiting for process exit"));
  }

  if (process_state->exited)
  {
    GC_reachable_here(args2);
    return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_core_already_exited());
  }

  int signal_number = (int)bsts_integer_to_low_uint64(signal_value);
  int kill_result = uv_kill(process_state->watch->pid, signal_number);
  GC_reachable_here(args2);
  if (kill_result != 0)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(kill_result, "stopping process"));
  }

  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_core_stop_sent());
}

static BValue bsts_core_wait_timeout_effect(BValue args2)
{
  BValue process = get_struct_index(args2, 0);
  BSTS_Core_Process *state = bsts_core_unbox_process(process);
  if (state == NULL)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_bad_fd("waiting with timeout on invalid process"));
  }
  BValue duration = get_struct_index(args2, 1);
  if (bsts_integer_cmp(duration, bsts_integer_from_int(0)) <= 0)
    return bsts_core_poll_effect(process);
  return bsts_core_wait_suspend(state, bsts_timeout_millis_from_nanos_value(duration));
}

static BValue bsts_core_now_wall_effect(BValue unit)
{
  (void)unit;
  uv_timeval64_t tv;
  int time_result = uv_gettimeofday(&tv);
  if (time_result != 0)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(time_result, "reading wall clock"));
  }

  BValue sec_i = bsts_integer_from_int64((int64_t)tv.tv_sec);
  BValue billion = bsts_integer_from_int(1000000000);
  BValue nsec_i = bsts_integer_from_int64((int64_t)tv.tv_usec * 1000);
  BValue nanos = bsts_integer_add(bsts_integer_times(sec_i, billion), nsec_i);
  return bsts_glob_Bosatsu_l_Prog_l_pure(nanos);
}

static BValue bsts_core_now_mono_effect(BValue unit)
{
  (void)unit;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_uint64(uv_hrtime()));
}

// Bosatsu/IO/System. These are direct effects: each is one host call that
// returns at once, so none goes through the IO worker.

// uv_cwd and uv_os_homedir fill a caller's buffer. When it is too small
// they return UV_ENOBUFS and set *size to the size to bring, counting the
// NUL.
typedef int (*BSTS_Core_Text_Query)(char *buffer, size_t *size);

// Runs query into `stack`, or into a heap buffer when the answer is longer.
// On success returns 0 and sets *text, which the caller frees when it is not
// `stack`. Otherwise returns libuv's error.
static int bsts_core_text_query(BSTS_Core_Text_Query query, char *stack, size_t stack_size, char **text)
{
  size_t size = stack_size;
  int rc = query(stack, &size);
  if (rc == 0)
  {
    *text = stack;
    return 0;
  }
  if (rc != UV_ENOBUFS)
  {
    return rc;
  }

  char *heap = (char *)malloc(size);
  if (!heap)
  {
    return UV_ENOMEM;
  }
  rc = query(heap, &size);
  if (rc != 0)
  {
    free(heap);
    return rc;
  }
  *text = heap;
  return 0;
}

static BValue bsts_core_working_dir_effect(BValue unit)
{
  (void)unit;
  char stack[1024];
  char *dir;
  int rc = bsts_core_text_query(uv_cwd, stack, sizeof(stack), &dir);
  if (rc != 0)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_from_uv(rc, "working_dir"));
  }
  BValue path = bsts_path_from_cstr(dir);
  if (dir != stack)
  {
    free(dir);
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(path);
}

// A home directory is an absolute path. NULL is an account that has none.
static BValue bsts_core_home_option(const char *home)
{
  return (home != NULL && home[0] == '/')
      ? bsts_option_some(bsts_path_from_cstr(home))
      : bsts_option_none();
}

// uv_os_homedir answers $HOME whenever it is set, even to nothing, and the
// account database otherwise. An empty $HOME counts as unset on every
// backend, so that case asks the database here.
static BValue bsts_core_home_dir_effect(BValue unit)
{
  (void)unit;
  char stack[1024];
  char *home;
  int rc = bsts_core_text_query(uv_os_homedir, stack, sizeof(stack), &home);
  BValue result = bsts_option_none();
  if (rc == 0)
  {
    _Bool empty = home[0] == '\0';
    if (!empty)
    {
      result = bsts_core_home_option(home);
    }
    if (home != stack)
    {
      free(home);
    }
    if (empty)
    {
      uv_passwd_t account;
      rc = uv_os_get_passwd(&account);
      if (rc == 0)
      {
        result = bsts_core_home_option(account.homedir);
        uv_os_free_passwd(&account);
      }
    }
  }

  // An account with no entry in the database has no home directory.
  if (rc == UV_ENOENT)
  {
    return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_option_none());
  }
  if (rc != 0)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_from_uv(rc, "home_dir"));
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(result);
}

static BValue bsts_core_hostname_effect(BValue unit)
{
  (void)unit;
  // No host name is longer, so UV_ENOBUFS cannot happen.
  char name[UV_MAXHOSTNAMESIZE];
  size_t size = sizeof(name);
  int rc = uv_os_gethostname(name, &size);
  if (rc != 0)
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_from_uv(rc, "hostname"));
  }
  if (!bsts_utf8_is_valid(name, size))
  {
    return bsts_glob_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_utf8("hostname: name is not UTF-8"));
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_string_from_utf8_bytes_copy(size, name));
}

static BValue bsts_core_process_id_effect(BValue unit)
{
  (void)unit;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int64((int64_t)uv_os_getpid()));
}

static BValue bsts_core_available_parallelism_effect(BValue unit)
{
  (void)unit;
  return bsts_glob_Bosatsu_l_Prog_l_pure(
      bsts_integer_from_uint64(bsts_Bosatsu_Prog_available_cpus()));
}

static BValue bsts_core_native_platform_effect(BValue unit)
{
  (void)unit;
  uv_utsname_t names;
  // This effect cannot fail by its type. A host that will not name itself
  // gets empty names, which Bosatsu/IO/System reports as OtherOs("") and
  // OtherArch("").
  if (uv_os_uname(&names) != 0)
  {
    names.sysname[0] = '\0';
    names.machine[0] = '\0';
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(alloc_struct2(
      bsts_string_from_utf8_lossy(strlen(names.sysname), names.sysname),
      bsts_string_from_utf8_lossy(strlen(names.machine), names.machine)));
}

// Bosatsu/IO/Terminal. isatty and the window size ioctl ask the kernel
// about the descriptor the handle already has and return at once, so both
// are direct effects. uv_tty_get_winsize needs a uv_tty_t, and making one
// reopens the terminal and changes its mode.
//
// A direct effect does not pass the gate that bsts_core_io_handle_effect
// keeps, so each checks for a close in flight itself: the worker may have
// released the descriptor already, and its number can name another file.
static _Bool bsts_core_terminal_handle_gone(BSTS_Core_Handle *h)
{
  return h->closed || h->close_waiters != NULL;
}

static BValue bsts_core_is_terminal_effect(BValue value)
{
  BSTS_Core_Handle *h = bsts_core_unbox_handle(value);
  if (bsts_core_terminal_handle_gone(h)) return file_error(EBADF, "is_terminal");
  // Every failure of isatty is "not a terminal". That includes a standard
  // descriptor the process was started without, as on the other backends.
  return file_ok(bsts_bool(isatty(h->file) ? 1 : 0));
}

static BValue bsts_core_terminal_size_effect(BValue value)
{
  BSTS_Core_Handle *h = bsts_core_unbox_handle(value);
  if (bsts_core_terminal_handle_gone(h)) return file_error(EBADF, "terminal_size");
  struct winsize size;
  // As in is_terminal: a failure means the handle is not a terminal.
  if (ioctl(h->file, TIOCGWINSZ, &size) < 0) return file_ok(bsts_option_none());
  // A terminal can report zero for either, which is no size.
  if (size.ws_col == 0 || size.ws_row == 0) return file_ok(bsts_option_none());
  return file_ok(bsts_option_some(alloc_struct2(
      bsts_integer_from_int((int)size.ws_col),
      bsts_integer_from_int((int)size.ws_row))));
}

static uint64_t bsts_timeout_millis_from_nanos_value(BValue nanos_value)
{
  BValue zero = bsts_integer_from_int(0);
  if (bsts_integer_cmp(nanos_value, zero) <= 0)
  {
    return 0ULL;
  }

  BValue divmod = bsts_integer_div_mod(
      nanos_value,
      bsts_integer_from_int(1000000));
  BValue millis_value = get_struct_index(divmod, 0);
  BValue nanos_remainder = get_struct_index(divmod, 1);
  static BValue max_millis_value = 0;
  if (max_millis_value == 0)
  {
    max_millis_value = bsts_integer_from_uint64(UINT64_MAX);
  }

  if (bsts_integer_cmp(millis_value, max_millis_value) > 0)
  {
    return UINT64_MAX;
  }

  uint64_t millis = bsts_integer_to_low_uint64(millis_value);
  if (!bsts_integer_is_zero(nanos_remainder))
  {
    if (millis == UINT64_MAX)
    {
      return UINT64_MAX;
    }
    millis += 1ULL;
  }
  return millis;
}

static void bsts_core_sleep_close_cb(uv_handle_t *handle)
{
  BSTS_Core_Sleep_Request *request = (BSTS_Core_Sleep_Request *)handle->data;
  if (request->fault != 0)
    bsts_Bosatsu_Prog_suspended_fault(request->suspended, request->fault);
  else
    bsts_Bosatsu_Prog_suspended_success(request->suspended, bsts_unit_value());
}

// Withdrawal and timer expiry both publish unit after the handle closes.
// A canceled fiber discards it as it starts unwinding.
static void bsts_core_sleep_close(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Sleep_Request *request =
      BSTS_PTR(BSTS_Core_Sleep_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  bsts_Bosatsu_Prog_suspended_on_cancel(suspended, NULL);
  uv_close((uv_handle_t *)&request->timer, bsts_core_sleep_close_cb);
}

static void bsts_core_sleep_timer_cb(uv_timer_t *timer);

static void bsts_core_sleep_arm(BSTS_Core_Sleep_Request *request)
{
  // Limit each wait to a day so the elapsed nanoseconds always fit in
  // the host clock. Keep the full duration in a rooted Bosatsu Int.
  uint64_t millis = bsts_timeout_millis_from_nanos_value(request->remaining_nanos);
  if (millis > 86400000)
    millis = 86400000;
  request->fault = uv_timer_start(&request->timer, bsts_core_sleep_timer_cb, millis, 0);
  if (request->fault != 0)
    bsts_core_sleep_close(request->suspended);
}

static void bsts_core_sleep_timer_cb(uv_timer_t *timer)
{
  BSTS_Core_Sleep_Request *request = (BSTS_Core_Sleep_Request *)timer->data;
  // libuv uses a cached millisecond clock, so even a short wait can
  // wake early. Only the monotonic clock decides when sleep is done.
  uint64_t now = uv_hrtime();
  BValue elapsed = bsts_integer_from_uint64(now - request->started);
  if (bsts_integer_cmp(request->remaining_nanos, elapsed) <= 0)
    bsts_core_sleep_close(request->suspended);
  else
  {
    request->started = now;
    request->remaining_nanos = bsts_integer_sub(request->remaining_nanos, elapsed);
    bsts_core_sleep_arm(request);
  }
}

static int bsts_core_sleep_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Sleep_Request *request =
      BSTS_PTR(BSTS_Core_Sleep_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  int status = uv_timer_init(bsts_Bosatsu_Prog_suspended_loop(suspended), &request->timer);
  if (status != 0)
    return status;

  request->suspended = suspended;
  request->timer.data = request;
  request->started = uv_hrtime();
  bsts_Bosatsu_Prog_suspended_on_cancel_only(suspended, bsts_core_sleep_close);
  bsts_core_sleep_arm(request);
  return 0;
}

static BValue bsts_core_sleep_effect(BValue duration)
{
  BSTS_Core_Sleep_Request *request =
      (BSTS_Core_Sleep_Request *)GC_malloc(sizeof(BSTS_Core_Sleep_Request));
  if (request == NULL)
  {
    perror("GC_malloc failure in bsts_core_sleep_effect");
    abort();
  }

  request->remaining_nanos = duration;
  BValue suspended = bsts_Bosatsu_Prog_suspend(
      BSTS_VALUE_FROM_PTR(request),
      bsts_core_sleep_start);
  GC_reachable_here(duration);
  return suspended;
}

BValue bsts_glob_Bosatsu_l_IO_l_Path_l_path__sep(void)
{
#ifdef _WIN32
  static const BSTS_String sep = BSTS_STATIC_STRING_INIT(1, "\\");
#else
  static const BSTS_String sep = BSTS_STATIC_STRING_INIT(1, "/");
#endif
  return BSTS_VALUE_FROM_PTR(&sep);
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin(void)
{
  return bsts_core_make_handle(BSTS_HANDLE_STDIN, (uv_file)fileno(stdin), stdin, 1, 0, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout(void)
{
  return bsts_core_make_handle(BSTS_HANDLE_STDOUT, (uv_file)fileno(stdout), stdout, 0, 1, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_stderr(void)
{
  return bsts_core_make_handle(BSTS_HANDLE_STDERR, (uv_file)fileno(stderr), stderr, 0, 1, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(BValue h, BValue max_chars)
{
  return bsts_core_transfer(BSTS_READ_UTF8, alloc_struct2(h, max_chars));
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(BValue h, BValue s)
{
  return bsts_core_transfer(BSTS_WRITE_UTF8, alloc_struct2(h, s));
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(BValue h, BValue max_bytes)
{
  return bsts_core_transfer(BSTS_READ_BYTES, alloc_struct2(h, max_bytes));
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_write__bytes(BValue h, BValue bytes)
{
  return bsts_core_transfer(BSTS_WRITE_BYTES, alloc_struct2(h, bytes));
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(BValue h, BValue chunk_size)
{
  return bsts_core_transfer(BSTS_READ_ALL_BYTES, alloc_struct2(h, chunk_size));
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_copy__bytes(BValue src, BValue dst, BValue chunk_size, BValue max_total)
{
  return bsts_core_transfer(BSTS_COPY_BYTES, alloc_struct4(src, dst, chunk_size, max_total));
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_flush(BValue h)
{
  return bsts_core_io_handle_effect(h, bsts_core_flush_effect, h, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_Handle_l_close(BValue h)
{
  return bsts_core_io_handle_effect(h, bsts_core_close_effect, h, 1);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(BValue a, BValue b)
{
  return bsts_core_open_effect(alloc_struct2(a, b), bsts_core_open_file_effect, bsts_core_opened_handle);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file__follow(BValue a, BValue b)
{
  return bsts_core_open_effect(alloc_struct2(a, b), bsts_core_open_file_follow_effect, bsts_core_opened_handle);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__open__at(BValue a, BValue b, BValue c)
{
  return bsts_core_open_effect(alloc_struct3(a, b, c), bsts_core_open_at_effect, bsts_core_opened_handle);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__stat(BValue a)
{
  return bsts_core_io_effect(a, bsts_core_stat_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__stat__at(BValue a, BValue b)
{
  return bsts_core_io_effect(alloc_struct2(a, b), bsts_core_stat_at_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_canonicalize(BValue a)
{
  return bsts_core_io_effect(a, bsts_core_canonicalize_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_set__mtime(BValue a, BValue b)
{
  return bsts_core_io_handle_effect(alloc_struct2(a, b), bsts_core_set_mtime_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__set__mtime__at(BValue a, BValue b, BValue c)
{
  return bsts_core_io_handle_effect(alloc_struct3(a, b, c), bsts_core_set_mtime_at_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__create__hard__link(BValue a, BValue b)
{
  return bsts_core_io_effect(alloc_struct2(a, b), bsts_core_create_hard_link_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__create__hard__link__at(BValue a, BValue b, BValue c, BValue d)
{
  return bsts_core_io_effect(alloc_struct4(a, b, c, d), bsts_core_create_hard_link_at_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__create__symlink(BValue a, BValue b)
{
  return bsts_core_io_effect(alloc_struct2(a, b), bsts_core_create_symlink_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__create__symlink__at(BValue a, BValue b, BValue c)
{
  return bsts_core_io_handle_effect(alloc_struct3(a, b, c), bsts_core_create_symlink_at_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__read__link(BValue a)
{
  return bsts_core_io_effect(a, bsts_core_read_link_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__read__link__at(BValue a, BValue b)
{
  return bsts_core_io_handle_effect(alloc_struct2(a, b), bsts_core_read_link_at_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_stat__handle(BValue a)
{
  return bsts_core_io_handle_effect(a, bsts_core_stat_handle_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_same__file(BValue a, BValue b)
{
  return bsts_core_io_effect(alloc_struct2(a, b), bsts_core_same_file_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_set__mode(BValue a, BValue b)
{
  return bsts_core_io_handle_effect(alloc_struct2(a, b), bsts_core_set_mode_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_seek(BValue a, BValue b)
{
  return bsts_core_io_handle_effect(alloc_struct2(a, b), bsts_core_seek_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_truncate(BValue a, BValue b)
{
  return bsts_core_io_handle_effect(alloc_struct2(a, b), bsts_core_truncate_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_sync(BValue a)
{
  return bsts_core_io_handle_effect(a, bsts_core_sync_effect, a, 0);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__open__dir(BValue a)
{
  return bsts_core_open_effect(a, bsts_core_open_dir_effect, bsts_core_opened_handle);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__open__dir__at(BValue a, BValue b)
{
  return bsts_core_open_effect(alloc_struct2(a, b), bsts_core_open_dir_at_effect, bsts_core_opened_handle);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_list__dir(BValue a)
{
  return bsts_core_io_effect(a, bsts_core_list_dir_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_list__dir__at(BValue a)
{
  return bsts_core_io_effect(a, bsts_core_list_dir_at_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__create__dir(BValue a, BValue b)
{
  return bsts_core_io_effect(alloc_struct2(a, b), bsts_core_create_dir_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__create__dir__at(BValue a, BValue b, BValue c)
{
  return bsts_core_io_effect(alloc_struct3(a, b, c), bsts_core_create_dir_at_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__remove(BValue a, BValue b)
{
  return bsts_core_io_effect(alloc_struct2(a, b), bsts_core_remove_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__remove__at(BValue a, BValue b, BValue c)
{
  return bsts_core_io_effect(alloc_struct3(a, b, c), bsts_core_remove_at_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__rename(BValue a, BValue b, BValue c)
{
  return bsts_core_io_effect(alloc_struct3(a, b, c), bsts_core_rename_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_native__rename__at(BValue a, BValue b, BValue c, BValue d, BValue e)
{
  return bsts_core_io_effect(alloc_struct5(a, b, c, d, e), bsts_core_rename_at_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_create__temp__file(BValue a, BValue b, BValue c)
{
  return bsts_core_open_effect(
      alloc_struct3(a, b, c), bsts_core_create_temp_file_effect, bsts_core_opened_temp_file);
}

BValue bsts_glob_Bosatsu_l_IO_l_File_l_create__temp__dir(BValue a, BValue b)
{
  return bsts_core_io_effect(alloc_struct2(a, b), bsts_core_create_temp_dir_effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Random_l_random__bytes(BValue count)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_random_bytes_effect);
  return bsts_prog_effect(count, &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_System_l_get__env(BValue name)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_get_env_effect);
  return bsts_prog_effect(name, &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_System_l_env__names(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_env_names_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Process_l_native__spawn__prepared(BValue cmd, BValue stdio)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_spawn_effect);
  return bsts_prog_effect(alloc_struct2(cmd, stdio), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Process_l_wait(BValue process)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_wait_effect);
  return bsts_prog_effect(process, &effect);
}

static BValue bsts_core_stop_process(BValue process, int signal_number)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_stop_process_effect);
  return bsts_prog_effect(alloc_struct2(process, bsts_integer_from_int(signal_number)), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Process_l_terminate(BValue process)
{
#ifdef SIGTERM
  int signal_number = SIGTERM;
#else
  int signal_number = 15;
#endif
  return bsts_core_stop_process(process, signal_number);
}

BValue bsts_glob_Bosatsu_l_IO_l_Process_l_kill(BValue process)
{
#ifdef SIGKILL
  int signal_number = SIGKILL;
#elif defined(SIGTERM)
  int signal_number = SIGTERM;
#else
  int signal_number = 9;
#endif
  return bsts_core_stop_process(process, signal_number);
}

BValue bsts_glob_Bosatsu_l_IO_l_Process_l_poll(BValue process)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_poll_effect);
  return bsts_prog_effect(process, &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Process_l_wait__timeout(BValue process, BValue duration)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_wait_timeout_effect);
  return bsts_prog_effect(alloc_struct2(process, duration), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Time_l_now__wall(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_now_wall_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Time_l_now__mono(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_now_mono_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(BValue duration)
{
  // Struct-1 values are represented as identity in C codegen.
  if (bsts_integer_cmp_zero(duration) <= 0)
    return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());

  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_sleep_effect);
  return bsts_prog_effect(duration, &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_System_l_working__dir(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_working_dir_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_System_l_home__dir(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_home_dir_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_System_l_hostname(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_hostname_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_System_l_process__id(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_process_id_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_System_l_available__parallelism(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_available_parallelism_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_System_l_native__platform(void)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_native_platform_effect);
  return bsts_prog_effect(bsts_unit_value(), &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Terminal_l_is__terminal(BValue h)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_is_terminal_effect);
  return bsts_prog_effect(h, &effect);
}

BValue bsts_glob_Bosatsu_l_IO_l_Terminal_l_terminal__size(BValue h)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_core_terminal_size_effect);
  return bsts_prog_effect(h, &effect);
}
