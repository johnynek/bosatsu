#include "bosatsu_ext_Bosatsu_l_IO_l_Core.h"
#include "bosatsu_ext_Bosatsu_l_IO_l_Bytes.h"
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
#include <sys/socket.h>
#include <sys/stat.h>
#include <signal.h>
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
#define BSTS_OWNER_WRITE_EXECUTE_MASK 0300
#define BSTS_UV_IO_CHUNK_MAX ((unsigned int)INT_MAX)

typedef enum
{
  BSTS_HANDLE_STDIN = 0,
  BSTS_HANDLE_STDOUT = 1,
  BSTS_HANDLE_STDERR = 2,
  BSTS_HANDLE_FILE = 3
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

typedef struct
{
  BSTS_Handle_Kind kind;
  uv_file file;
  FILE *stdio_file;
  int readable;
  int writable;
  int close_on_close;
  int closed;
  // unused for stdin: see bsts_core_utf8_pending
  BSTS_Core_Utf8_Pending utf8_pending;
} BSTS_Core_Handle;

// Each reference to stdin builds a new handle, but they all read fd 0, so
// they share one pending buffer.
static BSTS_Core_Utf8_Pending bsts_core_stdin_utf8_pending;

typedef struct
{
  uv_fs_t req;
  BSTS_Prog_Suspended *suspended;
  BSTS_Core_Handle *handle;
  BValue success;
  int mark_closed;
  char context[512];
} BSTS_Core_Fs_Request;

typedef struct
{
  uv_timer_t timer;
  BSTS_Prog_Suspended *suspended;
  uint64_t timeout_millis;
  BValue error;
  _Bool is_error;
} BSTS_Core_Sleep_Request;

#define BSTS_CORE_PROCESS_MAGIC 0x42505350u

// Wait requests link back to the owning process, and the process stores the
// currently pending request, so forward-declare the recursive request type.
typedef struct BSTS_Core_Wait_Request BSTS_Core_Wait_Request;

typedef struct BSTS_Core_Process
{
  uint32_t magic;
  uv_process_t process;
  struct BSTS_Core_Process *active_prev;
  struct BSTS_Core_Process *active_next;
  int exited;
  int exit_code;
  int term_signal;
  int close_started;
  BSTS_Core_Wait_Request *wait_request;
} BSTS_Core_Process;

static BSTS_Core_Process *bsts_core_active_processes = NULL;
static uint64_t bsts_timeout_millis_from_nanos_value(BValue nanos_value);

typedef struct
{
  BValue args;
  BSTS_Prog_Suspended *suspended;
  BSTS_Core_Process *process;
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
  BSTS_Prog_Suspended *suspended;
  uv_timer_t timer;
  uint64_t timeout_millis;
  int has_timer;
  BValue result;
  int result_is_error;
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

static BValue bsts_prog_effect1(BValue a, BValue (*fn)(BValue))
{
  return alloc_enum2(5, a, alloc_boxed_pure_fn1(fn));
}

static BValue bsts_prog_effect2(BValue a, BValue b, BValue (*fn)(BValue))
{
  return alloc_enum2(5, alloc_struct2(a, b), alloc_boxed_pure_fn1(fn));
}

static BValue bsts_prog_effect3(BValue a, BValue b, BValue c, BValue (*fn)(BValue))
{
  return alloc_enum2(5, alloc_struct3(a, b, c), alloc_boxed_pure_fn1(fn));
}

static BValue bsts_prog_effect4(BValue a, BValue b, BValue c, BValue d, BValue (*fn)(BValue))
{
  return alloc_enum2(5, alloc_struct4(a, b, c, d), alloc_boxed_pure_fn1(fn));
}

static BValue bsts_option_none(void)
{
  return alloc_enum0(0);
}

static BValue bsts_option_some(BValue v)
{
  return alloc_enum1(1, v);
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
  h->utf8_pending.len = 0;
  return BSTS_VALUE_FROM_PTR(h);
}

static BSTS_Core_Utf8_Pending *bsts_core_utf8_pending(BSTS_Core_Handle *handle)
{
  return (handle->kind == BSTS_HANDLE_STDIN)
      ? &bsts_core_stdin_utf8_pending
      : &handle->utf8_pending;
}

static void bsts_core_utf8_pending_set(BSTS_Core_Utf8_Pending *pending, const char *bytes, size_t len)
{
  // callers pass at most BSTS_CORE_UTF8_PENDING_MAX bytes
  memcpy(pending->bytes, bytes, len);
  pending->len = (unsigned char)len;
}

static void bsts_core_fs_request_resume(uv_fs_t *req)
{
  BSTS_Core_Fs_Request *request = (BSTS_Core_Fs_Request *)req->data;
  ssize_t result = req->result;
  uv_fs_req_cleanup(req);

  if (result < 0)
  {
    bsts_Bosatsu_Prog_suspended_error(
        request->suspended,
        bsts_ioerror_from_uv((int)result, request->context));
    return;
  }

  if (request->mark_closed && request->handle != NULL)
  {
    request->handle->closed = 1;
    request->handle->file = -1;
  }
  bsts_Bosatsu_Prog_suspended_success(request->suspended, request->success);
}

static ssize_t bsts_core_uv_fs_cleanup_result(uv_fs_t *req, const char *context)
{
  ssize_t result = req->result;
  uv_fs_req_cleanup(req);
  if (result < 0)
  {
    errno = -((int)result);
    (void)context;
    return -1;
  }
  return result;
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

static ssize_t bsts_core_uv_read(uv_file file, void *data, size_t len, const char *context)
{
  uv_buf_t buf = uv_buf_init((char *)data, bsts_core_uv_io_chunk_size(len));
  uv_fs_t req;
  int start = uv_fs_read(NULL, &req, file, &buf, 1, -1, NULL);
  return bsts_core_uv_fs_cleanup_start_result(start, &req, context);
}

// Reads bytes from a handle as bsts_core_uv_read does, except that the bytes
// read_utf8 held back come first, so that byte reads after read_utf8 see
// every byte. Those bytes come back alone, as a short read, so a read never
// waits for more input while it has bytes to return.
static ssize_t bsts_core_handle_read(BSTS_Core_Handle *handle, void *data, size_t len, const char *context)
{
  BSTS_Core_Utf8_Pending *pending = bsts_core_utf8_pending(handle);
  if (pending->len == 0)
  {
    return bsts_core_uv_read(handle->file, data, len, context);
  }
  size_t count = (pending->len < len) ? pending->len : len;
  memcpy(data, pending->bytes, count);
  memmove(pending->bytes, pending->bytes + count, pending->len - count);
  pending->len = (unsigned char)(pending->len - count);
  return (ssize_t)count;
}

static int bsts_core_uv_write_all(uv_file file, const void *data, size_t len, const char *context)
{
  const char *cursor = (const char *)data;
  size_t remaining = len;
  while (remaining > 0U)
  {
    uv_buf_t buf = uv_buf_init((char *)cursor, bsts_core_uv_io_chunk_size(remaining));
    uv_fs_t req;
    int start = uv_fs_write(NULL, &req, file, &buf, 1, -1, NULL);
    ssize_t wrote = bsts_core_uv_fs_cleanup_start_result(start, &req, context);
    if (wrote < 0)
    {
      return -1;
    }
    if (wrote == 0)
    {
#ifdef EIO
      errno = EIO;
#else
      errno = 0;
#endif
      return -1;
    }
    cursor += wrote;
    remaining -= (size_t)wrote;
  }
  return 0;
}

static int bsts_core_uv_fs_simple(uv_fs_t *req, const char *context)
{
  ssize_t result = bsts_core_uv_fs_cleanup_result(req, context);
  if (result < 0)
  {
    return -1;
  }
  return 0;
}

static int bsts_core_uv_stat_path(const char *path, uv_stat_t *out, int follow)
{
  uv_fs_t req;
  int start = follow
      ? uv_fs_stat(NULL, &req, path, NULL)
      : uv_fs_lstat(NULL, &req, path, NULL);
  if (start < 0)
  {
    return bsts_core_uv_fs_cleanup_start_result(start, &req, "stating path");
  }

  *out = *uv_fs_get_statbuf(&req);
  uv_fs_req_cleanup(&req);
  return 0;
}

static int bsts_core_uv_mkdir_path(const char *path, int mode_bits)
{
  uv_fs_t req;
  int start = uv_fs_mkdir(NULL, &req, path, mode_bits, NULL);
  if (start < 0)
  {
    return bsts_core_uv_fs_cleanup_start_result(start, &req, "creating directory");
  }
  return bsts_core_uv_fs_simple(&req, "creating directory");
}

static int bsts_core_uv_chmod_path(const char *path, int mode_bits)
{
  uv_fs_t req;
  int start = uv_fs_chmod(NULL, &req, path, mode_bits, NULL);
  if (start < 0)
  {
    return bsts_core_uv_fs_cleanup_start_result(start, &req, "setting path mode");
  }
  return bsts_core_uv_fs_simple(&req, "setting path mode");
}

static int bsts_core_uv_unlink_path(const char *path)
{
  uv_fs_t req;
  int start = uv_fs_unlink(NULL, &req, path, NULL);
  if (start < 0)
  {
    return bsts_core_uv_fs_cleanup_start_result(start, &req, "removing file path");
  }
  return bsts_core_uv_fs_simple(&req, "removing file path");
}

static int bsts_core_uv_rmdir_path(const char *path)
{
  uv_fs_t req;
  int start = uv_fs_rmdir(NULL, &req, path, NULL);
  if (start < 0)
  {
    return bsts_core_uv_fs_cleanup_start_result(start, &req, "removing directory path");
  }
  return bsts_core_uv_fs_simple(&req, "removing directory path");
}

static int bsts_core_uv_rename_path(const char *from, const char *to)
{
  uv_fs_t req;
  int start = uv_fs_rename(NULL, &req, from, to, NULL);
  if (start < 0)
  {
    return bsts_core_uv_fs_cleanup_start_result(start, &req, "renaming path");
  }
  return bsts_core_uv_fs_simple(&req, "renaming path");
}

static int bsts_core_close_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Fs_Request *request =
      BSTS_PTR(BSTS_Core_Fs_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  request->suspended = suspended;
  return uv_fs_close(
      bsts_Bosatsu_Prog_suspended_loop(suspended),
      &request->req,
      request->handle->file,
      bsts_core_fs_request_resume);
}

static char *bsts_string_to_cstr(BValue str)
{
  BSTS_String_View view = bsts_string_view_ref(&str);
  // This bridge is only for NUL-terminated OS arguments. Never truncate.
  if (view.len && memchr(view.bytes, 0, view.len))
  {
    errno = EINVAL;
    return NULL;
  }
  char *out = (char *)malloc(view.len + 1);
  if (!out)
  {
#ifdef ENOMEM
    errno = ENOMEM;
#else
    errno = 0;
#endif
    return NULL;
  }
  if (view.len > 0)
  {
    memcpy(out, view.bytes, view.len);
  }
  out[view.len] = '\0';
  return out;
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
    ENUM_TAG tag = get_variant(cursor);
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
    cursor = get_enum_index(cursor, 1);
  }
}

static char *bsts_core_argument(BValue str)
{
  BSTS_String_View view = bsts_string_view_ref(&str);
  if (view.len && memchr(view.bytes, 0, view.len) != NULL)
  {
    errno = EINVAL;
    return NULL;
  }
  return bsts_string_to_cstr(str);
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

  request->cmd = bsts_core_argument(cmd_value);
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

  request->argv[0] = bsts_core_argument(cmd_value);
  if (request->argv[0] == NULL)
  {
    return 0;
  }

  BValue cursor = args_value;
  for (int i = 1; i < request->argc; i++)
  {
    request->argv[i] = bsts_core_argument(get_enum_index(cursor, 0));
    if (request->argv[i] == NULL)
    {
      return 0;
    }
    cursor = get_enum_index(cursor, 1);
  }
  request->argv[request->argc] = NULL;
  return 1;
}

static void bsts_core_close_fd_if_open(uv_file *fd)
{
  if (*fd >= 0)
  {
    uv_fs_t req;
    int start = uv_fs_close(NULL, &req, *fd, NULL);
    (void)bsts_core_uv_fs_cleanup_start_result(start, &req, "closing process stdio");
    *fd = -1;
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
  BValue handle_value = get_enum_index(stdio_value, 0);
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
    switch (get_variant(stdio_value))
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

// The Windows API currently supports the Unicode subset only.
static _Bool bsts_path_requires_utf8(_Bool native)
{
#ifdef _WIN32
  (void)native;
  return 1;
#else
  return !native;
#endif
}

// Versions through core_alpha 9 pass String. Keep both ABIs separate:
// a byte slice may have a non-zero offset and no trailing NUL.
static char *bsts_path_to_cstr(BValue path, _Bool native)
{
  if (!native)
  {
    return bsts_string_to_cstr(path);
  }
  BSTS_Bytes *bytes = bsts_bytes_unbox(path);
  if (bytes->len <= 0 || memchr(bytes->data + bytes->offset, 0, (size_t)bytes->len))
  {
    errno = EINVAL;
    return NULL;
  }
  size_t len = (size_t)bytes->len;
  char *out = malloc(len + 1);
  if (out)
  {
    memcpy(out, bytes->data + bytes->offset, len);
    out[len] = 0;
  }
  return out;
}

// The legacy branch is only reached after strict UTF-8 validation.
static BValue bsts_path_from_cstr(const char *path, _Bool native)
{
  size_t len = strlen(path);
  if (!native)
  {
    return bsts_string_from_utf8_bytes_copy(len, path);
  }
  // These paths came from a successful OS call and fit in a Bytes value.
  uint8_t *data = GC_malloc_atomic(len);
  if (!data)
  {
    abort();
  }
  memcpy(data, path, len);
  return bsts_bytes_wrap(data, 0, (int)len);
}

static int bsts_int_arg_positive(BValue value, int *out)
{
  BValue zero = bsts_integer_from_int(0);
  if (bsts_integer_cmp(value, zero) <= 0)
  {
    return 0;
  }
  BValue max_int = bsts_integer_from_int(INT_MAX);
  if (bsts_integer_cmp(value, max_int) > 0)
  {
    *out = INT_MAX;
  }
  else
  {
    *out = (int)bsts_integer_to_int32(value);
  }
  return 1;
}

static int bsts_option_int(BValue option, _Bool *is_some, BValue *out_value)
{
  ENUM_TAG tag = get_variant(option);
  if (tag == 0)
  {
    *is_some = 0;
    *out_value = bsts_integer_from_int(0);
    return 1;
  }
  if (tag == 1)
  {
    *is_some = 1;
    *out_value = get_enum_index(option, 0);
    return 1;
  }
  return 0;
}

static int bsts_option_path(BValue option, _Bool native, _Bool *is_some, char **out_path)
{
  ENUM_TAG tag = get_variant(option);
  if (tag == 0)
  {
    *is_some = 0;
    *out_path = NULL;
    return 1;
  }
  if (tag == 1)
  {
    BValue path_value = get_enum_index(option, 0);
    // bsts_path_to_cstr allocates with malloc; caller owns *out_path and must free it.
    char *path = bsts_path_to_cstr(path_value, native);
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

// Whether a template from bsts_make_temp_template, and so the path mkstemp,
// mkstemps or mkdtemp makes from it, is UTF-8. Those calls replace the
// XXXXXX with bytes from POSIX's portable filename character set, which is
// ASCII, and change no other byte, so checking the template lets us raise
// InvalidUtf8 before we create anything. The
// prefix and suffix are UTF-8. A default dir may come from the environment.
static int bsts_temp_template_valid_utf8(const char *template_path)
{
  return bsts_utf8_is_valid(template_path, strlen(template_path));
}

static int bsts_join_path(char **out_path, const char *base, const char *name)
{
  size_t base_len = strlen(base);
  size_t name_len = strlen(name);
  int need_sep = (base_len > 0 && base[base_len - 1] != '/');
  size_t total = base_len + (size_t)(need_sep ? 1 : 0) + name_len;
  // Returned buffer is malloc-owned by caller; list_dir frees each successful join.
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

static const char *bsts_open_mode_name(ENUM_TAG mode_tag)
{
  switch (mode_tag)
  {
  case 0:
    return "Read";
  case 1:
    return "WriteTruncate";
  case 2:
    return "Append";
  case 3:
    return "CreateNew";
  default:
    return "Unknown";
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

static int bsts_existing_directory(const char *path, int leaf)
{
  uv_stat_t st;
  /* mkdir -p should accept symlinked directory components while walking. */
  if (bsts_core_uv_stat_path(path, &st, 1) != 0)
  {
    return -1;
  }

  if (S_ISDIR(st.st_mode))
  {
    return 0;
  }

  errno = leaf ? EEXIST : ENOTDIR;
  return -1;
}

static int bsts_set_mode_bits(const char *path, int mode_bits)
{
  return bsts_core_uv_chmod_path(path, mode_bits & BSTS_POSIX_MODE_MASK);
}

static int bsts_repair_parent_mode(const char *path)
{
  uv_stat_t st;
  if (bsts_core_uv_stat_path(path, &st, 0) != 0)
  {
    return -1;
  }

  int current_bits = (int)(st.st_mode & BSTS_POSIX_MODE_MASK);
  int repaired_bits = current_bits | BSTS_OWNER_WRITE_EXECUTE_MASK;
  if (repaired_bits == current_bits)
  {
    return 0;
  }

  return bsts_set_mode_bits(path, repaired_bits);
}

static int bsts_mkdirs_with_mode(const char *path, int leaf_mode_bits, int apply_mode)
{
  char *copy = strdup(path);
  if (!copy)
  {
#ifdef ENOMEM
    errno = ENOMEM;
#else
    errno = 0;
#endif
    return -1;
  }

  size_t len = strlen(copy);
  if (len == 0)
  {
    free(copy);
    errno = EINVAL;
    return -1;
  }

  for (char *p = copy + 1; *p; p++)
  {
    if (*p == '/')
    {
      *p = '\0';
      if (strlen(copy) > 0)
      {
        if (bsts_core_uv_mkdir_path(copy, 0777) != 0)
        {
          if (errno != EEXIST || bsts_existing_directory(copy, 0) != 0)
          {
            free(copy);
            return -1;
          }
        }
        else if (apply_mode && bsts_repair_parent_mode(copy) != 0)
        {
          /* Keep newly created parents traversable after umask masking. */
          free(copy);
          return -1;
        }
      }
      *p = '/';
    }
  }

  if (bsts_core_uv_mkdir_path(copy, apply_mode ? leaf_mode_bits : 0777) != 0)
  {
    if (errno != EEXIST || bsts_existing_directory(copy, 1) != 0)
    {
      free(copy);
      return -1;
    }
  }
  else if (apply_mode && bsts_set_mode_bits(copy, leaf_mode_bits) != 0)
  {
    free(copy);
    return -1;
  }

  free(copy);
  return 0;
}

static int bsts_remove_recursive_impl(const char *path)
{
  uv_stat_t st;
  if (bsts_core_uv_stat_path(path, &st, 0) != 0)
  {
    return -1;
  }

  if (S_ISDIR(st.st_mode) && !S_ISLNK(st.st_mode))
  {
    uv_fs_t req;
    int scan_start = uv_fs_scandir(NULL, &req, path, 0, NULL);
    if (scan_start < 0)
    {
      ssize_t cleanup_result = bsts_core_uv_fs_cleanup_start_result(scan_start, &req, "scanning directory");
      return (cleanup_result < 0) ? -1 : 0;
    }
    if (req.result < 0)
    {
      ssize_t status = bsts_core_uv_fs_cleanup_start_result(scan_start, &req, "scanning directory");
      (void)status;
      return -1;
    }

    uv_dirent_t entry;
    int next_status = 0;
    while ((next_status = uv_fs_scandir_next(&req, &entry)) != UV_EOF)
    {
      if (next_status < 0)
      {
        errno = -next_status;
        uv_fs_req_cleanup(&req);
        return -1;
      }

      const char *name = entry.name;
      if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0)
      {
        continue;
      }

      char *child = NULL;
      if (!bsts_join_path(&child, path, name))
      {
        uv_fs_req_cleanup(&req);
        return -1;
      }

      if (bsts_remove_recursive_impl(child) != 0)
      {
        free(child);
        uv_fs_req_cleanup(&req);
        return -1;
      }
      free(child);
    }

    uv_fs_req_cleanup(&req);

    return bsts_core_uv_rmdir_path(path);
  }

  return bsts_core_uv_unlink_path(path);
}

static BValue bsts_core_read_utf8_effect(BValue pair)
{
  BValue handle_value = get_struct_index(pair, 0);
  BValue max_chars_value = get_struct_index(pair, 1);

  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("reading from closed handle"));
  }
  if (!handle->readable)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("reading from write-only handle"));
  }

  int max_chars = 0;
  if (!bsts_int_arg_positive(max_chars_value, &max_chars))
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument("read_utf8 max_chars must be > 0"));
  }

  // buf holds the pending bytes from the last read, then the bytes this one
  // reads, at most max_chars at a time.
  char *buf = (char *)malloc((size_t)max_chars + BSTS_CORE_UTF8_PENDING_MAX);
  if (!buf)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "allocating read buffer"));
  }
  BSTS_Core_Utf8_Pending *pending = bsts_core_utf8_pending(handle);
  size_t len = pending->len;
  memcpy(buf, pending->bytes, len);
  pending->len = 0;

  // We read again only while buf holds no whole code point, just the first
  // 0 to 3 bytes of one. So each code point we return ends in a byte of the
  // last read, which is at most max_chars bytes, and we return at most
  // max_chars code points. Each read adds at least one byte, and 4 bytes
  // finish a code point or are invalid, so there are at most 4 reads.
  size_t complete_len = 0;
  while (complete_len == 0)
  {
    errno = 0;
    ssize_t read_count = bsts_core_uv_read(handle->file, buf + len, (size_t)max_chars, "reading utf8");
    if (read_count < 0)
    {
      // keep the bytes we have, so a read after the error still sees them
      bsts_core_utf8_pending_set(pending, buf, len);
      free(buf);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "reading utf8"));
    }
    if (read_count == 0)
    {
      free(buf);
      if (len == 0)
      {
        return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_option_none());
      }
      // The input ends inside a code point. The error consumes those bytes,
      // as it consumes invalid bytes below, so the next read returns None.
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_invalid_utf8("decoding bytes from handle: input ends inside a code point"));
    }
    len += (size_t)read_count;
    if (!bsts_utf8_is_valid_prefix(buf, len, &complete_len))
    {
      free(buf);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_invalid_utf8("decoding bytes from handle"));
    }
  }

  // complete_len > 0, so the rest of buf is an incomplete code point, at most
  // BSTS_CORE_UTF8_PENDING_MAX bytes. Store it before the allocation below,
  // so nothing touches the handle after it.
  bsts_core_utf8_pending_set(pending, buf + complete_len, len - complete_len);
  BValue text = bsts_string_from_utf8_bytes_copy(complete_len, buf);
  free(buf);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_option_some(text));
}

static BValue bsts_core_write_utf8_effect(BValue pair)
{
  BValue handle_value = get_struct_index(pair, 0);
  BValue text_value = get_struct_index(pair, 1);

  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("writing to closed handle"));
  }
  if (!handle->writable)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("writing to read-only handle"));
  }

  BSTS_String_View view = bsts_string_view_ref(&text_value);
  errno = 0;
  if (view.len > 0)
  {
    if (bsts_core_uv_write_all(handle->file, view.bytes, view.len, "writing utf8") != 0)
    {
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "writing utf8"));
    }
  }

  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_core_read_bytes_effect(BValue pair)
{
  BValue handle_value = get_struct_index(pair, 0);
  BValue max_bytes_value = get_struct_index(pair, 1);

  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("reading from closed handle"));
  }
  if (!handle->readable)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("reading from write-only handle"));
  }

  int max_bytes = 0;
  if (!bsts_int_arg_positive(max_bytes_value, &max_bytes))
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument("read_bytes max_bytes must be > 0"));
  }

  uint8_t *buf = (uint8_t *)malloc((size_t)max_bytes);
  if (!buf)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "allocating read buffer"));
  }

  errno = 0;
  ssize_t read_count = bsts_core_handle_read(handle, buf, (size_t)max_bytes, "reading bytes");
  if (read_count == 0)
  {
    free(buf);
    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_option_none());
  }
  if (read_count < 0)
  {
    free(buf);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "reading bytes"));
  }

  int read_len = (int)read_count;
  // Keep pair reachable across the GC allocation below: it owns the handle
  // BValue we unboxed before reading, and the atomic data allocation cannot
  // contain references back to Bosatsu values.
  uint8_t *data = (uint8_t *)GC_malloc_atomic((size_t)read_len);
  if (data == NULL)
  {
    free(buf);
    perror("GC_malloc_atomic failure in bsts_core_read_bytes_effect");
    abort();
  }
  memcpy(data, buf, (size_t)read_len);
  free(buf);

  BValue bytes = bsts_bytes_wrap(data, 0, read_len);
  GC_reachable_here(pair);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_option_some(bytes));
}

static BValue bsts_core_write_bytes_effect(BValue pair)
{
  BValue handle_value = get_struct_index(pair, 0);
  BValue bytes_value = get_struct_index(pair, 1);

  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("writing to closed handle"));
  }
  if (!handle->writable)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("writing to read-only handle"));
  }

  BSTS_Bytes *bytes = bsts_bytes_unbox(bytes_value);
  errno = 0;
  if (bytes->len > 0)
  {
    if (bsts_core_uv_write_all(
            handle->file,
            bytes->data + bytes->offset,
            (size_t)bytes->len,
            "writing bytes") != 0)
    {
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "writing bytes"));
    }
  }

  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_core_read_all_bytes_effect(BValue pair)
{
  BValue handle_value = get_struct_index(pair, 0);
  BValue chunk_size_value = get_struct_index(pair, 1);

  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("reading from closed handle"));
  }
  if (!handle->readable)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("reading from write-only handle"));
  }

  int chunk_size = 0;
  if (!bsts_int_arg_positive(chunk_size_value, &chunk_size))
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument("read_all_bytes chunk_size must be > 0"));
  }

  uint8_t *chunk_buf = (uint8_t *)malloc((size_t)chunk_size);
  if (!chunk_buf)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "allocating read buffer"));
  }

  uint8_t *acc = NULL;
  size_t total = 0;
  size_t cap = 0;

  while (1)
  {
    errno = 0;
    ssize_t read_count = bsts_core_handle_read(handle, chunk_buf, (size_t)chunk_size, "reading bytes");
    if (read_count == 0)
    {
      break;
    }
    if (read_count < 0)
    {
      free(chunk_buf);
      free(acc);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "reading bytes"));
    }

    if (total > (size_t)INT_MAX - (size_t)read_count)
    {
      free(chunk_buf);
      free(acc);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_invalid_argument("read_all_bytes result too large"));
    }

    size_t needed = total + (size_t)read_count;
    if (needed > cap)
    {
      size_t next_cap = cap == 0 ? needed : cap;
      while (next_cap < needed)
      {
        if (next_cap > (SIZE_MAX / 2))
        {
          next_cap = needed;
          break;
        }
        next_cap = next_cap * 2;
      }

      uint8_t *next = (uint8_t *)realloc(acc, next_cap);
      if (!next)
      {
        free(chunk_buf);
        free(acc);
        return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
            bsts_ioerror_from_errno_default(errno, "growing read buffer"));
      }
      acc = next;
      cap = next_cap;
    }

    memcpy(acc + total, chunk_buf, (size_t)read_count);
    total += (size_t)read_count;
  }

  free(chunk_buf);

  if (total == 0)
  {
    free(acc);
    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_bytes_empty());
  }

  // Keep pair reachable across the GC allocation below: it owns the handle
  // BValue used for the completed reads, while this atomic buffer stores only
  // raw byte payload.
  uint8_t *data = (uint8_t *)GC_malloc_atomic(total);
  if (data == NULL)
  {
    free(acc);
    perror("GC_malloc_atomic failure in bsts_core_read_all_bytes_effect");
    abort();
  }
  memcpy(data, acc, total);
  free(acc);

  BValue bytes = bsts_bytes_wrap(data, 0, (int)total);
  GC_reachable_here(pair);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bytes);
}

static BValue bsts_core_copy_bytes_effect(BValue args4)
{
  BValue src_value = get_struct_index(args4, 0);
  BValue dst_value = get_struct_index(args4, 1);
  BValue chunk_size_value = get_struct_index(args4, 2);
  BValue max_total_value = get_struct_index(args4, 3);

  BSTS_Core_Handle *src = bsts_core_unbox_handle(src_value);
  BSTS_Core_Handle *dst = bsts_core_unbox_handle(dst_value);
  if (src->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("reading from closed handle"));
  }
  if (!src->readable)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("reading from write-only handle"));
  }
  if (dst->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("writing to closed handle"));
  }
  if (!dst->writable)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("writing to read-only handle"));
  }

  int chunk_size = 0;
  if (!bsts_int_arg_positive(chunk_size_value, &chunk_size))
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument("copy_bytes chunk_size must be > 0"));
  }

  _Bool has_limit = 0;
  BValue limit_value = bsts_integer_from_int(0);
  if (!bsts_option_int(max_total_value, &has_limit, &limit_value))
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument("copy_bytes max_total must be Option[Int]"));
  }

  BValue zero = bsts_integer_from_int(0);
  if (has_limit && (bsts_integer_cmp(limit_value, zero) < 0))
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument("copy_bytes max_total must be >= 0"));
  }
  if (has_limit && (bsts_integer_cmp(limit_value, zero) == 0))
  {
    return ___bsts_g_Bosatsu_l_Prog_l_pure(zero);
  }

  uint8_t *buf = (uint8_t *)malloc((size_t)chunk_size);
  if (!buf)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "allocating copy buffer"));
  }

  BValue copied = zero;
  BValue chunk_size_int = bsts_integer_from_int(chunk_size);
  while (1)
  {
    int to_read = chunk_size;
    if (has_limit)
    {
      BValue remaining = bsts_integer_add(limit_value, bsts_integer_negate(copied));
      if (bsts_integer_cmp(remaining, zero) <= 0)
      {
        break;
      }
      if (bsts_integer_cmp(remaining, chunk_size_int) < 0)
      {
        to_read = (int)bsts_integer_to_int32(remaining);
      }
    }

    errno = 0;
    ssize_t read_count = bsts_core_handle_read(src, buf, (size_t)to_read, "reading bytes");
    if (read_count == 0)
    {
      break;
    }
    if (read_count < 0)
    {
      free(buf);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "reading bytes"));
    }

    errno = 0;
    if (bsts_core_uv_write_all(dst->file, buf, (size_t)read_count, "writing bytes") != 0)
    {
      free(buf);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "writing bytes"));
    }

    copied = bsts_integer_add(copied, bsts_integer_from_int((int)read_count));
  }

  free(buf);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(copied);
}

static BValue bsts_core_flush_effect(BValue handle_value)
{
  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("flushing closed handle"));
  }

  if (!handle->writable)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
  }

  if (!handle->close_on_close)
  {
    // Process-owned standard streams keep stdio buffering; libuv owns only runtime file descriptors.
    errno = 0;
    if (handle->stdio_file != NULL && fflush(handle->stdio_file) != 0)
    {
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "flushing handle"));
    }
    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
  }

  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_core_close_effect(BValue handle_value)
{
  BSTS_Core_Handle *handle = bsts_core_unbox_handle(handle_value);
  if (handle->closed)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
  }

  if (handle->close_on_close)
  {
    // Keep handle_value reachable across request allocation and setup. The
    // request is GC-managed and stores handle before suspension roots it.
    BSTS_Core_Fs_Request *request =
        (BSTS_Core_Fs_Request *)GC_malloc(sizeof(BSTS_Core_Fs_Request));
    if (request == NULL)
    {
      perror("GC_malloc failure in bsts_core_close_effect");
      abort();
    }
    request->handle = handle;
    request->success = bsts_unit_value();
    request->mark_closed = 1;
    bsts_contextf(request->context, sizeof(request->context), "closing handle");
    request->req.data = request;
    BValue suspended = bsts_Bosatsu_Prog_suspend(BSTS_VALUE_FROM_PTR(request), bsts_core_close_start);
    GC_reachable_here(handle_value);
    return suspended;
  }

  handle->closed = 1;
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_core_open_file_effect(BValue pair, _Bool native)
{
  BValue path_value = get_struct_index(pair, 0);
  BValue mode_value = get_struct_index(pair, 1);

  char context[512];
  char *path = bsts_path_to_cstr(path_value, native);
  if (!path)
  {
    bsts_contextf(
        context,
        sizeof(context),
        "open_file(path=<invalid Path>)");
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  ENUM_TAG mode_tag = get_variant(mode_value);
  const char *mode_name = bsts_open_mode_name(mode_tag);
  int open_flags = 0;
  int readable = 0;
  int writable = 0;

  switch (mode_tag)
  {
  case 0: // Read
    open_flags = O_RDONLY;
    readable = 1;
    break;
  case 1: // WriteTruncate
    open_flags = O_WRONLY | O_CREAT | O_TRUNC;
    writable = 1;
    break;
  case 2: // Append
    open_flags = O_WRONLY | O_CREAT | O_APPEND;
    writable = 1;
    break;
  case 3: // CreateNew
    open_flags = O_WRONLY | O_CREAT | O_EXCL;
    writable = 1;
    break;
  default:
    bsts_contextf(
        context,
        sizeof(context),
        "open_file(path=%s, mode_tag=%d): invalid OpenMode value",
        path,
        mode_tag);
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument(context));
  }

  errno = 0;
  bsts_contextf(
      context,
      sizeof(context),
      "open_file(path=%s, mode=%s): uv_fs_open failed",
      path,
      mode_name);
  uv_fs_t req;
  int start = uv_fs_open(NULL, &req, path, open_flags, 0666, NULL);
  if (start < 0)
  {
    ssize_t result = bsts_core_uv_fs_cleanup_start_result(start, &req, context);
    (void)result;
    BValue err = bsts_ioerror_from_uv(start, context);
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }
  ssize_t fd = bsts_core_uv_fs_cleanup_result(&req, context);
  if (fd < 0 || fd > (ssize_t)INT_MAX)
  {
    BValue err = (fd > (ssize_t)INT_MAX)
        ? bsts_ioerror_invalid_argument("open_file returned an unsupported file descriptor")
        : bsts_ioerror_from_errno_default(errno, context);
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }

  free(path);
  BValue handle = bsts_core_make_handle(BSTS_HANDLE_FILE, (uv_file)fd, NULL, readable, writable, 1);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(handle);
}

static BValue bsts_core_create_temp_file_effect(BValue args3, _Bool native)
{
  BValue dir_option = get_struct_index(args3, 0);
  BValue prefix_value = get_struct_index(args3, 1);
  BValue suffix_value = get_struct_index(args3, 2);
  ENUM_TAG dir_tag = get_variant(dir_option);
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument(context));
  }

  _Bool has_dir = 0;
  char *dir_path = NULL;
  if (!bsts_option_path(dir_option, native, &has_dir, &dir_path))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_file(dir=<invalid Path option>, prefix=%s, suffix=%s): invalid temp file dir",
        prefix_raw,
        suffix_raw);
    free(prefix_raw);
    free(suffix_raw);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  if (bsts_path_requires_utf8(native) && !bsts_temp_template_valid_utf8(template_path))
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_unsupported(context));
#endif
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }

  BValue path_out = bsts_path_from_cstr(template_path, native);
  BValue handle_out = bsts_core_make_handle(BSTS_HANDLE_FILE, (uv_file)fd, NULL, 0, 1, 1);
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

  return ___bsts_g_Bosatsu_l_Prog_l_pure(out);
}

static BValue bsts_core_create_temp_dir_effect(BValue pair, _Bool native)
{
  BValue dir_option = get_struct_index(pair, 0);
  BValue prefix_value = get_struct_index(pair, 1);
  ENUM_TAG dir_tag = get_variant(dir_option);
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument(context));
  }

  _Bool has_dir = 0;
  char *dir_path = NULL;
  if (!bsts_option_path(dir_option, native, &has_dir, &dir_path))
  {
    bsts_contextf(
        context,
        sizeof(context),
        "create_temp_dir(dir=<invalid Path option>, prefix=%s): invalid temp dir",
        prefix_raw);
    free(prefix_raw);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, context));
  }

  if (bsts_path_requires_utf8(native) && !bsts_temp_template_valid_utf8(template_path))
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }

  BValue out = bsts_path_from_cstr(created, native);
  // Release malloc-owned temporary buffers now that the Bosatsu Path is built.
  free(prefix_raw);
  free(prefix_norm);
  free(template_path);
  if (dir_path)
  {
    free(dir_path);
  }
  return ___bsts_g_Bosatsu_l_Prog_l_pure(out);
}

static BValue bsts_core_list_dir_effect(BValue path_value, _Bool native)
{
  char *path = bsts_path_to_cstr(path_value, native);
  if (!path)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }
  if (req.result < 0)
  {
    ssize_t result = bsts_core_uv_fs_cleanup_start_result(scan_start, &req, "listing directory");
    (void)result;
    BValue err = bsts_ioerror_from_errno_default(errno, "listing directory");
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }

  size_t cap = 16;
  size_t count = 0;
  char **items = (char **)malloc(sizeof(char *) * cap);
  if (!items)
  {
    uv_fs_req_cleanup(&req);
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "reading directory entry"));
    }

    const char *name = entry.name;
    if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0)
    {
      continue;
    }

    // A Unicode-only ABI cannot represent this entry without changing its name.
    if (bsts_path_requires_utf8(native) && !bsts_utf8_is_valid(name, strlen(name)))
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
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
        return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "joining child path"));
    }

    items[count++] = joined;
  }

  uv_fs_req_cleanup(&req);

  free(path);
  qsort(items, count, sizeof(char *), bsts_cmp_cstr);

  BValue result = alloc_enum0(0);
  for (size_t idx = count; idx > 0; idx--)
  {
    BValue child = bsts_path_from_cstr(items[idx - 1], native);
    result = alloc_enum2(1, child, result);
  }

  for (size_t i = 0; i < count; i++)
  {
    free(items[i]);
  }
  free(items);

  return ___bsts_g_Bosatsu_l_Prog_l_pure(result);
}

static BValue bsts_core_stat_effect(BValue path_value, _Bool native)
{
  char *path = bsts_path_to_cstr(path_value, native);
  if (!path)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "stating path"));
  }

  uv_stat_t st;
  errno = 0;
  if (bsts_core_uv_stat_path(path, &st, 0) != 0)
  {
    int err = errno;
    free(path);
#ifdef ENOENT
    if (err == ENOENT)
    {
      return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_option_none());
    }
#endif
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(err, "stating path"));
  }
  free(path);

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

  BValue kind = alloc_enum0((ENUM_TAG)kind_tag);
  BValue size_bytes = bsts_integer_from_int64((int64_t)st.st_size);

  int64_t sec = (int64_t)st.st_mtim.tv_sec;
  long nsec = st.st_mtim.tv_nsec;

  BValue sec_i = bsts_integer_from_int64(sec);
  BValue billion = bsts_integer_from_int(1000000000);
  BValue nsec_i = bsts_integer_from_int((int32_t)nsec);
  BValue mtime = bsts_integer_add(bsts_integer_times(sec_i, billion), nsec_i);
  BValue posix_mode = bsts_option_some(
      bsts_integer_from_int((int32_t)(st.st_mode & BSTS_POSIX_MODE_MASK)));

  BValue stat_value = alloc_struct4(kind, size_bytes, mtime, posix_mode);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_option_some(stat_value));
}

static BValue bsts_core_mkdir_effect(BValue pair, _Bool native)
{
  BValue path_value = get_struct_index(pair, 0);
  BValue recursive_value = get_struct_index(pair, 1);

  char *path = bsts_path_to_cstr(path_value, native);
  if (!path)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "creating directory"));
  }

  int recursive = (get_variant(recursive_value) == 1);
  errno = 0;
  int status = recursive
      ? bsts_mkdirs_with_mode(path, 0, 0)
      : bsts_core_uv_mkdir_path(path, 0777);
  if (status != 0)
  {
    BValue err = bsts_ioerror_from_errno_default(errno, "creating directory");
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }

  free(path);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_core_mkdir_with_mode_effect(BValue args, _Bool native)
{
  BValue path_value = get_struct_index(args, 0);
  BValue recursive_value = get_struct_index(args, 1);
  BValue mode_value = get_struct_index(args, 2);

  char *path = bsts_path_to_cstr(path_value, native);
  if (!path)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "creating directory with mode"));
  }

  int mode_bits = 0;
  if (!bsts_posix_mode_arg(mode_value, &mode_bits))
  {
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument("invalid PosixMode for mkdir_with_mode"));
  }

  int recursive = (get_variant(recursive_value) == 1);
  errno = 0;
  int status = -1;
  if (recursive)
  {
    status = bsts_mkdirs_with_mode(path, mode_bits, 1);
  }
  else
  {
    status = bsts_core_uv_mkdir_path(path, mode_bits);
    if (status == 0)
    {
      /* chmod repairs umask-masked mode bits to match the existing contract. */
      status = bsts_set_mode_bits(path, mode_bits);
    }
  }

  if (status != 0)
  {
    BValue err =
        bsts_ioerror_from_errno_default(errno, "creating directory with mode");
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }

  free(path);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_core_remove_effect(BValue pair, _Bool native)
{
  BValue path_value = get_struct_index(pair, 0);
  BValue recursive_value = get_struct_index(pair, 1);

  char *path = bsts_path_to_cstr(path_value, native);
  if (!path)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "removing path"));
  }

  int recursive = (get_variant(recursive_value) == 1);
  errno = 0;
  int status = recursive ? bsts_remove_recursive_impl(path) : -1;

  if (!recursive)
  {
    uv_stat_t st;
    if (bsts_core_uv_stat_path(path, &st, 0) != 0)
    {
      status = -1;
    }
    else if (S_ISDIR(st.st_mode) && !S_ISLNK(st.st_mode))
    {
      status = bsts_core_uv_rmdir_path(path);
    }
    else
    {
      status = bsts_core_uv_unlink_path(path);
    }
  }

  if (status != 0)
  {
    BValue err = bsts_ioerror_from_errno_default(errno, "removing path");
    free(path);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }

  free(path);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_core_rename_effect(BValue pair, _Bool native)
{
  BValue from_value = get_struct_index(pair, 0);
  BValue to_value = get_struct_index(pair, 1);

  char *from = bsts_path_to_cstr(from_value, native);
  if (!from)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "renaming path"));
  }

  char *to = bsts_path_to_cstr(to_value, native);
  if (!to)
  {
    free(from);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "renaming path"));
  }

  errno = 0;
  if (bsts_core_uv_rename_path(from, to) != 0)
  {
    BValue err = bsts_ioerror_from_errno_default(errno, "renaming path");
    free(from);
    free(to);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(err);
  }

  free(from);
  free(to);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_utf8(context));
  }
  return ___bsts_g_Bosatsu_l_Prog_l_pure(
      bsts_option_some(bsts_string_from_utf8_bytes_copy(len, value)));
}

static BValue bsts_core_env_names_effect(BValue unit)
{
  (void)unit;
  uv_env_item_t *items;
  int count;
  int rc = uv_os_environ(&items, &count);
  if (rc < 0)
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_from_uv(rc, "env_names"));

  BValue names = alloc_enum0(0);
  for (int i = count; i > 0; i--)
  {
    const char *name = items[i - 1].name;
    size_t len = strlen(name);
    if (!bsts_utf8_is_valid(name, len))
    {
      uv_os_free_environ(items, count);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(bsts_ioerror_invalid_utf8("env_names"));
    }
    names = alloc_enum2(1, bsts_string_from_utf8_bytes_copy(len, name), names);
  }
  uv_os_free_environ(items, count);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(names);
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

  for (; get_variant(edits) == 1; edits = get_enum_index(edits, 1))
  {
    BValue edit = get_enum_index(edits, 0);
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
    if (get_variant(opt) == 1)
    {
      BValue value = get_enum_index(opt, 0);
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
  if (!bsts_option_path(get_struct_index(command, 2), 1, &has_cwd, &req->cwd))
    return UV_ENOMEM;
  return bsts_core_child_env(req, get_variant(get_struct_index(command, 3)), get_struct_index(command, 4));
}

static BValue bsts_core_get_env_effect(BValue name_value)
{
  char *name = bsts_string_to_cstr(name_value);
  if (!name)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_errno_default(errno, "reading environment"));
  }

  char stack_value[256];
  size_t size = sizeof(stack_value);
  int getenv_result = uv_os_getenv(name, stack_value, &size);
  if (getenv_result == UV_ENOENT)
  {
    free(name);
    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_option_none());
  }

  if (getenv_result == UV_ENOBUFS)
  {
    size_t heap_capacity = size;
    char *heap_value = (char *)malloc(heap_capacity);
    if (!heap_value)
    {
      free(name);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
          bsts_ioerror_from_errno_default(errno, "reading environment"));
    }

    size = heap_capacity;
    getenv_result = uv_os_getenv(name, heap_value, &size);
    if (getenv_result != 0)
    {
      free(name);
      free(heap_value);
      return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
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
  return alloc_enum0(0);
}

static BValue bsts_core_already_exited(void)
{
  return alloc_enum0(1);
}

static BValue bsts_core_process_exit_option(BSTS_Core_Process *process)
{
  return bsts_option_some(bsts_core_process_exit_value(process));
}

static void bsts_core_process_root_active(BSTS_Core_Process *process)
{
  process->active_prev = NULL;
  process->active_next = bsts_core_active_processes;
  if (bsts_core_active_processes != NULL)
  {
    bsts_core_active_processes->active_prev = process;
  }
  bsts_core_active_processes = process;
}

static void bsts_core_process_unroot_active(BSTS_Core_Process *process)
{
  if (process->active_prev != NULL)
  {
    process->active_prev->active_next = process->active_next;
  }
  else if (bsts_core_active_processes == process)
  {
    bsts_core_active_processes = process->active_next;
  }
  else
  {
    return;
  }

  if (process->active_next != NULL)
  {
    process->active_next->active_prev = process->active_prev;
  }
  process->active_prev = NULL;
  process->active_next = NULL;
}

static void bsts_core_process_close_cb(uv_handle_t *handle)
{
  BSTS_Core_Process *process = (BSTS_Core_Process *)handle->data;
  if (process != NULL)
  {
    bsts_core_process_unroot_active(process);
  }
}

static void bsts_core_process_maybe_close(BSTS_Core_Process *process)
{
  if (!process->close_started)
  {
    process->close_started = 1;
    uv_close((uv_handle_t *)&process->process, bsts_core_process_close_cb);
  }
}

static void bsts_core_wait_timeout_close_cb(uv_handle_t *handle)
{
  BSTS_Core_Wait_Request *request = (BSTS_Core_Wait_Request *)handle->data;
  if (request->result_is_error)
  {
    bsts_Bosatsu_Prog_suspended_error(request->suspended, request->result);
  }
  else
  {
    bsts_Bosatsu_Prog_suspended_success(request->suspended, request->result);
  }
}

static void bsts_core_wait_request_success(
    BSTS_Core_Wait_Request *request,
    BValue result)
{
  if (request->has_timer)
  {
    request->process = NULL;
    request->result = result;
    request->result_is_error = 0;
    uv_timer_stop(&request->timer);
    uv_close((uv_handle_t *)&request->timer, bsts_core_wait_timeout_close_cb);
  }
  else
  {
    bsts_Bosatsu_Prog_suspended_success(request->suspended, result);
  }
}

static void bsts_core_process_exit_cb(
    uv_process_t *uv_process,
    int64_t exit_status,
    int term_signal)
{
  BSTS_Core_Process *process = (BSTS_Core_Process *)uv_process->data;
  process->exited = 1;
  process->exit_code = (int)exit_status;
  process->term_signal = term_signal;

  BSTS_Core_Wait_Request *request = process->wait_request;
  if (request != NULL)
  {
    process->wait_request = NULL;
    BValue result = request->has_timer
        ? bsts_core_process_exit_option(process)
        : bsts_core_process_exit_value(process);
    bsts_core_wait_request_success(request, result);
  }
  bsts_core_process_maybe_close(process);
}

static BValue bsts_core_process_spawn_result(BSTS_Core_Spawn_Request *request)
{
  return alloc_struct4(
      BSTS_VALUE_FROM_PTR(request->process),
      request->stdio_results[0],
      request->stdio_results[1],
      request->stdio_results[2]);
}

static int bsts_core_spawn_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Spawn_Request *request =
      BSTS_PTR(BSTS_Core_Spawn_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  request->suspended = suspended;

  uv_process_options_t options;
  memset(&options, 0, sizeof(options));
  uv_stdio_container_t stdio[3];
  memset(stdio, 0, sizeof(stdio));
  for (int i = 0; i < 3; i++)
  {
    stdio[i].flags = request->stdio_flags[i];
    if (request->stdio_flags[i] == UV_INHERIT_FD)
    {
      stdio[i].data.fd = request->stdio_fds[i];
    }
  }

  request->process->process.data = request->process;
  options.exit_cb = bsts_core_process_exit_cb;
  options.file = request->cmd;
  options.args = request->argv;
  options.cwd = request->cwd;
  options.env = request->env;
  options.stdio_count = 3;
  options.stdio = stdio;

  int spawn_result = uv_spawn(
      bsts_Bosatsu_Prog_suspended_loop(suspended),
      &request->process->process,
      &options);
  bsts_core_spawn_close_child_pipe_ends(request);
  bsts_core_free_spawn_request_strings(request);

  if (spawn_result != 0)
  {
    bsts_core_spawn_close_parent_pipe_ends(request);
    bsts_core_process_root_active(request->process);
    bsts_core_process_maybe_close(request->process);
    bsts_Bosatsu_Prog_suspended_error(
        suspended,
        bsts_ioerror_from_uv(spawn_result, "spawning process"));
    return 0;
  }

  bsts_core_process_root_active(request->process);
  bsts_Bosatsu_Prog_suspended_success(
      suspended,
      bsts_core_process_spawn_result(request));
  return 0;
}

static BValue bsts_core_spawn_effect(BValue pair)
{
  BValue command = get_struct_index(pair, 0);
  BValue stdio_value = get_struct_index(pair, 1);

  BSTS_Core_Spawn_Request *request =
      (BSTS_Core_Spawn_Request *)GC_malloc(sizeof(BSTS_Core_Spawn_Request));
  if (request == NULL)
  {
    perror("GC_malloc failure in bsts_core_spawn_effect");
    abort();
  }
  memset(request, 0, sizeof(*request));
  request->args = pair;
  for (int i = 0; i < 3; i++)
  {
    request->stdio_fds[i] = -1;
    request->pipe_parent_fds[i] = -1;
    request->pipe_child_fds[i] = -1;
    request->stdio_results[i] = bsts_option_none();
  }

  BSTS_Core_Process *process =
      (BSTS_Core_Process *)GC_malloc(sizeof(BSTS_Core_Process));
  if (process == NULL)
  {
    perror("GC_malloc failure in bsts_core_spawn_effect process");
    abort();
  }
  memset(process, 0, sizeof(*process));
  process->magic = BSTS_CORE_PROCESS_MAGIC;
  request->process = process;

  int rc = bsts_core_prepare_command(request, command);
  if (rc < 0)
  {
    bsts_core_free_spawn_request_strings(request);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(rc, "building process arguments"));
  }

  BValue stdio_error = bsts_unit_value();
  if (!bsts_core_decode_stdio_config(stdio_value, request, &stdio_error))
  {
    bsts_core_spawn_close_child_pipe_ends(request);
    bsts_core_spawn_close_parent_pipe_ends(request);
    bsts_core_free_spawn_request_strings(request);
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(stdio_error);
  }

  BValue suspended = bsts_Bosatsu_Prog_suspend(
      BSTS_VALUE_FROM_PTR(request),
      bsts_core_spawn_start);
  GC_reachable_here(pair);
  return suspended;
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
  uv_process_t process;
  uv_timer_t timer;
  uv_pipe_t outputs[2];
  uv_poll_t writer;
  int input_fd;
  int sent;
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
  return buf->size ? bsts_bytes_wrap(buf->data, 0, buf->size) : bsts_bytes_empty();
}

static void bsts_capture_closed(uv_handle_t *handle)
{
  BSTS_Capture *c = handle->data;
  if (handle == (uv_handle_t *)&c->writer)
  {
    close(c->input_fd);
    c->input_fd = -1;
  }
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
    BValue partial = alloc_struct3(bsts_option_some(c->status), out, err);
    bsts_Bosatsu_Prog_suspended_error(c->suspended, alloc_enum2(BSTS_RUN_RunFailed, c->failure, partial));
  }
  else
    bsts_Bosatsu_Prog_suspended_success(c->suspended, alloc_struct3(c->status, out, err));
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
    uv_process_kill(&c->process, SIGKILL);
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
    uv_process_kill(&c->process, SIGTERM);
    if (!c->grace || uv_timer_start(&c->timer, bsts_capture_kill, c->grace, 0) < 0)
      bsts_capture_kill(&c->timer);
  }
}

static void bsts_capture_io_error(BSTS_Capture *c, int rc)
{
  BValue error = bsts_ioerror_from_uv(rc, "communicating with child");
  bsts_capture_fail(c, alloc_enum1(BSTS_CAPTURE_CommunicationFailed, error));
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

static void bsts_capture_exit(uv_process_t *proc, int64_t status, int signal_number)
{
  BSTS_Capture *c = proc->data;
  c->exited = 1;
  c->status = bsts_core_exit_code((int)status, signal_number);
  uv_close((uv_handle_t *)proc, bsts_capture_closed);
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
      uint8_t *data = GC_malloc_atomic((size_t)capacity);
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

// A nonblocking socketpair lets us suppress SIGPIPE per write. Changing
// signal disposition globally would affect other children and the host.
static void bsts_capture_write(uv_poll_t *poll, int status, int events)
{
  (void)events;
  BSTS_Capture *c = poll->data;
  if (status < 0)
  {
    bsts_capture_io_error(c, status);
    return;
  }
  BValue input = get_struct_index(c->args, 1);
  BSTS_Bytes *bytes = bsts_bytes_unbox(get_enum_index(input, 0));
  ssize_t sent = send(c->input_fd, bytes->data + bytes->offset + c->sent,
                      (size_t)(bytes->len - c->sent), MSG_NOSIGNAL);
  if (sent < 0)
  {
    if (errno != EAGAIN && errno != EWOULDBLOCK && errno != EINTR)
      bsts_capture_io_error(c, uv_translate_sys_error(errno));
    return;
  }
  c->sent += (int)sent;
  if (c->sent == bytes->len)
    uv_close((uv_handle_t *)poll, bsts_capture_closed);
}

static uint64_t bsts_capture_limit(BValue option)
{
  return get_variant(option) ? bsts_timeout_millis_from_nanos_value(get_enum_index(option, 0)) : UINT64_MAX;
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

  BSTS_Core_Spawn_Request command = {0};
  uv_stdio_container_t stdio[3] = {0};
  uv_os_sock_t fds[2] = {-1, -1};
  int rc = bsts_core_prepare_command(&command, get_struct_index(c->args, 0));
  if (rc < 0)
    goto done;
  rc = uv_timer_init(loop, &c->timer);
  if (rc < 0)
    goto done;
  c->timer.data = c;
  c->handles++;
  for (int i = 0; i < 2; i++)
  {
    rc = uv_pipe_init(loop, &c->outputs[i], 0);
    if (rc < 0)
      goto done;
    c->outputs[i].data = c;
    c->handles++;
    stdio[i + 1].flags = UV_CREATE_PIPE | UV_WRITABLE_PIPE;
    stdio[i + 1].data.stream = (uv_stream_t *)&c->outputs[i];
  }

  BValue input = get_struct_index(c->args, 1);
  if (get_variant(input) && bsts_bytes_unbox(get_enum_index(input, 0))->len)
  {
    rc = uv_socketpair(SOCK_STREAM, 0, fds, UV_NONBLOCK_PIPE, 0);
    if (rc < 0)
      goto done;
    rc = uv_poll_init_socket(loop, &c->writer, fds[0]);
    if (rc < 0)
    {
      close(fds[0]);
      goto done;
    }
    c->input_fd = fds[0];
    c->writer.data = c;
    c->handles++;
    stdio[0].flags = UV_INHERIT_FD;
    stdio[0].data.fd = fds[1];
  }

  uv_process_options_t opts = {0};
  opts.exit_cb = bsts_capture_exit;
  opts.file = command.cmd;
  opts.args = command.argv;
  opts.cwd = command.cwd;
  opts.env = command.env;
  opts.stdio_count = 3;
  opts.stdio = stdio;
  c->process.data = c;
  rc = uv_spawn(loop, &c->process, &opts);
  c->handles++;
  if (rc < 0)
    uv_close((uv_handle_t *)&c->process, bsts_capture_closed);

done:
  if (fds[1] >= 0)
    close(fds[1]);
  bsts_core_free_spawn_request_strings(&command);
  if (rc < 0)
  {
    c->failure = bsts_ioerror_from_uv(rc, "spawning process");
    bsts_capture_close_io(c);
    if (c->handles == 1)
      uv_close((uv_handle_t *)&c->timer, bsts_capture_closed);
    else if (!c->handles)
      bsts_Bosatsu_Prog_suspended_error(suspended, alloc_enum1(BSTS_RUN_StartFailed, c->failure));
    return 0;
  }

  c->started = 1;
  for (int i = 0; i < 2 && !rc; i++)
    rc = uv_read_start((uv_stream_t *)&c->outputs[i], bsts_capture_alloc, bsts_capture_read);
  if (!rc && c->writer.data)
    rc = uv_poll_start(&c->writer, UV_WRITABLE, bsts_capture_write);
  if (rc < 0)
    bsts_capture_io_error(c, rc);
  else if (c->total != UINT64_MAX || c->idle != UINT64_MAX)
  {
    uv_update_time(loop);
    bsts_capture_timeout(&c->timer);
  }
  return 0;
}

static BValue bsts_capture_effect(BValue args)
{
  BSTS_Capture *c = GC_malloc(sizeof(BSTS_Capture));
  if (c == NULL)
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        alloc_enum1(BSTS_RUN_StartFailed, bsts_ioerror_from_uv(UV_ENOMEM, "allocating capture")));
  memset(c, 0, sizeof(*c));
  c->args = args;
  return bsts_Bosatsu_Prog_suspend(BSTS_VALUE_FROM_PTR(c), bsts_capture_start);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__capture__prepared(BValue cmd, BValue input, BValue limits)
{
  return bsts_prog_effect3(cmd, input, limits, bsts_capture_effect);
}

static int bsts_core_wait_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Wait_Request *request =
      BSTS_PTR(BSTS_Core_Wait_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  request->suspended = suspended;
  if (request->process->exited)
  {
    bsts_Bosatsu_Prog_suspended_success(
        suspended,
        bsts_core_process_exit_value(request->process));
    return 0;
  }
  request->process->wait_request = request;
  return 0;
}

static BValue bsts_core_wait_effect(BValue process)
{
  BSTS_Core_Process *process_state = bsts_core_unbox_process(process);
  if (process_state == NULL)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("waiting on invalid process"));
  }

  if (process_state->wait_request != NULL)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("process wait already pending"));
  }

  if (process_state->exited)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_pure(
        bsts_core_process_exit_value(process_state));
  }

  BSTS_Core_Wait_Request *request =
      (BSTS_Core_Wait_Request *)GC_malloc(sizeof(BSTS_Core_Wait_Request));
  if (request == NULL)
  {
    perror("GC_malloc failure in bsts_core_wait_effect");
    abort();
  }
  request->process = process_state;
  request->suspended = NULL;
  request->timeout_millis = 0;
  request->has_timer = 0;
  request->result = bsts_unit_value();
  request->result_is_error = 0;
  BValue suspended = bsts_Bosatsu_Prog_suspend(
      BSTS_VALUE_FROM_PTR(request),
      bsts_core_wait_start);
  GC_reachable_here(process);
  return suspended;
}

static BValue bsts_core_poll_effect(BValue process)
{
  BSTS_Core_Process *process_state = bsts_core_unbox_process(process);
  if (process_state == NULL)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("polling invalid process"));
  }

  BValue result = process_state->exited
      ? bsts_core_process_exit_option(process_state)
      : bsts_option_none();
  GC_reachable_here(process);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(result);
}

static BValue bsts_core_stop_process_effect(BValue args2)
{
  BValue process = get_struct_index(args2, 0);
  BValue signal_value = get_struct_index(args2, 1);
  BSTS_Core_Process *process_state = bsts_core_unbox_process(process);
  if (process_state == NULL)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("stopping invalid process"));
  }

  if (process_state->exited)
  {
    GC_reachable_here(args2);
    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_core_already_exited());
  }

  int signal_number = (int)bsts_integer_to_low_uint64(signal_value);
  int kill_result = uv_process_kill(&process_state->process, signal_number);
  GC_reachable_here(args2);
  if (kill_result != 0)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(kill_result, "stopping process"));
  }

  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_core_stop_sent());
}

static void bsts_core_wait_timeout_timer_cb(uv_timer_t *timer)
{
  BSTS_Core_Wait_Request *request = (BSTS_Core_Wait_Request *)timer->data;
  if (request->process != NULL && request->process->wait_request == request)
  {
    request->process->wait_request = NULL;
  }
  request->process = NULL;
  request->result = bsts_option_none();
  request->result_is_error = 0;
  uv_timer_stop(timer);
  uv_close((uv_handle_t *)timer, bsts_core_wait_timeout_close_cb);
}

static int bsts_core_wait_timeout_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Wait_Request *request =
      BSTS_PTR(BSTS_Core_Wait_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  request->suspended = suspended;

  if (request->process->exited)
  {
    bsts_Bosatsu_Prog_suspended_success(
        suspended,
        bsts_core_process_exit_option(request->process));
    return 0;
  }

  int timer_result = uv_timer_init(
      bsts_Bosatsu_Prog_suspended_loop(suspended),
      &request->timer);
  if (timer_result != 0)
  {
    bsts_Bosatsu_Prog_suspended_error(
        suspended,
        bsts_ioerror_from_uv(timer_result, "starting process wait timeout timer"));
    return 0;
  }

  request->timer.data = request;
  request->process->wait_request = request;
  timer_result = uv_timer_start(
      &request->timer,
      bsts_core_wait_timeout_timer_cb,
      request->timeout_millis,
      0);
  if (timer_result != 0)
  {
    request->process->wait_request = NULL;
    request->process = NULL;
    request->result = bsts_ioerror_from_uv(
        timer_result,
        "starting process wait timeout timer");
    request->result_is_error = 1;
    uv_close((uv_handle_t *)&request->timer, bsts_core_wait_timeout_close_cb);
  }
  return 0;
}

static BValue bsts_core_wait_timeout_effect(BValue args2)
{
  BValue process = get_struct_index(args2, 0);
  BValue duration = get_struct_index(args2, 1);
  BSTS_Core_Process *process_state = bsts_core_unbox_process(process);
  if (process_state == NULL)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("waiting with timeout on invalid process"));
  }

  if (process_state->wait_request != NULL)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_bad_fd("process wait already pending"));
  }

  if (process_state->exited)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_pure(
        bsts_core_process_exit_option(process_state));
  }

  BValue zero = bsts_integer_from_int(0);
  if (bsts_integer_cmp(duration, zero) <= 0)
  {
    // This early return does not reach the later keep-alive after suspend.
    GC_reachable_here(args2);
    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_option_none());
  }

  BSTS_Core_Wait_Request *request =
      (BSTS_Core_Wait_Request *)GC_malloc(sizeof(BSTS_Core_Wait_Request));
  if (request == NULL)
  {
    perror("GC_malloc failure in bsts_core_wait_timeout_effect");
    abort();
  }
  request->process = process_state;
  request->suspended = NULL;
  request->timeout_millis = bsts_timeout_millis_from_nanos_value(duration);
  request->has_timer = 1;
  request->result = bsts_unit_value();
  request->result_is_error = 0;
  BValue suspended = bsts_Bosatsu_Prog_suspend(
      BSTS_VALUE_FROM_PTR(request),
      bsts_core_wait_timeout_start);
  GC_reachable_here(args2);
  return suspended;
}

static BValue bsts_core_now_wall_effect(BValue unit)
{
  (void)unit;
  uv_timeval64_t tv;
  int time_result = uv_gettimeofday(&tv);
  if (time_result != 0)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_from_uv(time_result, "reading wall clock"));
  }

  BValue sec_i = bsts_integer_from_int64((int64_t)tv.tv_sec);
  BValue billion = bsts_integer_from_int(1000000000);
  BValue nsec_i = bsts_integer_from_int64((int64_t)tv.tv_usec * 1000);
  BValue nanos = bsts_integer_add(bsts_integer_times(sec_i, billion), nsec_i);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(nanos);
}

static BValue bsts_core_now_mono_effect(BValue unit)
{
  (void)unit;
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_integer_from_uint64(uv_hrtime()));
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
  if (request->is_error)
  {
    bsts_Bosatsu_Prog_suspended_error(request->suspended, request->error);
  }
  else
  {
    bsts_Bosatsu_Prog_suspended_success(request->suspended, bsts_unit_value());
  }
}

static void bsts_core_sleep_timer_cb(uv_timer_t *timer)
{
  uv_timer_stop(timer);
  uv_close((uv_handle_t *)timer, bsts_core_sleep_close_cb);
}

static int bsts_core_sleep_start(BSTS_Prog_Suspended *suspended)
{
  BSTS_Core_Sleep_Request *request =
      BSTS_PTR(BSTS_Core_Sleep_Request, bsts_Bosatsu_Prog_suspended_request(suspended));
  request->suspended = suspended;

  int timer_result = uv_timer_init(
      bsts_Bosatsu_Prog_suspended_loop(suspended),
      &request->timer);
  if (timer_result != 0)
  {
    bsts_Bosatsu_Prog_suspended_error(
        suspended,
        bsts_ioerror_from_uv(timer_result, "starting sleep timer"));
    return 0;
  }

  request->timer.data = request;
  timer_result = uv_timer_start(
      &request->timer,
      bsts_core_sleep_timer_cb,
      request->timeout_millis,
      0);
  if (timer_result != 0)
  {
    request->is_error = 1;
    request->error = bsts_ioerror_from_uv(timer_result, "starting sleep timer");
    uv_close((uv_handle_t *)&request->timer, bsts_core_sleep_close_cb);
  }
  return 0;
}

static BValue bsts_core_sleep_effect(BValue duration)
{
  // Struct-1 values are represented as identity in C codegen.
  BValue nanos_value = duration;
  BValue zero = bsts_integer_from_int(0);
  if (bsts_integer_cmp(nanos_value, zero) < 0)
  {
    return ___bsts_g_Bosatsu_l_Prog_l_raise__error(
        bsts_ioerror_invalid_argument("sleep duration must be >= 0"));
  }

  // duration is still needed after this allocation to compute the timeout, so
  // keep it explicitly reachable through request initialization.
  BSTS_Core_Sleep_Request *request =
      (BSTS_Core_Sleep_Request *)GC_malloc(sizeof(BSTS_Core_Sleep_Request));
  if (request == NULL)
  {
    perror("GC_malloc failure in bsts_core_sleep_effect");
    abort();
  }

  request->suspended = NULL;
  request->timeout_millis = bsts_timeout_millis_from_nanos_value(nanos_value);
  request->error = bsts_unit_value();
  request->is_error = 0;
  BValue suspended = bsts_Bosatsu_Prog_suspend(
      BSTS_VALUE_FROM_PTR(request),
      bsts_core_sleep_start);
  GC_reachable_here(duration);
  return suspended;
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_path__sep()
{
#ifdef _WIN32
  static const BSTS_String sep = BSTS_STATIC_STRING_INIT(1, "\\");
#else
  static const BSTS_String sep = BSTS_STATIC_STRING_INIT(1, "/");
#endif
  return BSTS_VALUE_FROM_PTR(&sep);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_stdin()
{
  return bsts_core_make_handle(BSTS_HANDLE_STDIN, (uv_file)fileno(stdin), stdin, 1, 0, 0);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_stdout()
{
  return bsts_core_make_handle(BSTS_HANDLE_STDOUT, (uv_file)fileno(stdout), stdout, 0, 1, 0);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_stderr()
{
  return bsts_core_make_handle(BSTS_HANDLE_STDERR, (uv_file)fileno(stderr), stderr, 0, 1, 0);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_read__utf8(BValue h, BValue max_chars)
{
  return bsts_prog_effect2(h, max_chars, bsts_core_read_utf8_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_write__utf8(BValue h, BValue s)
{
  return bsts_prog_effect2(h, s, bsts_core_write_utf8_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_read__bytes(BValue h, BValue max_bytes)
{
  return bsts_prog_effect2(h, max_bytes, bsts_core_read_bytes_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_write__bytes(BValue h, BValue bytes)
{
  return bsts_prog_effect2(h, bytes, bsts_core_write_bytes_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_read__all__bytes(BValue h, BValue chunk_size)
{
  return bsts_prog_effect2(h, chunk_size, bsts_core_read_all_bytes_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_copy__bytes(BValue src, BValue dst, BValue chunk_size, BValue max_total)
{
  return bsts_prog_effect4(src, dst, chunk_size, max_total, bsts_core_copy_bytes_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_flush(BValue h)
{
  return bsts_prog_effect1(h, bsts_core_flush_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_close(BValue h)
{
  return bsts_prog_effect1(h, bsts_core_close_effect);
}

// A Prog effect is a unary callback. Bind the path ABI at the entry
// point instead of inspecting the untagged payload at run time.
#define BSTS_PATH_EFFECTS(fn) \
  static BValue fn##_legacy(BValue arg) { return fn(arg, 0); } \
  static BValue fn##_native(BValue arg) { return fn(arg, 1); }

BSTS_PATH_EFFECTS(bsts_core_open_file_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_open__file(BValue path, BValue mode)
{
  return bsts_prog_effect2(path, mode, bsts_core_open_file_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__open__file(BValue path, BValue mode)
{
  return bsts_prog_effect2(path, mode, bsts_core_open_file_effect_native);
}

BSTS_PATH_EFFECTS(bsts_core_create_temp_file_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_create__temp__file(BValue dir, BValue prefix, BValue suffix)
{
  return bsts_prog_effect3(dir, prefix, suffix, bsts_core_create_temp_file_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__create__temp__file(BValue dir, BValue prefix, BValue suffix)
{
  return bsts_prog_effect3(dir, prefix, suffix, bsts_core_create_temp_file_effect_native);
}

BSTS_PATH_EFFECTS(bsts_core_create_temp_dir_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_create__temp__dir(BValue dir, BValue prefix)
{
  return bsts_prog_effect2(dir, prefix, bsts_core_create_temp_dir_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__create__temp__dir(BValue dir, BValue prefix)
{
  return bsts_prog_effect2(dir, prefix, bsts_core_create_temp_dir_effect_native);
}

BSTS_PATH_EFFECTS(bsts_core_list_dir_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_list__dir(BValue path)
{
  return bsts_prog_effect1(path, bsts_core_list_dir_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__list__dir(BValue path)
{
  return bsts_prog_effect1(path, bsts_core_list_dir_effect_native);
}

BSTS_PATH_EFFECTS(bsts_core_stat_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_stat(BValue path)
{
  return bsts_prog_effect1(path, bsts_core_stat_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__stat(BValue path)
{
  return bsts_prog_effect1(path, bsts_core_stat_effect_native);
}

BSTS_PATH_EFFECTS(bsts_core_mkdir_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_mkdir(BValue path, BValue recursive)
{
  return bsts_prog_effect2(path, recursive, bsts_core_mkdir_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__mkdir(BValue path, BValue recursive)
{
  return bsts_prog_effect2(path, recursive, bsts_core_mkdir_effect_native);
}

BSTS_PATH_EFFECTS(bsts_core_mkdir_with_mode_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_mkdir__with__mode(BValue path, BValue recursive, BValue mode)
{
  return bsts_prog_effect3(path, recursive, mode, bsts_core_mkdir_with_mode_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__mkdir__with__mode(BValue path, BValue recursive, BValue mode)
{
  return bsts_prog_effect3(path, recursive, mode, bsts_core_mkdir_with_mode_effect_native);
}

BSTS_PATH_EFFECTS(bsts_core_remove_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_remove(BValue path, BValue recursive)
{
  return bsts_prog_effect2(path, recursive, bsts_core_remove_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__remove(BValue path, BValue recursive)
{
  return bsts_prog_effect2(path, recursive, bsts_core_remove_effect_native);
}

BSTS_PATH_EFFECTS(bsts_core_rename_effect)

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_rename(BValue from, BValue to)
{
  return bsts_prog_effect2(from, to, bsts_core_rename_effect_legacy);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__rename(BValue from, BValue to)
{
  return bsts_prog_effect2(from, to, bsts_core_rename_effect_native);
}

#undef BSTS_PATH_EFFECTS

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_get__env(BValue name)
{
  return bsts_prog_effect1(name, bsts_core_get_env_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_spawn(BValue cmd, BValue args, BValue stdio)
{
  BValue command = alloc_struct5(cmd, args, bsts_option_none(), alloc_enum0(0), alloc_enum0(0));
  return bsts_prog_effect2(command, stdio, bsts_core_spawn_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_env__names()
{
  return bsts_prog_effect1(bsts_unit_value(), bsts_core_env_names_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_native__spawn__prepared(BValue cmd, BValue stdio)
{
  return bsts_prog_effect2(cmd, stdio, bsts_core_spawn_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_wait(BValue process)
{
  return bsts_prog_effect1(process, bsts_core_wait_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_terminate(BValue process)
{
#ifdef SIGTERM
  int signal_number = SIGTERM;
#else
  int signal_number = 15;
#endif
  return bsts_prog_effect2(
      process,
      bsts_integer_from_int(signal_number),
      bsts_core_stop_process_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_kill(BValue process)
{
#ifdef SIGKILL
  int signal_number = SIGKILL;
#elif defined(SIGTERM)
  int signal_number = SIGTERM;
#else
  int signal_number = 9;
#endif
  return bsts_prog_effect2(
      process,
      bsts_integer_from_int(signal_number),
      bsts_core_stop_process_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_poll(BValue process)
{
  return bsts_prog_effect1(process, bsts_core_poll_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_wait__timeout(BValue process, BValue duration)
{
  return bsts_prog_effect2(process, duration, bsts_core_wait_timeout_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_now__wall()
{
  return bsts_prog_effect1(bsts_unit_value(), bsts_core_now_wall_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_now__mono()
{
  return bsts_prog_effect1(bsts_unit_value(), bsts_core_now_mono_effect);
}

BValue ___bsts_g_Bosatsu_l_IO_l_Core_l_sleep(BValue duration)
{
  return bsts_prog_effect1(duration, bsts_core_sleep_effect);
}
