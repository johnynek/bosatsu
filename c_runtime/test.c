// For the pseudo-terminal functions of <stdlib.h>.
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "bosatsu_runtime.h"
#include "bosatsu_array_internal.h"
#include <limits.h>
#include "bosatsu_ext_Bosatsu_l_Array.h"
#include "bosatsu_ext_Bosatsu_l_Predef.h"
#include "bosatsu_ext_Bosatsu_l_Num_l_Float64.h"
#include "bosatsu_ext_Bosatsu_l_Num_l_Int64.h"
#include "bosatsu_ext_Bosatsu_l_IO_l_Core.h"
#include "bosatsu_ext_Bosatsu_l_Bytes.h"
#include "bosatsu_ext_Bosatsu_l_Proto_l_Wire.h"
#include "bosatsu_ext_Bosatsu_l_Prog.h"
#include "bosatsu_ext_Bosatsu_l_Prog_l_Concurrent.h"
#include "bosatsu_ext_Bosatsu_l_Prog_internal.h"
#include "bosatsu_utf8_internal.h"
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <errno.h>
#include <math.h>
#include <stdatomic.h>
#include <uv.h>
#if !defined(_WIN32)
#include <fcntl.h>
#include <signal.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/resource.h>
#include <pthread.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/utsname.h>
#include <sys/wait.h>
#include <dirent.h>
#include <pwd.h>
#include <unistd.h>
#endif
#include "bosatsu_alloc_internal.h"

unsigned int bsts_core_test_uv_io_chunk_size(size_t len);
uint64_t bsts_core_test_timeout_millis_from_nanos(BValue nanos_value);

void assert(_Bool cond, const char* message) {
  if (!cond) {
    printf("%s\n", message);
    exit(1);
  }
}

void assert_string_equals(BValue got, const char* expected, const char* message) {
  BValue exp = bsts_string_from_utf8_bytes_static(strlen(expected), expected);
  if (bsts_string_cmp(got, exp) != 0) {
    printf("%s\nexpected: %s\ngot: ", message, expected);
    bsts_string_println(got);
    exit(1);
  }
}

void assert_int_string(BValue v, const char* expected, const char* message) {
  BValue s = bsts_integer_to_string(v);
  assert_string_equals(s, expected, message);
}

void assert_string_bytes(BValue got, const char* expected, size_t expected_len, const char* message) {
  BSTS_String_View view = bsts_string_view_ref(&got);
  size_t got_len = view.len;
  const char* got_bytes = view.bytes;
  if (got_len != expected_len || (expected_len > 0 && memcmp(got_bytes, expected, expected_len) != 0)) {
    printf("%s\nexpected len: %zu\ngot len: %zu\n", message, expected_len, got_len);
    exit(1);
  }
}

void assert_option_int(BValue opt, const char* expected, const char* message) {
  if (!bsts_option_is_some(opt)) {
    printf("%s\nexpected: Some(%s)\n", message, expected);
    exit(1);
  }
  BValue v = bsts_option_get(opt);
  assert_int_string(v, expected, message);
}

void assert_option_none(BValue opt, const char* message) {
  if (bsts_option_is_some(opt)) {
    printf("%s\nexpected: None\n", message);
    exit(1);
  }
}

void assert_u64_equals(uint64_t got, uint64_t expected, const char* message) {
  if (got != expected) {
    printf("%s\nexpected: %llu\ngot: %llu\n", message, (unsigned long long)expected, (unsigned long long)got);
    exit(1);
  }
}

void assert_int64_bits(BValue value, uint64_t expected, const char* message) {
  assert_u64_equals(bsts_int64_to_bits(value), expected, message);
}

static void test_io_core_uv_chunk_sizes(void) {
  assert(
      bsts_core_test_uv_io_chunk_size(0) == 0U,
      "IO/Core libuv chunk size should preserve zero-length buffers");
  assert(
      bsts_core_test_uv_io_chunk_size((size_t)INT_MAX) == (unsigned int)INT_MAX,
      "IO/Core libuv chunk size should allow INT_MAX-byte buffers");
#if SIZE_MAX > INT_MAX
  assert(
      bsts_core_test_uv_io_chunk_size((size_t)INT_MAX + 1U) == (unsigned int)INT_MAX,
      "IO/Core libuv chunk size should cap buffers above INT_MAX");
#endif
#if SIZE_MAX > UINT_MAX
  assert(
      bsts_core_test_uv_io_chunk_size((size_t)UINT_MAX + 1U) == (unsigned int)INT_MAX,
      "IO/Core libuv chunk size should not wrap 4GB buffers to zero");
#endif

  assert_u64_equals(
      bsts_core_test_timeout_millis_from_nanos(bsts_integer_from_int(1)),
      1ULL,
      "IO/Core timeout conversion should round positive sub-ms durations up");
  assert_u64_equals(
      bsts_core_test_timeout_millis_from_nanos(bsts_integer_from_int(1000001)),
      2ULL,
      "IO/Core timeout conversion should round partial milliseconds up");
  BValue two_to_64 = bsts_integer_shift_left(
      bsts_integer_from_int(1),
      bsts_integer_from_int(64));
  assert_u64_equals(
      bsts_core_test_timeout_millis_from_nanos(two_to_64),
      UINT64_C(18446744073710),
      "IO/Core timeout conversion should not wrap 2^64ns to zero");
  BValue max_timer_nanos = bsts_integer_times(
      bsts_integer_from_uint64(UINT64_MAX),
      bsts_integer_from_int(1000000));
  assert_u64_equals(
      bsts_core_test_timeout_millis_from_nanos(
          bsts_integer_add(max_timer_nanos, bsts_integer_from_int(1))),
      UINT64_MAX,
      "IO/Core timeout conversion should clamp above the max finite timer delay");
}

void assert_option_int64_bits(BValue opt, uint64_t expected, const char* message) {
  if (!bsts_option_is_some(opt)) {
    printf("%s\nexpected: Some(Int64)\n", message);
    exit(1);
  }
  assert_int64_bits(bsts_option_get(opt), expected, message);
}

void assert_is_small_int(BValue value, const char* message) {
  if ((value & (BValue)0x1) != (BValue)0x1) {
    printf("%s\nexpected small-int immediate\n", message);
    exit(1);
  }
}

void assert_is_big_int(BValue value, const char* message) {
  if ((value & (BValue)0x1) != (BValue)0x0) {
    printf("%s\nexpected heap-backed integer\n", message);
    exit(1);
  }
}

static BValue prog_assoc_pure_fn(BValue arg) {
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static BValue prog_assoc_raise_fn(BValue arg) {
  return bsts_glob_Bosatsu_l_Prog_l_raise__error(arg);
}

static BValue prog_runner_pure_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(7));
}

static BValue prog_runner_raise_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_raise__error(
      bsts_string_from_utf8_bytes_static(4, "boom"));
}

static BValue prog_runner_main_success_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(3));
}

static BValue prog_runner_main_args_fn(BValue arg) {
  if (bsts_list_is_empty(arg)) {
    printf("Prog main should receive argv as a non-empty list\n");
    exit(1);
  }
  assert_string_equals(
      bsts_list_head(arg),
      "bosatsu",
      "Prog main should preserve argv[0]");
  BValue second = bsts_list_tail(arg);
  if (bsts_list_is_empty(second)) {
    printf("Prog main should receive argv[1]\n");
    exit(1);
  }
  assert_string_equals(
      bsts_list_head(second),
      "uv",
      "Prog main should preserve argv[1]");
  assert(
      bsts_list_is_empty(bsts_list_tail(second)),
      "Prog main should terminate argv list after argc entries");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(9));
}

static BValue prog_runner_test_args_empty_fn(BValue arg) {
  assert(
      bsts_list_is_empty(arg),
      "Prog test runner should invoke tests with an empty argv list");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(8));
}

static BValue prog_runner_fm_success_fn(BValue arg) {
  return bsts_glob_Bosatsu_l_Prog_l_pure(
      bsts_integer_add(arg, bsts_integer_from_int(1)));
}

static BValue prog_runner_unreachable_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_raise__error(
      bsts_string_from_utf8_bytes_static(11, "unreachable"));
}

static BValue prog_runner_recover_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(11));
}

#if !defined(_WIN32)
static void prog_runner_custom_signal(int signo) {
  (void)signo;
}

static BValue prog_runner_signal_effect_fn(BValue arg) {
  struct sigaction action;
  assert(sigaction(SIGPIPE, NULL, &action) == 0 && action.sa_handler == prog_runner_custom_signal,
      "Prog should preserve a host's existing handler");
  assert(sigaction(SIGXFSZ, NULL, &action) == 0 &&
      action.sa_handler != SIG_DFL && action.sa_handler != SIG_IGN,
      "Prog should catch default fatal write signals without ignoring them in children");
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static BValue prog_runner_signal_test_fn(BValue arg) {
  return alloc_enum2(5, arg, alloc_boxed_pure_fn1(prog_runner_signal_effect_fn));
}
#endif

static BValue prog_runner_sync_effect_success_fn(BValue arg) {
  return bsts_glob_Bosatsu_l_Prog_l_pure(
      bsts_integer_add(arg, bsts_integer_from_int(2)));
}

static BValue prog_runner_sync_effect_raise_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_raise__error(
      bsts_string_from_utf8_bytes_static(9, "sync fail"));
}

static BValue prog_runner_sync_effect_success_test_fn(BValue arg) {
  (void)arg;
  return alloc_enum2(
      5,
      bsts_integer_from_int(40),
      alloc_boxed_pure_fn1(prog_runner_sync_effect_success_fn));
}

static BValue prog_runner_sync_effect_recover_test_fn(BValue arg) {
  (void)arg;
  BValue effect = alloc_enum2(
      5,
      bsts_unit_value(),
      alloc_boxed_pure_fn1(prog_runner_sync_effect_raise_fn));
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      effect,
      alloc_boxed_pure_fn1(prog_runner_recover_fn));
}

static int prog_runner_async_effect_calls = 0;
static volatile BValue prog_runner_async_gc_sink = (BValue)0;

typedef struct {
  uv_timer_t timer;
  BValue result;
  _Bool is_error;
  _Bool double_complete;
} ProgRunnerAsyncRequest;

static void prog_runner_stress_gc_while_suspended(ProgRunnerAsyncRequest *request) {
  BValue acc = bsts_list_empty();
  for (int i = 0; i < 2048; i++) {
    acc = bsts_list_cons(bsts_integer_from_int(i), acc);
    if ((i % 128) == 0) {
      GC_gcollect();
    }
  }
  prog_runner_async_gc_sink = acc;
  GC_gcollect();
  GC_reachable_here(request->result);
}

static void prog_runner_async_close_cb(uv_handle_t *handle) {
  (void)handle;
}

static void prog_runner_async_timer_cb(uv_timer_t *timer) {
  BSTS_Prog_Suspended *suspended = (BSTS_Prog_Suspended *)timer->data;
  ProgRunnerAsyncRequest *request =
      BSTS_PTR(ProgRunnerAsyncRequest, bsts_Bosatsu_Prog_suspended_request(suspended));
  assert(
      bsts_Bosatsu_Prog_suspended_loop(suspended) == uv_handle_get_loop((uv_handle_t *)timer),
      "async completion should run on the suspended Prog owner loop");
  uv_timer_stop(timer);
  uv_close((uv_handle_t *)timer, prog_runner_async_close_cb);

  prog_runner_stress_gc_while_suspended(request);

  if (request->is_error) {
    bsts_Bosatsu_Prog_suspended_error(suspended, request->result);
  } else {
    bsts_Bosatsu_Prog_suspended_success(suspended, request->result);
  }

  if (request->double_complete) {
    bsts_Bosatsu_Prog_suspended_success(suspended, bsts_integer_from_int(2));
  }
}

static int prog_runner_async_start(BSTS_Prog_Suspended *suspended) {
  ProgRunnerAsyncRequest *request =
      BSTS_PTR(ProgRunnerAsyncRequest, bsts_Bosatsu_Prog_suspended_request(suspended));
  int timer_result = uv_timer_init(
      bsts_Bosatsu_Prog_suspended_loop(suspended),
      &request->timer);
  if (timer_result != 0) {
    return timer_result;
  }

  request->timer.data = suspended;
  return uv_timer_start(&request->timer, prog_runner_async_timer_cb, 0, 0);
}

static BValue prog_runner_suspend_request(BValue result, _Bool is_error, _Bool double_complete) {
  ProgRunnerAsyncRequest *request =
      (ProgRunnerAsyncRequest *)GC_malloc(sizeof(ProgRunnerAsyncRequest));
  if (request == NULL) {
    perror("GC_malloc failure in prog_runner_suspend_request");
    exit(1);
  }

  request->result = result;
  request->is_error = is_error;
  request->double_complete = double_complete;
  return bsts_Bosatsu_Prog_suspend(
      BSTS_VALUE_FROM_PTR(request),
      prog_runner_async_start);
}

static BValue prog_runner_async_success_effect_fn(BValue arg) {
  prog_runner_async_effect_calls += 1;
  return prog_runner_suspend_request(
      bsts_integer_add(arg, bsts_integer_from_int(30)),
      0,
      0);
}

static BValue prog_runner_async_error_effect_fn(BValue arg) {
  (void)arg;
  prog_runner_async_effect_calls += 1;
  return prog_runner_suspend_request(
      bsts_string_from_utf8_bytes_static(10, "async fail"),
      1,
      0);
}

static BValue prog_runner_async_double_complete_effect_fn(BValue arg) {
  (void)arg;
  return prog_runner_suspend_request(bsts_integer_from_int(1), 0, 1);
}

static int prog_runner_async_start_fail(BSTS_Prog_Suspended *suspended) {
  (void)suspended;
  return UV_EINVAL;
}

static BValue prog_runner_async_start_fail_effect_fn(BValue arg) {
  (void)arg;
  return bsts_Bosatsu_Prog_suspend(
      bsts_unit_value(),
      prog_runner_async_start_fail);
}

static int prog_runner_async_never_complete_start(BSTS_Prog_Suspended *suspended) {
  (void)suspended;
  return 0;
}

static BValue prog_runner_async_never_complete_effect_fn(BValue arg) {
  (void)arg;
  return bsts_Bosatsu_Prog_suspend(
      bsts_unit_value(),
      prog_runner_async_never_complete_start);
}

static void prog_runner_async_unref_timer_cb(uv_timer_t *timer) {
  (void)timer;
  printf("unreferenced unfinished Prog timer unexpectedly fired\n");
  abort();
}

static int prog_runner_async_unref_start(BSTS_Prog_Suspended *suspended) {
  ProgRunnerAsyncRequest *request =
      BSTS_PTR(ProgRunnerAsyncRequest, bsts_Bosatsu_Prog_suspended_request(suspended));
  int timer_result = uv_timer_init(
      bsts_Bosatsu_Prog_suspended_loop(suspended),
      &request->timer);
  if (timer_result != 0) {
    return timer_result;
  }

  request->timer.data = suspended;
  timer_result = uv_timer_start(
      &request->timer,
      prog_runner_async_unref_timer_cb,
      60000,
      0);
  if (timer_result != 0) {
    return timer_result;
  }

  uv_unref((uv_handle_t *)&request->timer);
  return 0;
}

static BValue prog_runner_async_unref_effect_fn(BValue arg) {
  (void)arg;
  ProgRunnerAsyncRequest *request =
      (ProgRunnerAsyncRequest *)GC_malloc(sizeof(ProgRunnerAsyncRequest));
  if (request == NULL) {
    perror("GC_malloc failure in prog_runner_async_unref_effect_fn");
    exit(1);
  }

  request->result = bsts_unit_value();
  request->is_error = 0;
  request->double_complete = 0;
  return bsts_Bosatsu_Prog_suspend(
      BSTS_VALUE_FROM_PTR(request),
      prog_runner_async_unref_start);
}

static BValue prog_runner_async_after_success_fn(BValue arg) {
  assert(
      prog_runner_async_effect_calls > 0,
      "async continuation should run only after effect callback has been scheduled");
  return bsts_glob_Bosatsu_l_Prog_l_pure(
      bsts_integer_add(arg, bsts_integer_from_int(1)));
}

static BValue prog_runner_async_success_test_fn(BValue arg) {
  (void)arg;
  BValue effect = alloc_enum2(
      5,
      bsts_integer_from_int(10),
      alloc_boxed_pure_fn1(prog_runner_async_success_effect_fn));
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      effect,
      alloc_boxed_pure_fn1(prog_runner_async_after_success_fn));
}

static BValue prog_runner_async_error_recover_test_fn(BValue arg) {
  (void)arg;
  BValue effect = alloc_enum2(
      5,
      bsts_unit_value(),
      alloc_boxed_pure_fn1(prog_runner_async_error_effect_fn));
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      effect,
      alloc_boxed_pure_fn1(prog_runner_recover_fn));
}

static BValue prog_runner_async_double_complete_test_fn(BValue arg) {
  (void)arg;
  return alloc_enum2(
      5,
      bsts_unit_value(),
      alloc_boxed_pure_fn1(prog_runner_async_double_complete_effect_fn));
}

static BValue prog_runner_async_start_fail_test_fn(BValue arg) {
  (void)arg;
  return alloc_enum2(
      5,
      bsts_unit_value(),
      alloc_boxed_pure_fn1(prog_runner_async_start_fail_effect_fn));
}

static BValue prog_runner_async_never_complete_test_fn(BValue arg) {
  (void)arg;
  return alloc_enum2(
      5,
      bsts_unit_value(),
      alloc_boxed_pure_fn1(prog_runner_async_never_complete_effect_fn));
}

static BValue prog_runner_async_unref_test_fn(BValue arg) {
  (void)arg;
  return alloc_enum2(
      5,
      bsts_unit_value(),
      alloc_boxed_pure_fn1(prog_runner_async_unref_effect_fn));
}

static BValue prog_runner_flatmap_after_pure_test_fn(BValue arg) {
  (void)arg;
  BValue step = alloc_boxed_pure_fn1(prog_runner_fm_success_fn);
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(4)),
      step);
}

static BValue prog_runner_flatmap_after_raise_test_fn(BValue arg) {
  (void)arg;
  BValue step = alloc_boxed_pure_fn1(prog_runner_unreachable_fn);
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_Prog_l_raise__error(
          bsts_string_from_utf8_bytes_static(5, "error")),
      step);
}

static BValue prog_runner_recover_after_raise_test_fn(BValue arg) {
  (void)arg;
  BValue recover = alloc_boxed_pure_fn1(prog_runner_recover_fn);
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      bsts_glob_Bosatsu_l_Prog_l_raise__error(
          bsts_string_from_utf8_bytes_static(5, "error")),
      recover);
}

static BValue prog_runner_recover_after_pure_test_fn(BValue arg) {
  (void)arg;
  BValue recover = alloc_boxed_pure_fn1(prog_runner_unreachable_fn);
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(13)),
      recover);
}

static BValue io_core_now_wall_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Time_l_now__wall();
}

static BValue io_core_now_mono_second_fn(BValue *slots, BValue second) {
  BValue first = slots[0];
  assert(
      bsts_integer_cmp(second, first) >= 0,
      "IO/Core now_mono should not move backward within a Prog");
  return bsts_glob_Bosatsu_l_Prog_l_pure(second);
}

static BValue io_core_now_mono_first_fn(BValue first) {
  BValue slots[1] = { first };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Time_l_now__mono(),
      alloc_closure1(1, slots, io_core_now_mono_second_fn));
}

static BValue io_core_now_mono_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Time_l_now__mono(),
      alloc_boxed_pure_fn1(io_core_now_mono_first_fn));
}

static BValue spawn_inherited(BValue program, BValue args, BValue stdio) {
  // PreparedCommand with no directory override, no replacement and no edits.
  BValue cmd = alloc_struct5(program, args, bsts_option_none(), bsts_bool(0), bsts_list_empty());
  return bsts_glob_Bosatsu_l_IO_l_Process_l_native__spawn__prepared(cmd, stdio);
}

static BValue io_core_get_env_present_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_get__env(
      bsts_string_from_utf8_bytes_static(26, "BOSATSU_C_RUNTIME_TEST_ENV"));
}

static BValue io_core_get_env_empty_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_get__env(
      bsts_string_from_utf8_bytes_static(32, "BOSATSU_C_RUNTIME_TEST_ENV_EMPTY"));
}

static BValue io_core_get_env_long_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_get__env(
      bsts_string_from_utf8_bytes_static(31, "BOSATSU_C_RUNTIME_TEST_ENV_LONG"));
}

static BValue io_core_get_env_absent_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_get__env(
      bsts_string_from_utf8_bytes_static(33, "BOSATSU_C_RUNTIME_TEST_ENV_ABSENT"));
}

static int io_core_sleep_continuations = 0;

static BValue io_core_sleep_zero_after_fn(BValue arg) {
  (void)arg;
  io_core_sleep_continuations += 1;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(17));
}

static BValue io_core_sleep_zero_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(bsts_integer_from_int(0)),
      alloc_boxed_pure_fn1(io_core_sleep_zero_after_fn));
}

static BValue io_core_sleep_positive_after_fn(BValue arg) {
  (void)arg;
  io_core_sleep_continuations += 1;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(23));
}

static BValue io_core_sleep_positive_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(bsts_integer_from_int(2000000)),
      alloc_boxed_pure_fn1(io_core_sleep_positive_after_fn));
}

static BValue io_core_sleep_repeat_third_fn(BValue arg) {
  (void)arg;
  io_core_sleep_continuations += 1;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(31));
}

static BValue io_core_sleep_repeat_second_fn(BValue arg) {
  (void)arg;
  io_core_sleep_continuations += 1;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(bsts_integer_from_int(0)),
      alloc_boxed_pure_fn1(io_core_sleep_repeat_third_fn));
}

static BValue io_core_sleep_repeat_first_fn(BValue arg) {
  (void)arg;
  io_core_sleep_continuations += 1;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(bsts_integer_from_int(1000000)),
      alloc_boxed_pure_fn1(io_core_sleep_repeat_second_fn));
}

static BValue io_core_sleep_repeat_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(bsts_integer_from_int(0)),
      alloc_boxed_pure_fn1(io_core_sleep_repeat_first_fn));
}

static BValue io_core_list_cons(BValue head, BValue tail) {
  return bsts_list_cons(head, tail);
}

static BValue io_core_string_list2(const char *a, const char *b) {
  return io_core_list_cons(
      bsts_string_from_utf8_bytes_static(strlen(a), a),
      io_core_list_cons(
          bsts_string_from_utf8_bytes_static(strlen(b), b),
          bsts_list_empty()));
}

static BValue io_core_null_stdio_config(void) {
  return alloc_struct3(alloc_enum0(2), alloc_enum0(2), alloc_enum0(2));
}

static BValue io_core_wait_spawned_process_fn(BValue spawn_result) {
  return bsts_glob_Bosatsu_l_IO_l_Process_l_wait(get_struct_index(spawn_result, 0));
}

static BValue io_core_spawn_wait_shell_exit(int exit_code) {
  char script[32];
  snprintf(script, sizeof(script), "exit %d", exit_code);
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", script),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_wait_spawned_process_fn));
}

static BValue io_core_spawn_wait_zero_test_fn(BValue arg) {
  (void)arg;
  return io_core_spawn_wait_shell_exit(0);
}

static BValue io_core_spawn_wait_nonzero_test_fn(BValue arg) {
  (void)arg;
  return io_core_spawn_wait_shell_exit(7);
}

static BValue io_core_spawn_wait_127_test_fn(BValue arg) {
  (void)arg;
  return io_core_spawn_wait_shell_exit(127);
}

static BValue io_core_spawn_wait_repeated_second_fn(BValue* slots, BValue second) {
  assert(
      bsts_integer_cmp(second, slots[0]) == 0,
      "IO/Core repeated wait should preserve the same child exit code on second wait");
  return bsts_glob_Bosatsu_l_Prog_l_pure(second);
}

static BValue io_core_spawn_wait_repeated_first_fn(BValue* slots, BValue first) {
  assert(
      bsts_integer_cmp(first, slots[1]) == 0,
      "IO/Core repeated wait should preserve the expected child exit code on first wait");
  BValue next_slots[1] = { first };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]),
      alloc_closure1(1, next_slots, io_core_spawn_wait_repeated_second_fn));
}

static BValue io_core_spawn_wait_repeated_process_fn(BValue* slots, BValue spawn_result) {
  BValue process = get_struct_index(spawn_result, 0);
  BValue next_slots[2] = { process, slots[0] };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(process),
      alloc_closure1(2, next_slots, io_core_spawn_wait_repeated_first_fn));
}

static BValue io_core_spawn_wait_repeated_shell_exit(int exit_code) {
  char script[32];
  snprintf(script, sizeof(script), "exit %d", exit_code);
  BValue slots[1] = { bsts_integer_from_int(exit_code) };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", script),
          io_core_null_stdio_config()),
      alloc_closure1(1, slots, io_core_spawn_wait_repeated_process_fn));
}

static BValue io_core_spawn_wait_repeated_zero_test_fn(BValue arg) {
  (void)arg;
  return io_core_spawn_wait_repeated_shell_exit(0);
}

static BValue io_core_spawn_wait_repeated_nonzero_test_fn(BValue arg) {
  (void)arg;
  return io_core_spawn_wait_repeated_shell_exit(7);
}

static void io_core_assert_stop_result(BValue value, int expected, const char* message) {
  if (bsts_tag_of(value) != expected) {
    printf("%s\nexpected StopResult variant: %d\ngot: %u\n", message, expected, bsts_tag_of(value));
    exit(1);
  }
}

static BValue io_core_spawn_stable_status_final_wait_fn(BValue* slots, BValue status) {
  assert(
      bsts_integer_cmp(status, slots[1]) == 0,
      "IO/Core final repeated wait should return the cached child status");
  return bsts_glob_Bosatsu_l_Prog_l_pure(status);
}

static BValue io_core_spawn_stable_status_wait_timeout_fn(BValue* slots, BValue opt) {
  if (!bsts_option_is_some(opt)) {
    printf("IO/Core wait_timeout after recorded exit should return Some(cached status)\nexpected: Some\n");
    exit(1);
  }
  assert(
      bsts_integer_cmp(bsts_option_get(opt), slots[1]) == 0,
      "IO/Core wait_timeout after recorded exit should return the cached child status");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]),
      alloc_closure1(2, slots, io_core_spawn_stable_status_final_wait_fn));
}

static BValue io_core_spawn_stable_status_second_poll_fn(BValue* slots, BValue opt) {
  if (!bsts_option_is_some(opt)) {
    printf("IO/Core repeated poll after recorded exit should return Some(cached status)\nexpected: Some\n");
    exit(1);
  }
  assert(
      bsts_integer_cmp(bsts_option_get(opt), slots[1]) == 0,
      "IO/Core repeated poll after recorded exit should return the cached child status");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait__timeout(slots[0], bsts_integer_from_int(0)),
      alloc_closure1(2, slots, io_core_spawn_stable_status_wait_timeout_fn));
}

static BValue io_core_spawn_stable_status_first_poll_fn(BValue* slots, BValue opt) {
  if (!bsts_option_is_some(opt)) {
    printf("IO/Core poll after recorded exit should return Some(cached status)\nexpected: Some\n");
    exit(1);
  }
  assert(
      bsts_integer_cmp(bsts_option_get(opt), slots[1]) == 0,
      "IO/Core poll after recorded exit should return the cached child status");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_poll(slots[0]),
      alloc_closure1(2, slots, io_core_spawn_stable_status_second_poll_fn));
}

static BValue io_core_spawn_assert_stable_status(BValue process, BValue status) {
  BValue slots[2] = { process, status };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_poll(process),
      alloc_closure1(2, slots, io_core_spawn_stable_status_first_poll_fn));
}

static BValue io_core_spawn_poll_after_wait_fn(BValue* slots, BValue status) {
  assert(
      bsts_integer_cmp(status, bsts_integer_from_int(3)) == 0,
      "IO/Core poll test wait should observe the child status");
  return io_core_spawn_assert_stable_status(slots[0], status);
}

static BValue io_core_spawn_poll_before_wait_fn(BValue* slots, BValue opt) {
  assert_option_none(opt, "IO/Core poll before exit should return None");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]),
      alloc_closure1(1, slots, io_core_spawn_poll_after_wait_fn));
}

static BValue io_core_spawn_poll_process_fn(BValue spawn_result) {
  BValue process = get_struct_index(spawn_result, 0);
  BValue slots[1] = { process };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_poll(process),
      alloc_closure1(1, slots, io_core_spawn_poll_before_wait_fn));
}

static BValue io_core_spawn_poll_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "sleep 1; exit 3"),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_spawn_poll_process_fn));
}

static BValue io_core_spawn_wait_timeout_wait_fn(BValue* slots, BValue status) {
  assert(
      bsts_integer_cmp(status, bsts_integer_from_int(4)) == 0,
      "IO/Core wait_timeout should not consume the later child status");
  return io_core_spawn_assert_stable_status(slots[0], status);
}

static BValue io_core_spawn_wait_timeout_none_fn(BValue* slots, BValue opt) {
  assert_option_none(opt, "IO/Core wait_timeout should return None when the timer wins");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]),
      alloc_closure1(1, slots, io_core_spawn_wait_timeout_wait_fn));
}

static BValue io_core_spawn_wait_timeout_process_fn(BValue spawn_result) {
  BValue process = get_struct_index(spawn_result, 0);
  BValue slots[1] = { process };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait__timeout(process, bsts_integer_from_int(1000000)),
      alloc_closure1(1, slots, io_core_spawn_wait_timeout_none_fn));
}

static BValue io_core_spawn_wait_timeout_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "sleep 1; exit 4"),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_spawn_wait_timeout_process_fn));
}

static BValue io_core_spawn_wait_timeout_nonpositive_kill_fn(BValue* slots, BValue opt);

static BValue io_core_spawn_wait_timeout_zero_fn(BValue* slots, BValue opt) {
  assert_option_none(opt, "IO/Core zero wait_timeout should return None for a running child");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait__timeout(slots[0], bsts_integer_from_int(-1000000)),
      alloc_closure1(1, slots, io_core_spawn_wait_timeout_nonpositive_kill_fn));
}

static BValue io_core_spawn_wait_timeout_zero_wait_fn(BValue* slots, BValue stop_result) {
  io_core_assert_stop_result(
      stop_result,
      0,
      "IO/Core kill after non-positive wait_timeout should return StopSent");
  return bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]);
}

static BValue io_core_spawn_wait_timeout_nonpositive_kill_fn(BValue* slots, BValue opt) {
  assert_option_none(opt, "IO/Core non-positive wait_timeout should return None for a running child");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_kill(slots[0]),
      alloc_closure1(1, slots, io_core_spawn_wait_timeout_zero_wait_fn));
}

static BValue io_core_spawn_wait_timeout_zero_process_fn(BValue spawn_result) {
  BValue process = get_struct_index(spawn_result, 0);
  BValue slots[1] = { process };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait__timeout(process, bsts_integer_from_int(0)),
      alloc_closure1(1, slots, io_core_spawn_wait_timeout_zero_fn));
}

static BValue io_core_spawn_wait_timeout_zero_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "sleep 10"),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_spawn_wait_timeout_zero_process_fn));
}

static BValue io_core_spawn_stop_wait_fn(BValue* slots, BValue status) {
  assert(
      bsts_integer_cmp(status, bsts_integer_from_int(0)) != 0,
      "IO/Core stop followed by wait should observe a non-zero stopped status");
  return io_core_spawn_assert_stable_status(slots[0], status);
}

static BValue io_core_spawn_terminate_sent_fn(BValue* slots, BValue stop_result) {
  io_core_assert_stop_result(
      stop_result,
      0,
      "IO/Core terminate should return StopSent for a running child");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]),
      alloc_closure1(1, slots, io_core_spawn_stop_wait_fn));
}

static BValue io_core_spawn_terminate_process_fn(BValue spawn_result) {
  BValue process = get_struct_index(spawn_result, 0);
  BValue slots[1] = { process };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_terminate(process),
      alloc_closure1(1, slots, io_core_spawn_terminate_sent_fn));
}

static BValue io_core_spawn_terminate_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "sleep 10"),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_spawn_terminate_process_fn));
}

static BValue io_core_spawn_kill_sent_fn(BValue* slots, BValue stop_result) {
  io_core_assert_stop_result(
      stop_result,
      0,
      "IO/Core kill should return StopSent for a running child");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]),
      alloc_closure1(1, slots, io_core_spawn_stop_wait_fn));
}

static BValue io_core_spawn_kill_process_fn(BValue spawn_result) {
  BValue process = get_struct_index(spawn_result, 0);
  BValue slots[1] = { process };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_kill(process),
      alloc_closure1(1, slots, io_core_spawn_kill_sent_fn));
}

static BValue io_core_spawn_kill_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "sleep 10"),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_spawn_kill_process_fn));
}

static BValue io_core_spawn_already_exited_final_wait_fn(BValue* slots, BValue stop_result) {
  io_core_assert_stop_result(
      stop_result,
      1,
      "IO/Core kill after recorded exit should return AlreadyExited");
  return io_core_spawn_assert_stable_status(slots[0], slots[1]);
}

static BValue io_core_spawn_already_exited_kill_fn(BValue* slots, BValue stop_result) {
  io_core_assert_stop_result(
      stop_result,
      1,
      "IO/Core terminate after recorded exit should return AlreadyExited");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_kill(slots[0]),
      alloc_closure1(2, slots, io_core_spawn_already_exited_final_wait_fn));
}

static BValue io_core_spawn_already_exited_wait_fn(BValue* slots, BValue status) {
  assert(
      bsts_integer_cmp(status, bsts_integer_from_int(0)) == 0,
      "IO/Core already-exited stop test should first record zero child status");
  BValue next_slots[2] = { slots[0], status };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_terminate(slots[0]),
      alloc_closure1(2, next_slots, io_core_spawn_already_exited_kill_fn));
}

static BValue io_core_spawn_already_exited_process_fn(BValue spawn_result) {
  BValue process = get_struct_index(spawn_result, 0);
  BValue slots[1] = { process };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(process),
      alloc_closure1(1, slots, io_core_spawn_already_exited_wait_fn));
}

static BValue io_core_spawn_already_exited_stop_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "exit 0"),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_spawn_already_exited_process_fn));
}

static BValue io_core_spawn_drop_process_after_fn(BValue spawn_result) {
  (void)spawn_result;
  GC_gcollect();
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(0));
}

static BValue io_core_spawn_drop_process_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "sleep 1; exit 0"),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_spawn_drop_process_after_fn));
}

static BValue io_core_wait_after_gc_fn(BValue spawn_result) {
  BValue process = get_struct_index(spawn_result, 0);
  GC_gcollect();
  BValue wait = bsts_glob_Bosatsu_l_IO_l_Process_l_wait(process);
  GC_reachable_here(spawn_result);
  return wait;
}

static BValue io_core_spawn_wait_after_gc_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "sleep 1; exit 5"),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_core_wait_after_gc_fn));
}

static BValue io_core_spawn_missing_test_fn(BValue arg) {
  (void)arg;
  const char *missing = "/tmp/bosatsu-missing-command-2358";
  return spawn_inherited(
      bsts_string_from_utf8_bytes_static(strlen(missing), missing),
      bsts_list_empty(),
      io_core_null_stdio_config());
}

static volatile BValue io_core_spawn_recover_alloc_sink = (BValue)0;

static BValue io_core_spawn_missing_recover_after_gc_fn(BValue error) {
  assert(
      get_variant(error) == 0,
      "IO/Core spawn missing-command recovery should receive NotFound");
  GC_gcollect();

  BValue acc = bsts_list_empty();
  for (int i = 0; i < 4096; i++) {
    acc = io_core_list_cons(bsts_integer_from_int(i), acc);
    if ((i % 128) == 0) {
      GC_gcollect();
    }
  }
  io_core_spawn_recover_alloc_sink = acc;
  GC_gcollect();
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(0));
}

static BValue io_core_spawn_missing_recover_after_gc_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      io_core_spawn_missing_test_fn(arg),
      alloc_boxed_pure_fn1(io_core_spawn_missing_recover_after_gc_fn));
}

static BValue io_core_wait_invalid_process_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Process_l_wait(bsts_integer_from_int(42));
}

static char io_core_file_missing_path[PATH_MAX];
static char io_core_file_existing_path[PATH_MAX];
static char io_core_file_close_path[PATH_MAX];
static char io_core_file_closed_read_path[PATH_MAX];
static char io_core_file_utf8_path[PATH_MAX];
static char io_core_file_utf8_link_path[PATH_MAX];
static char io_core_file_made_path[PATH_MAX];
static char io_core_file_made_link_path[PATH_MAX];
static char io_core_file_bytes_path[PATH_MAX];
static char io_core_file_empty_path[PATH_MAX];
static char io_core_file_copy_src_path[PATH_MAX];
static char io_core_file_copy_dst_path[PATH_MAX];
static char io_core_file_copy_limit_dst_path[PATH_MAX];
static char io_core_file_invalid_utf8_path[PATH_MAX];
static char io_core_file_utf8_split_path[PATH_MAX];
static char io_core_file_write_only_path[PATH_MAX];
static char io_core_file_read_only_path[PATH_MAX];
static char io_core_file_temp_created_path[PATH_MAX];
static char io_core_dir_root_path[PATH_MAX];
static char io_core_dir_missing_path[PATH_MAX];
static char io_core_dir_mkdir_path[PATH_MAX];
static char io_core_dir_mkdir_nested_path[PATH_MAX];
static char io_core_dir_mode_path[PATH_MAX];
static char io_core_dir_list_path[PATH_MAX];
static char io_core_dir_list_a_path[PATH_MAX];
static char io_core_dir_list_b_path[PATH_MAX];
static char io_core_dir_stat_file_path[PATH_MAX];
static char io_core_dir_stat_symlink_path[PATH_MAX];
static char io_core_dir_remove_file_path[PATH_MAX];
static char io_core_dir_remove_nonempty_path[PATH_MAX];
static char io_core_dir_remove_nonempty_child_path[PATH_MAX];
static char io_core_dir_remove_tree_path[PATH_MAX];
static char io_core_dir_remove_tree_child_path[PATH_MAX];
static char io_core_dir_remove_tree_file_path[PATH_MAX];
static char io_core_dir_rename_from_path[PATH_MAX];
static char io_core_dir_rename_to_path[PATH_MAX];
static char io_core_dir_temp_created_path[PATH_MAX];

static BValue io_core_bytes_value(const uint8_t* data, int len) {
  uint8_t* owned = NULL;
  if (len > 0) {
    owned = (uint8_t*)GC_malloc_atomic((size_t)len);
    if (owned == NULL) {
      perror("GC_malloc_atomic failure in io_core_bytes_value");
      exit(1);
    }
    memcpy(owned, data, (size_t)len);
  }
  return bsts_bytes_wrap(owned, (size_t)len);
}

static BValue io_core_path_value(const char* path) {
  return io_core_bytes_value((const uint8_t*)path, (int)strlen(path));
}

static void io_core_test_unlink(const char* path) {
  uv_fs_t req;
  (void)uv_fs_unlink(NULL, &req, path, NULL);
  uv_fs_req_cleanup(&req);
}

static void io_core_test_rmdir(const char* path) {
  uv_fs_t req;
  (void)uv_fs_rmdir(NULL, &req, path, NULL);
  uv_fs_req_cleanup(&req);
}

static void io_core_test_mkdir(const char* path) {
  uv_fs_t req;
  int result = uv_fs_mkdir(NULL, &req, path, 0777, NULL);
  uv_fs_req_cleanup(&req);
  assert(result == 0, "creating IO/Core directory fixture should succeed");
}

static _Bool io_core_test_path_exists(const char* path) {
  uv_fs_t req;
  int result = uv_fs_lstat(NULL, &req, path, NULL);
  uv_fs_req_cleanup(&req);
  return result == 0;
}

static void io_core_write_fixture(const char* path, const uint8_t* data, size_t len) {
  FILE* file = fopen(path, "wb");
  assert(file != NULL, "creating IO/Core file fixture should succeed");
  if (len > 0) {
    assert(
        fwrite(data, 1, len, file) == len,
        "writing IO/Core file fixture should write all bytes");
  }
  assert(fclose(file) == 0, "closing IO/Core file fixture should succeed");
}

static void io_core_read_fixture(const char* path, uint8_t* data, size_t len, const char* message) {
  FILE* file = fopen(path, "rb");
  assert(file != NULL, "opening IO/Core file fixture should succeed");
  if (len > 0) {
    assert(fread(data, 1, len, file) == len, message);
  }
  assert(fgetc(file) == EOF, message);
  assert(fclose(file) == 0, "closing IO/Core file fixture should succeed");
}

// The length of a Bytes in either of its forms.
static size_t bytes_len(BValue bytes) {
  return bsts_bytes_view(&bytes).len;
}

static void assert_bytes_equal(BValue bytes, const uint8_t* expected, int expected_len, const char* message) {
  BSTS_Bytes got = bsts_bytes_view(&bytes);
  if (got.len != (size_t)expected_len) {
    printf("%s\nexpected len: %d\ngot len: %zu\n", message, expected_len, got.len);
    exit(1);
  }
  if (expected_len > 0 && memcmp(got.data, expected, (size_t)expected_len) != 0) {
    printf("%s\nbyte payload mismatch\n", message);
    exit(1);
  }
}

static void assert_option_bytes_equal(BValue opt, const uint8_t* expected, int expected_len, const char* message) {
  if (!bsts_option_is_some(opt)) {
    printf("%s\nexpected: Some(Bytes)\n", message);
    exit(1);
  }
  assert_bytes_equal(bsts_option_get(opt), expected, expected_len, message);
}

static BValue io_core_stdio_pipe(void) {
  return alloc_enum0(1);
}

static BValue io_core_stdio_use_handle(BValue handle) {
  return alloc_tagless1(handle);
}

static void io_core_assert_some_handle(BValue opt, const char* message) {
  if (!bsts_option_is_some(opt)) {
    printf("%s\nexpected: Some(Handle)\n", message);
    exit(1);
  }
}

static BValue io_core_spawn_pipe_stdout_wait_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]);
}

static BValue io_core_spawn_pipe_stdout_close_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {'o', 'u', 't', '\n'};
  assert_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core spawn should expose piped stdout bytes through a returned handle");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[1]),
      alloc_closure1(2, slots, io_core_spawn_pipe_stdout_wait_fn));
}

static BValue io_core_spawn_pipe_stdout_read_fn(BValue spawn_result) {
  BValue stdout_opt = get_struct_index(spawn_result, 2);
  io_core_assert_some_handle(stdout_opt, "IO/Core spawn stdout pipe should return a handle");
  BValue slots[2] = {
      get_struct_index(spawn_result, 0),
      bsts_option_get(stdout_opt)};
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(slots[1], bsts_integer_from_int(16)),
      alloc_closure1(2, slots, io_core_spawn_pipe_stdout_close_fn));
}

static BValue io_core_spawn_pipe_stdout_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "printf 'out\\n'"),
          alloc_struct3(alloc_enum0(2), io_core_stdio_pipe(), alloc_enum0(2))),
      alloc_boxed_pure_fn1(io_core_spawn_pipe_stdout_read_fn));
}

static BValue io_core_spawn_pipe_stderr_wait_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]);
}

static BValue io_core_spawn_pipe_stderr_close_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {'e', 'r', 'r', '\n'};
  assert_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core spawn should expose piped stderr bytes through a returned handle");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[1]),
      alloc_closure1(2, slots, io_core_spawn_pipe_stderr_wait_fn));
}

static BValue io_core_spawn_pipe_stderr_read_fn(BValue spawn_result) {
  BValue stderr_opt = get_struct_index(spawn_result, 3);
  io_core_assert_some_handle(stderr_opt, "IO/Core spawn stderr pipe should return a handle");
  BValue slots[2] = {
      get_struct_index(spawn_result, 0),
      bsts_option_get(stderr_opt)};
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(slots[1], bsts_integer_from_int(16)),
      alloc_closure1(2, slots, io_core_spawn_pipe_stderr_close_fn));
}

static BValue io_core_spawn_pipe_stderr_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "printf 'err\\n' >&2"),
          alloc_struct3(alloc_enum0(2), alloc_enum0(2), io_core_stdio_pipe())),
      alloc_boxed_pure_fn1(io_core_spawn_pipe_stderr_read_fn));
}

static BValue io_core_spawn_pipe_stdin_wait_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]);
}

static BValue io_core_spawn_pipe_stdin_close_stdout_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {'r', 'o', 'u', 'n', 'd', '\n'};
  assert_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core spawn should allow writing child stdin and reading child stdout");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[2]),
      alloc_closure1(3, slots, io_core_spawn_pipe_stdin_wait_fn));
}

static BValue io_core_spawn_pipe_stdin_read_stdout_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(slots[2], bsts_integer_from_int(16)),
      alloc_closure1(3, slots, io_core_spawn_pipe_stdin_close_stdout_fn));
}

static BValue io_core_spawn_pipe_stdin_close_stdin_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[1]),
      alloc_closure1(3, slots, io_core_spawn_pipe_stdin_read_stdout_fn));
}

static BValue io_core_spawn_pipe_stdin_write_fn(BValue spawn_result) {
  BValue stdin_opt = get_struct_index(spawn_result, 1);
  BValue stdout_opt = get_struct_index(spawn_result, 2);
  io_core_assert_some_handle(stdin_opt, "IO/Core spawn stdin pipe should return a handle");
  io_core_assert_some_handle(stdout_opt, "IO/Core spawn stdout pipe should return a handle");
  BValue slots[3] = {
      get_struct_index(spawn_result, 0),
      bsts_option_get(stdin_opt),
      bsts_option_get(stdout_opt)};
  static const uint8_t payload[] = {'r', 'o', 'u', 'n', 'd', '\n'};
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__bytes(
          slots[1],
          io_core_bytes_value(payload, (int)sizeof(payload))),
      alloc_closure1(3, slots, io_core_spawn_pipe_stdin_close_stdin_fn));
}

static BValue io_core_spawn_pipe_stdin_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "cat"),
          alloc_struct3(io_core_stdio_pipe(), io_core_stdio_pipe(), alloc_enum0(2))),
      alloc_boxed_pure_fn1(io_core_spawn_pipe_stdin_write_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_wait_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]);
}

static BValue io_core_spawn_low_level_pipe_owner_close_stdout_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {'r', 'o', 'u', 'n', 'd', '\n'};
  assert_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core low-level process operations should not close or drain returned stdio pipes");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[2]),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_wait_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_read_stdout_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(slots[2], bsts_integer_from_int(16)),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_close_stdout_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_close_stdin_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[1]),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_read_stdout_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_write_fn(BValue* slots, BValue stop_result) {
  io_core_assert_stop_result(
      stop_result,
      0,
      "IO/Core terminate before stdio use should return StopSent for the running child");
  static const uint8_t payload[] = {'r', 'o', 'u', 'n', 'd', '\n'};
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__bytes(
          slots[1],
          io_core_bytes_value(payload, (int)sizeof(payload))),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_close_stdin_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_timeout_fn(BValue* slots, BValue opt) {
  assert_option_none(
      opt,
      "IO/Core wait_timeout before stdio use should not consume or close returned pipes");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_terminate(slots[0]),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_write_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_poll_fn(BValue* slots, BValue opt) {
  assert_option_none(
      opt,
      "IO/Core poll before stdio use should not consume or close returned pipes");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait__timeout(slots[0], bsts_integer_from_int(0)),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_timeout_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_ready_fn(BValue* slots, BValue ready) {
  static const uint8_t expected[] = {'r', 'e', 'a', 'd', 'y', '\n'};
  assert_option_bytes_equal(
      ready,
      expected,
      (int)sizeof(expected),
      "IO/Core low-level pipe ownership test child should install its TERM trap before stop");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_poll(slots[0]),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_poll_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_fn(BValue spawn_result) {
  BValue stdin_opt = get_struct_index(spawn_result, 1);
  BValue stdout_opt = get_struct_index(spawn_result, 2);
  io_core_assert_some_handle(stdin_opt, "IO/Core spawn stdin pipe should return a handle");
  io_core_assert_some_handle(stdout_opt, "IO/Core spawn stdout pipe should return a handle");
  BValue slots[3] = {
      get_struct_index(spawn_result, 0),
      bsts_option_get(stdin_opt),
      bsts_option_get(stdout_opt)};
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(slots[2], bsts_integer_from_int(6)),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_ready_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "trap '' TERM; printf 'ready\\n'; cat"),
          alloc_struct3(io_core_stdio_pipe(), io_core_stdio_pipe(), alloc_enum0(2))),
      alloc_boxed_pure_fn1(io_core_spawn_low_level_pipe_owner_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_kill_done_fn(BValue* slots, BValue status) {
  (void)slots;
  assert(
      bsts_integer_cmp(status, bsts_integer_from_int(0)) != 0,
      "IO/Core kill before stdio close should be followed by a non-zero stopped status");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(0));
}

static BValue io_core_spawn_low_level_pipe_owner_kill_wait_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_kill_done_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_kill_close_stdout_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[2]),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_kill_wait_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_kill_close_stdin_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[1]),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_kill_close_stdout_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_kill_write_fn(BValue* slots, BValue stop_result) {
  io_core_assert_stop_result(
      stop_result,
      0,
      "IO/Core kill before stdio close should return StopSent for the running child");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__bytes(slots[1], io_core_bytes_value(NULL, 0)),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_kill_close_stdin_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_kill_ready_fn(BValue* slots, BValue ready) {
  static const uint8_t expected[] = {'r', 'e', 'a', 'd', 'y', '\n'};
  assert_option_bytes_equal(
      ready,
      expected,
      (int)sizeof(expected),
      "IO/Core low-level pipe ownership kill child should be running before stop");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_kill(slots[0]),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_kill_write_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_kill_fn(BValue spawn_result) {
  BValue stdin_opt = get_struct_index(spawn_result, 1);
  BValue stdout_opt = get_struct_index(spawn_result, 2);
  io_core_assert_some_handle(stdin_opt, "IO/Core spawn stdin pipe should return a handle");
  io_core_assert_some_handle(stdout_opt, "IO/Core spawn stdout pipe should return a handle");
  BValue slots[3] = {
      get_struct_index(spawn_result, 0),
      bsts_option_get(stdin_opt),
      bsts_option_get(stdout_opt)};
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(slots[2], bsts_integer_from_int(6)),
      alloc_closure1(3, slots, io_core_spawn_low_level_pipe_owner_kill_ready_fn));
}

static BValue io_core_spawn_low_level_pipe_owner_kill_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_string_list2("-c", "printf 'ready\\n'; sleep 10"),
          alloc_struct3(io_core_stdio_pipe(), io_core_stdio_pipe(), alloc_enum0(2))),
      alloc_boxed_pure_fn1(io_core_spawn_low_level_pipe_owner_kill_fn));
}

static BValue io_core_spawn_existing_handle_invalid_test_fn(BValue arg) {
  (void)arg;
  return spawn_inherited(
      bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
      io_core_string_list2("-c", "exit 0"),
      alloc_struct3(
          io_core_stdio_use_handle(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout()),
          alloc_enum0(2),
          alloc_enum0(2)));
}

static void assert_path_list_equals(BValue list, const char** expected, size_t expected_len, const char* message) {
  BValue cursor = list;
  for (size_t idx = 0; idx < expected_len; idx++) {
    if (bsts_list_is_empty(cursor)) {
      printf("%s\nexpected path list item at index: %zu\n", message, idx);
      exit(1);
    }
    assert_bytes_equal(bsts_list_head(cursor), (const uint8_t*)expected[idx],
                       (int)strlen(expected[idx]), message);
    cursor = bsts_list_tail(cursor);
  }
  if (!bsts_list_is_empty(cursor)) {
    printf("%s\nexpected end of path list\n", message);
    exit(1);
  }
}

static void assert_stat_kind(BValue stat_opt, unsigned char expected_kind, const char* message) {
  if (!bsts_option_is_some(stat_opt)) {
    printf("%s\nexpected Some(FileStat)\n", message);
    exit(1);
  }
  BValue stat_value = bsts_option_get(stat_opt);
  BValue kind = get_struct_index(stat_value, 0);
  if (bsts_tag_of(kind) != expected_kind) {
    printf("%s\nexpected kind: %u\ngot: %u\n", message, expected_kind, bsts_tag_of(kind));
    exit(1);
  }
}

static int stat_mode_bits_from_option(BValue stat_opt) {
  if (!bsts_option_is_some(stat_opt)) {
    printf("expected Some(FileStat) while reading mode bits\n");
    exit(1);
  }
  BValue stat_value = bsts_option_get(stat_opt);
  BValue mode_opt = get_struct_index(stat_value, 3);
  if (!bsts_option_is_some(mode_opt)) {
    printf("expected stat posix_mode on this C runtime target\n");
    exit(1);
  }
  return bsts_integer_to_int32(bsts_option_get(mode_opt));
}

static BValue io_core_open_missing_read_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
      io_core_path_value(io_core_file_missing_path),
      alloc_enum0(0));
}

static BValue io_core_create_new_existing_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
      io_core_path_value(io_core_file_existing_path),
      alloc_enum1(5, alloc_enum0(0)));
}

static BValue io_core_close_again_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
}

static BValue io_core_close_first_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(handle),
      alloc_closure1(1, slots, io_core_close_again_fn));
}

static BValue io_core_close_twice_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_close_path),
          alloc_enum1(5, alloc_enum0(0))),
      alloc_boxed_pure_fn1(io_core_close_first_fn));
}

static BValue io_core_read_after_close_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(
      slots[0],
      bsts_integer_from_int(1));
}

static BValue io_core_close_before_read_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(handle),
      alloc_closure1(1, slots, io_core_read_after_close_fn));
}

static BValue io_core_read_closed_handle_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_closed_read_path),
          alloc_enum1(5, alloc_enum0(0))),
      alloc_boxed_pure_fn1(io_core_close_before_read_fn));
}

static BValue io_core_close_slot0_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
}

static BValue io_core_write_utf8_flush_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_flush(slots[0]),
      alloc_closure1(1, slots, io_core_close_slot0_fn));
}

static BValue io_core_write_utf8_close_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(
          slots[0],
          bsts_string_from_utf8_bytes_static(8, "hello-\xc2\xb5")),
      alloc_closure1(1, slots, io_core_write_utf8_flush_fn));
}

static BValue io_core_write_utf8_opened_fn(BValue handle) {
  BValue slots[1] = { handle };
  return io_core_write_utf8_close_fn(slots, bsts_unit_value());
}

static BValue io_core_write_utf8_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_utf8_path),
          alloc_enum1(5, alloc_enum0(0))),
      alloc_boxed_pure_fn1(io_core_write_utf8_opened_fn));
}

static BValue io_core_read_utf8_eof_assert_fn(BValue* slots, BValue arg) {
  assert_option_none(arg, "IO/Core read_utf8 should return None at EOF");
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
}

static BValue io_core_read_utf8_after_some_fn(BValue* slots, BValue arg) {
  if (!bsts_option_is_some(arg)) {
    printf("IO/Core read_utf8 should return Some text before EOF\n");
    exit(1);
  }
  assert_string_equals(
      bsts_option_get(arg),
      "hello-\xc2\xb5",
      "IO/Core read_utf8 should preserve UTF-8 text");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(slots[0], bsts_integer_from_int(32)),
      alloc_closure1(1, slots, io_core_read_utf8_eof_assert_fn));
}

static BValue io_core_read_utf8_test_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(handle, bsts_integer_from_int(32)),
      alloc_closure1(1, slots, io_core_read_utf8_after_some_fn));
}

static BValue io_core_read_utf8_file_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_utf8_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_read_utf8_test_fn));
}

static BValue io_core_open_follow_link_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file__follow(
          io_core_path_value(io_core_file_utf8_link_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_read_utf8_test_fn));
}

static BValue io_core_open_link_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
      io_core_path_value(io_core_file_utf8_link_path),
      alloc_enum0(0));
}

static BValue io_core_create_new_follow_link_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file__follow(
      io_core_path_value(io_core_file_utf8_link_path),
      alloc_enum1(5, alloc_enum0(0)));
}

static BValue io_core_close_handle_fn(BValue handle) {
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(handle);
}

static BValue io_core_append_or_create_follow_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file__follow(
          io_core_path_value(io_core_file_made_link_path),
          alloc_enum1(4, alloc_enum0(0))),
      alloc_boxed_pure_fn1(io_core_close_handle_fn));
}

static BValue io_core_write_bytes_flush_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_flush(slots[0]),
      alloc_closure1(1, slots, io_core_close_slot0_fn));
}

static BValue io_core_write_bytes_close_fn(BValue* slots, BValue arg) {
  (void)arg;
  // Three bytes are an immediate: the write takes them from the word.
  static const uint8_t payload[] = {253, 254, 255};
  BValue bytes = io_core_bytes_value(payload, (int)sizeof(payload));
  assert(bsts_is_immediate(bytes), "three bytes should be an immediate");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__bytes(slots[0], bytes),
      alloc_closure1(1, slots, io_core_write_bytes_flush_fn));
}

static BValue io_core_write_bytes_opened_fn(BValue handle) {
  BValue slots[1] = { handle };
  // Six bytes are behind a pointer.
  static const uint8_t payload[] = {9, 8, 7, 0, 1, 2};
  BValue bytes = io_core_bytes_value(payload, (int)sizeof(payload));
  assert(!bsts_is_immediate(bytes), "six bytes should not be an immediate");
  // The write takes the slice's bytes, an immediate, and not its source's.
  BValue tail = bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
      bytes, bsts_int64_from_int64(3), bsts_int64_from_int64(6));
  assert(bsts_is_immediate(tail), "a three byte slice should be an immediate");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__bytes(handle, tail),
      alloc_closure1(1, slots, io_core_write_bytes_close_fn));
}

static BValue io_core_write_bytes_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_bytes_path),
          alloc_enum1(5, alloc_enum0(0))),
      alloc_boxed_pure_fn1(io_core_write_bytes_opened_fn));
}

static BValue io_core_read_bytes_eof_assert_fn(BValue* slots, BValue arg) {
  assert_option_none(arg, "IO/Core read_bytes should return None at EOF");
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
}

static BValue io_core_read_bytes_second_assert_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {253, 254, 255};
  assert_option_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core read_bytes should return the remaining bytes");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(slots[0], bsts_integer_from_int(4)),
      alloc_closure1(1, slots, io_core_read_bytes_eof_assert_fn));
}

static BValue io_core_read_bytes_first_assert_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {0, 1, 2};
  assert_option_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core read_bytes should return a bounded prefix");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(slots[0], bsts_integer_from_int(4)),
      alloc_closure1(1, slots, io_core_read_bytes_second_assert_fn));
}

static BValue io_core_read_bytes_test_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(handle, bsts_integer_from_int(3)),
      alloc_closure1(1, slots, io_core_read_bytes_first_assert_fn));
}

static BValue io_core_read_bytes_file_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_bytes_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_read_bytes_test_fn));
}

static BValue io_core_read_all_bytes_assert_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {0, 1, 2, 253, 254, 255};
  assert_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core read_all_bytes should preserve byte ordering across chunks");
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
}

static BValue io_core_read_all_bytes_test_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(handle, bsts_integer_from_int(2)),
      alloc_closure1(1, slots, io_core_read_all_bytes_assert_fn));
}

static BValue io_core_read_all_bytes_file_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_bytes_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_read_all_bytes_test_fn));
}

static BValue io_core_read_all_empty_assert_fn(BValue* slots, BValue arg) {
  assert_bytes_equal(arg, NULL, 0, "IO/Core read_all_bytes should return empty bytes for an empty file");
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
}

static BValue io_core_read_all_empty_test_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(handle, bsts_integer_from_int(8)),
      alloc_closure1(1, slots, io_core_read_all_empty_assert_fn));
}

static BValue io_core_read_all_empty_file_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_empty_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_read_all_empty_test_fn));
}

static BValue io_core_copy_bytes_close_dst_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[1]);
}

static BValue io_core_copy_bytes_close_src_fn(BValue* slots, BValue arg) {
  assert_int_string(arg, "9", "IO/Core copy_bytes without a limit should return the copied byte count");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]),
      alloc_closure1(2, slots, io_core_copy_bytes_close_dst_fn));
}

static BValue io_core_copy_bytes_run_fn(BValue* slots, BValue dst) {
  BValue next_slots[2] = { slots[0], dst };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_copy__bytes(
          slots[0],
          dst,
          bsts_integer_from_int(4),
          bsts_option_none()),
      alloc_closure1(2, next_slots, io_core_copy_bytes_close_src_fn));
}

static BValue io_core_copy_bytes_open_dst_fn(BValue src) {
  BValue slots[1] = { src };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_copy_dst_path),
          alloc_enum1(5, alloc_enum0(0))),
      alloc_closure1(1, slots, io_core_copy_bytes_run_fn));
}

static BValue io_core_copy_bytes_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_copy_src_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_copy_bytes_open_dst_fn));
}

static BValue io_core_copy_bytes_limit_close_dst_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[1]);
}

static BValue io_core_copy_bytes_limit_close_src_fn(BValue* slots, BValue arg) {
  assert_int_string(arg, "5", "IO/Core copy_bytes with a finite limit should return the limited count");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]),
      alloc_closure1(2, slots, io_core_copy_bytes_limit_close_dst_fn));
}

static BValue io_core_copy_bytes_limit_run_fn(BValue* slots, BValue dst) {
  BValue next_slots[2] = { slots[0], dst };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_copy__bytes(
          slots[0],
          dst,
          bsts_integer_from_int(3),
          bsts_option_some(bsts_integer_from_int(5))),
      alloc_closure1(2, next_slots, io_core_copy_bytes_limit_close_src_fn));
}

static BValue io_core_copy_bytes_limit_open_dst_fn(BValue src) {
  BValue slots[1] = { src };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_copy_limit_dst_path),
          alloc_enum1(5, alloc_enum0(0))),
      alloc_closure1(1, slots, io_core_copy_bytes_limit_run_fn));
}

static BValue io_core_copy_bytes_limit_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_copy_src_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_copy_bytes_limit_open_dst_fn));
}

static BValue io_core_invalid_utf8_read_test_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(handle, bsts_integer_from_int(4)),
      alloc_closure1(1, slots, io_core_close_slot0_fn));
}

static BValue io_core_invalid_utf8_file_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_invalid_utf8_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_invalid_utf8_read_test_fn));
}

// read_utf8 on io_core_file_utf8_split_path, io_core_utf8_split_max code
// points at a time. The chunks it returns go into io_core_utf8_split_text.
static int io_core_utf8_split_max;
static char io_core_utf8_split_text[64];
static size_t io_core_utf8_split_len;
static _Bool io_core_utf8_split_saw_invalid;

static BValue io_core_read_utf8_split_chunk_fn(BValue* slots, BValue arg);

static BValue io_core_read_utf8_split_next(BValue* slots) {
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(
          slots[0],
          bsts_integer_from_int(io_core_utf8_split_max)),
      alloc_closure1(1, slots, io_core_read_utf8_split_chunk_fn));
}

// Checks and appends a chunk, then reads the next one, until EOF.
static BValue io_core_read_utf8_split_chunk_fn(BValue* slots, BValue arg) {
  if (!bsts_option_is_some(arg)) {
    return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
  }
  BValue chunk = bsts_option_get(arg);
  BSTS_String_View view = bsts_string_view_ref(&chunk);
  int code_points = 0;
  for (size_t i = 0; i < view.len; i++) {
    if ((((unsigned char)view.bytes[i]) & 0xc0) != 0x80) {
      code_points++;
    }
  }
  if (code_points < 1 || code_points > io_core_utf8_split_max) {
    printf("read_utf8 with max_chars %d returned %d code points\n", io_core_utf8_split_max, code_points);
    assert(0, "IO/Core read_utf8 should return 1 to max_chars code points");
  }
  assert(
      io_core_utf8_split_len + view.len <= sizeof(io_core_utf8_split_text),
      "IO/Core read_utf8 test text should fit its buffer");
  memcpy(io_core_utf8_split_text + io_core_utf8_split_len, view.bytes, view.len);
  io_core_utf8_split_len += view.len;
  return io_core_read_utf8_split_next(slots);
}

static BValue io_core_read_utf8_split_opened_fn(BValue handle) {
  BValue slots[1] = { handle };
  return io_core_read_utf8_split_next(slots);
}

static BValue io_core_read_utf8_split_test_fn(BValue arg) {
  (void)arg;
  io_core_utf8_split_len = 0;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_utf8_split_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_read_utf8_split_opened_fn));
}

// The InvalidUtf8 for input that ends inside a code point consumes those
// bytes, so the next read returns None.
static BValue io_core_read_utf8_truncated_error_fn(BValue* slots, BValue err) {
  // 13 is InvalidUtf8
  assert(
      get_variant(err) == 13,
      "IO/Core read_utf8 should raise InvalidUtf8 when the input ends inside a code point");
  io_core_utf8_split_saw_invalid = 1;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(
          slots[0],
          bsts_integer_from_int(io_core_utf8_split_max)),
      alloc_closure1(1, slots, io_core_read_utf8_eof_assert_fn));
}

static BValue io_core_read_utf8_truncated_opened_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      io_core_read_utf8_split_next(slots),
      alloc_closure1(1, slots, io_core_read_utf8_truncated_error_fn));
}

static BValue io_core_read_utf8_truncated_test_fn(BValue arg) {
  (void)arg;
  io_core_utf8_split_len = 0;
  io_core_utf8_split_saw_invalid = 0;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_utf8_split_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_read_utf8_truncated_opened_fn));
}

// On "a" then U+4E2D (e4 b8 ad): read_utf8 with max_chars 3 returns "a" and
// holds back e4 b8, then byte reads return those bytes before the rest.
static BValue io_core_utf8_then_bytes_rest_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {0xb8, 0xad};
  assert_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core read_all_bytes after read_utf8 should return the held back byte, then the rest");
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
}

static BValue io_core_utf8_then_bytes_first_fn(BValue* slots, BValue arg) {
  static const uint8_t expected[] = {0xe4};
  assert_option_bytes_equal(
      arg,
      expected,
      (int)sizeof(expected),
      "IO/Core read_bytes after read_utf8 should return the first held back byte");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__all__bytes(slots[0], bsts_integer_from_int(8)),
      alloc_closure1(1, slots, io_core_utf8_then_bytes_rest_fn));
}

static void assert_option_string_equals(BValue opt, const char* expected, const char* message) {
  if (!bsts_option_is_some(opt)) {
    printf("%s\nexpected: Some(%s)\n", message, expected);
    exit(1);
  }
  assert_string_equals(bsts_option_get(opt), expected, message);
}

static BValue io_core_utf8_then_bytes_text_fn(BValue* slots, BValue arg) {
  assert_option_string_equals(arg, "a", "IO/Core read_utf8 should return only the whole code points it read");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(slots[0], bsts_integer_from_int(1)),
      alloc_closure1(1, slots, io_core_utf8_then_bytes_first_fn));
}

static BValue io_core_utf8_then_bytes_opened_fn(BValue handle) {
  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(handle, bsts_integer_from_int(3)),
      alloc_closure1(1, slots, io_core_utf8_then_bytes_text_fn));
}

static BValue io_core_utf8_then_bytes_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_utf8_split_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_utf8_then_bytes_opened_fn));
}

// Each reference to stdin builds a new handle, so these three reads use three
// handles. With fd 0 reading "a" then U+4E2D (e4 b8 ad), the bytes the first
// read holds back must reach the second.
static BValue io_core_stdin_utf8_eof_fn(BValue arg) {
  assert_option_none(arg, "IO/Core read_utf8 on stdin should return None at EOF");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue io_core_stdin_utf8_second_fn(BValue arg) {
  assert_option_string_equals(
      arg,
      "\xe4\xb8\xad",
      "IO/Core read_utf8 on a new stdin handle should finish the code point an earlier one held back");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(
          bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin(),
          bsts_integer_from_int(3)),
      alloc_boxed_pure_fn1(io_core_stdin_utf8_eof_fn));
}

static BValue io_core_stdin_utf8_first_fn(BValue arg) {
  assert_option_string_equals(arg, "a", "IO/Core read_utf8 on stdin should return only the whole code points it read");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(
          bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin(),
          bsts_integer_from_int(3)),
      alloc_boxed_pure_fn1(io_core_stdin_utf8_second_fn));
}

static BValue io_core_stdin_utf8_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(
          bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin(),
          bsts_integer_from_int(3)),
      alloc_boxed_pure_fn1(io_core_stdin_utf8_first_fn));
}

static BValue io_core_write_only_read_test_fn(BValue handle) {
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_read__bytes(handle, bsts_integer_from_int(1));
}

static BValue io_core_read_from_write_only_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_write_only_path),
          alloc_enum1(5, alloc_enum0(0))),
      alloc_boxed_pure_fn1(io_core_write_only_read_test_fn));
}

static BValue io_core_read_only_write_test_fn(BValue handle) {
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_write__bytes(
      handle,
      bsts_bytes_empty());
}

static BValue io_core_write_to_read_only_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_core_file_read_only_path),
          alloc_enum0(0)),
      alloc_boxed_pure_fn1(io_core_read_only_write_test_fn));
}

static BValue io_core_temp_file_close_fn(BValue* slots, BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(slots[0]);
}

static BValue io_core_temp_file_assert_fn(BValue temp_file) {
  BValue path = get_struct_index(temp_file, 0);
  BValue handle = get_struct_index(temp_file, 1);
  BSTS_Bytes view = bsts_bytes_view(&path);
  const uint8_t* data = view.data;
  size_t len = view.len;
  size_t name_start = 0;
  for (size_t idx = 0; idx < len; idx++) {
    if (data[idx] == '/') {
      name_start = idx + 1;
    }
  }
  static const char prefix[] = "bosatsu_test_";
  assert(
      len >= name_start + (sizeof(prefix) - 1) + 4 &&
          memcmp(data + name_start, prefix, sizeof(prefix) - 1) == 0 &&
          memcmp(data + len - 4, ".tmp", 4) == 0,
      "IO/Core create_temp_file should preserve requested prefix and suffix");
  assert(len < sizeof(io_core_file_temp_created_path), "temp path should fit in test buffer");
  memcpy(io_core_file_temp_created_path, data, len);
  io_core_file_temp_created_path[len] = '\0';

  BValue slots[1] = { handle };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(
          handle,
          bsts_string_from_utf8_bytes_static(4, "temp")),
      alloc_closure1(1, slots, io_core_temp_file_close_fn));
}

static BValue io_core_create_temp_file_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_create__temp__file(
          bsts_option_none(),
          bsts_string_from_utf8_bytes_static(13, "bosatsu_test_"),
          bsts_string_from_utf8_bytes_static(4, ".tmp")),
      alloc_boxed_pure_fn1(io_core_temp_file_assert_fn));
}

static BValue io_core_create_temp_dir_assert_fn(BValue path) {
  BSTS_Bytes view = bsts_bytes_view(&path);
  const uint8_t* data = view.data;
  size_t len = view.len;
  size_t name_start = 0;
  for (size_t idx = 0; idx < len; idx++) {
    if (data[idx] == '/') {
      name_start = idx + 1;
    }
  }
  static const char prefix[] = "bosatsu_test_dir_";
  assert(
      len >= name_start + (sizeof(prefix) - 1) &&
          memcmp(data + name_start, prefix, sizeof(prefix) - 1) == 0,
      "IO/Core create_temp_dir should preserve requested prefix");
  assert(len < sizeof(io_core_dir_temp_created_path), "temp path should fit in test buffer");
  memcpy(io_core_dir_temp_created_path, data, len);
  io_core_dir_temp_created_path[len] = '\0';
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue io_core_create_temp_dir_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_create__temp__dir(
          bsts_option_none(),
          bsts_string_from_utf8_bytes_static(17, "bosatsu_test_dir_")),
      alloc_boxed_pure_fn1(io_core_create_temp_dir_assert_fn));
}

static BValue io_core_create_temp_dir_invalid_prefix_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_create__temp__dir(
      bsts_option_none(),
      bsts_string_from_utf8_bytes_static(4, "bad/"));
}

static BValue io_core_list_missing_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_list__dir(
      io_core_path_value(io_core_dir_missing_path));
}

static BValue io_core_mkdir_existing_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__create__dir(
      io_core_path_value(io_core_dir_mkdir_path),
      alloc_enum0(0));
}

static BValue io_core_remove_missing_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__remove(
      io_core_path_value(io_core_dir_missing_path),
      bsts_bool(0));
}

static BValue io_core_rename_missing_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__rename(
      io_core_path_value(io_core_dir_missing_path),
      io_core_path_value(io_core_dir_rename_to_path), bsts_tag_value(1));
}

static BValue io_core_stat_missing_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__stat(
      io_core_path_value(io_core_dir_missing_path));
}

static BValue io_core_mkdir_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__create__dir(
      io_core_path_value(io_core_dir_mkdir_path),
      alloc_enum0(0));
}

static BValue io_core_mkdir_recursive_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__create__dir(
      io_core_path_value(io_core_dir_mkdir_nested_path),
      alloc_enum0(1));
}

static BValue io_core_mkdir_with_mode_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__create__dir(
      io_core_path_value(io_core_dir_mode_path),
      alloc_tagless1(bsts_integer_from_int(0700)));
}

static BValue io_core_list_dir_assert_fn(BValue list) {
  const char* expected[] = {
      io_core_dir_list_a_path,
      io_core_dir_list_b_path
  };
  assert_path_list_equals(
      list,
      expected,
      2,
      "IO/Core list_dir should return sorted joined child paths");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue io_core_list_dir_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_list__dir(
          io_core_path_value(io_core_dir_list_path)),
      alloc_boxed_pure_fn1(io_core_list_dir_assert_fn));
}

static BValue io_core_stat_file_assert_fn(BValue stat_opt) {
  assert_stat_kind(stat_opt, 0, "IO/Core stat should classify regular files");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue io_core_stat_file_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__stat(
          io_core_path_value(io_core_dir_stat_file_path)),
      alloc_boxed_pure_fn1(io_core_stat_file_assert_fn));
}

static BValue io_core_stat_dir_assert_fn(BValue stat_opt) {
  assert_stat_kind(stat_opt, 1, "IO/Core stat should classify directories");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue io_core_stat_dir_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__stat(
          io_core_path_value(io_core_dir_list_path)),
      alloc_boxed_pure_fn1(io_core_stat_dir_assert_fn));
}

static BValue stat_open_file(BValue* slots, BValue ignored) {
  (void)ignored;
  return bsts_glob_Bosatsu_l_IO_l_File_l_stat__handle(slots[0]);
}

static BValue set_and_stat_mtime(BValue* slots, BValue handle) {
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_set__mtime(handle, slots[0]),
      alloc_closure1(1, &handle, stat_open_file));
}

static BValue set_link_mtime(BValue dir) {
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__set__mtime__at(
      dir, io_core_path_value("stat-link"), bsts_integer_from_int(2000000000));
}

static BValue io_core_stat_symlink_assert_fn(BValue stat_opt) {
  assert_stat_kind(stat_opt, 2, "IO/Core stat should classify symlinks without following them");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue io_core_stat_symlink_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__stat(
          io_core_path_value(io_core_dir_stat_symlink_path)),
      alloc_boxed_pure_fn1(io_core_stat_symlink_assert_fn));
}

static BValue io_core_stat_mode_assert_fn(BValue stat_opt) {
  int mode_bits = stat_mode_bits_from_option(stat_opt) & 0777;
  if (mode_bits != 0700) {
    printf("IO/Core mkdir_with_mode should set requested mode bits\nexpected: 0700\ngot: 0%o\n", mode_bits);
    exit(1);
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue io_core_stat_mode_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__stat(
          io_core_path_value(io_core_dir_mode_path)),
      alloc_boxed_pure_fn1(io_core_stat_mode_assert_fn));
}

static BValue io_core_remove_file_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__remove(
      io_core_path_value(io_core_dir_remove_file_path),
      bsts_bool(0));
}

static BValue io_core_remove_nonempty_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__remove(
      io_core_path_value(io_core_dir_remove_nonempty_path),
      bsts_bool(1));
}

static BValue io_core_remove_recursive_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__remove(
      io_core_path_value(io_core_dir_remove_tree_path),
      bsts_bool(1));
}

static BValue io_core_rename_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__rename(
      io_core_path_value(io_core_dir_rename_from_path),
      io_core_path_value(io_core_dir_rename_to_path), bsts_tag_value(1));
}

#if !defined(_WIN32)
typedef void (*VoidFn)(void);

static void assert_child_aborts(VoidFn fn, const char* message) {
  pid_t pid = fork();
  if (pid < 0) {
    perror("fork failed");
    exit(1);
  }
  if (pid == 0) {
    fn();
    _exit(0);
  }

  int status = 0;
  if (waitpid(pid, &status, 0) < 0) {
    perror("waitpid failed");
    exit(1);
  }

  if (!(WIFSIGNALED(status) && WTERMSIG(status) == SIGABRT)) {
    printf("%s\n", message);
    exit(1);
  }
}

static void call_string_copy_too_large(void) {
  (void)bsts_string_from_utf8_bytes_copy(BSTS_STRING_MAX_LEN + 1, "x");
}

static void call_string_static_too_large(void) {
  (void)bsts_string_from_utf8_bytes_static(BSTS_STRING_MAX_LEN + 1, "x");
}

static void call_string_alloc_too_large(void) {
  char* out;
  (void)bsts_string_alloc(BSTS_STRING_MAX_LEN + 1, &out);
}

static BValue closure_abort_fn(BValue *slots, BValue arg) {
  (void)slots;
  return arg;
}

static void call_alloc_closure_zero(void) {
  (void)alloc_closure1_slots(0, closure_abort_fn);
}

static void call_alloc_closure_too_large(void) {
  (void)alloc_closure1_slots(SIZE_MAX, closure_abort_fn);
}
#endif

void assert_option_float_bits(BValue opt, uint64_t expected, const char* message) {
  if (!bsts_option_is_some(opt)) {
    printf("%s\nexpected: Some(float64)\ngot: None\n", message);
    exit(1);
  }
  BValue v = bsts_option_get(opt);
  assert_u64_equals(bsts_float64_to_bits(v), expected, message);
}

static BSTS_Array* test_array_unbox(BValue array) {
  return BSTS_PTR(BSTS_Array, array);
}

static BValue test_array_from_values(size_t len, const BValue* values) {
  BValue* data = bsts_array_alloc_data("test_array_from_values", len);
  if (len > 0) {
    memcpy(data, values, sizeof(BValue) * len);
  }
  return bsts_array_wrap(data, len);
}

static void assert_int_array_equals(BValue array, const int* expected, size_t expected_len, const char* message) {
  BSTS_Array* arr = test_array_unbox(array);
  if (arr->len != expected_len) {
    printf("%s\nexpected len: %zu\ngot len: %zu\n", message, expected_len, arr->len);
    exit(1);
  }

  for (size_t idx = 0; idx < expected_len; idx++) {
    BValue got = arr->data[idx];
    if (bsts_integer_cmp(got, bsts_integer_from_int(expected[idx])) != 0) {
      printf("%s\nmismatch at index %zu\n", message, idx);
      exit(1);
    }
  }
}

static void assert_int64_array_bits(BValue array, const uint64_t* expected, size_t expected_len, const char* message) {
  BSTS_Array* arr = test_array_unbox(array);
  if (arr->len != expected_len) {
    printf("%s\nexpected len: %zu\ngot len: %zu\n", message, expected_len, arr->len);
    exit(1);
  }

  for (size_t idx = 0; idx < expected_len; idx++) {
    assert_u64_equals(
        bsts_int64_to_bits(arr->data[idx]),
        expected[idx],
        message);
  }
}

static BValue array_identity_i64_fn(BValue arg) {
  return arg;
}

static BValue array_echo_i64_fn(BValue arg) {
  return arg;
}

static BValue array_fold_index_sum_fn(BValue acc, BValue item, BValue idx) {
  int64_t idx_i64 = (int64_t)bsts_int64_to_bits(idx);
  return bsts_integer_add(
      acc,
      bsts_integer_add(item, bsts_integer_from_int64(idx_i64)));
}

static BValue array_map_index_sum_fn(BValue item, BValue idx) {
  int64_t idx_i64 = (int64_t)bsts_int64_to_bits(idx);
  return bsts_integer_add(item, bsts_integer_from_int64(idx_i64));
}

static BValue array_zip_add_fn(BValue left, BValue right) {
  return bsts_integer_add(left, right);
}

static BValue array_zip_accum_add_fn(BValue acc, BValue left, BValue right) {
  return bsts_integer_add(acc, bsts_integer_add(left, right));
}

static BValue array_float_mul_fn(BValue left, BValue right) {
  return bsts_float64_from_double(
      bsts_float64_to_double(left) * bsts_float64_to_double(right));
}

static BValue array_float_left_fn(BValue left, BValue right) {
  (void)right;
  return left;
}

static BValue bytes_cons_int_fn(BValue byte, BValue acc) {
  return bsts_list_cons(bsts_integer_from_int64(bsts_int64_to_int64(byte)), acc);
}

// Bosatsu defines the functions below over the externals they call here, so
// a test that uses one checks that external the way library code reaches it.

// get_or_else_Array
static BValue test_array_get_or_else(BValue array, BValue index, BValue default_fn) {
  return bsts_glob_Bosatsu_l_Array_l_get__map__Array(
      array, index, default_fn, alloc_boxed_pure_fn1(array_identity_i64_fn));
}

// append_Array
static BValue test_array_append(BValue array, BValue item) {
  return bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(
      array, bsts_glob_Bosatsu_l_Array_l_length__Array(array), item);
}

// sumf_Array
static BValue test_array_sumf(BValue array) {
  return bsts_glob_Bosatsu_l_Array_l_zip__sumf__Array(
      array, array, alloc_boxed_pure_fn2(array_float_left_fn));
}

// get_or_else_Bytes
static BValue test_bytes_get_or_else(BValue bytes, BValue index, BValue default_fn) {
  return bsts_glob_Bosatsu_l_Bytes_l_get__map__Bytes(
      bytes, index, default_fn, alloc_boxed_pure_fn1(array_identity_i64_fn));
}

// bytes_to_Int_List
static BValue test_bytes_to_int_list(BValue bytes) {
  return bsts_glob_Bosatsu_l_Bytes_l_foldr__Bytes(
      bytes, alloc_boxed_pure_fn2(bytes_cons_int_fn), bsts_list_empty());
}

// int_bits_to_Float64
static BValue test_int_bits_to_float64(BValue bits) {
  return bsts_glob_Bosatsu_l_Num_l_Int64_l_int64__bits__to__Float64(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_int__low__bits__to__Int64(bits));
}

void test_runtime_enum_struct(void) {
  BValue s1 = alloc_struct2(alloc_enum0(0), alloc_enum0(1));
  assert(get_variant(get_struct_index(s1, 0)) == 0, "index0 == alloc_enum0");
  assert(get_variant(get_struct_index(s1, 1)) == 1, "index0 == alloc_enum0(1)");
}

// An enum with one variant that has fields (Option, List, ...) tells that
// variant from the others by being a pointer. Its field can be any word at
// all: the raw bits of an Int64 or a Float64, a Bool, a small Int, a short
// String or Bytes, the None of an inner Option. So even a variant with one
// field has to be a cell of its own, and never the field itself. Each word
// here is the encoding of some value, and several are the word of None.
static void test_single_boxed_variant_holds_any_word(void) {
  BValue none = bsts_option_none();
  assert(bsts_is_immediate(none), "None is an immediate");
  assert(!bsts_option_is_some(none), "None is not a Some");
  assert(get_variant_tagless(none, 1) == 0, "None is variant 0");

  const BValue words[] = {
    bsts_int64_from_int64(0),            // also False, and the bits of 0.0
    bsts_int64_from_int64(1),            // the word of None; also True
    bsts_int64_from_int64(2),
    bsts_int64_from_int64(5),            // the word of alloc_enum0(1)
    bsts_int64_from_int64(-1),
    bsts_int64_from_int64(INT64_MIN),
    bsts_float64_from_double(0.0),
    bsts_float64_from_bits(UINT64_C(1)), // the smallest subnormal
    bsts_bool(0),
    bsts_bool(1),
    bsts_unit_value(),
    bsts_integer_from_int(0),            // a small Int is an odd word
    bsts_integer_from_int(-1),
    bsts_string_from_utf8_bytes_static(0, ""),
    bsts_string_from_utf8_bytes_static(1, "a"),
    bsts_glob_Bosatsu_l_Bytes_l_empty__Bytes(),
    bsts_char_from_code_point('x'),
    none,                                // Some(None)
    alloc_enum0(3),
    bsts_list_empty(),
  };
  for (size_t i = 0; i < sizeof(words) / sizeof(words[0]); i++) {
    BValue word = words[i];
    BValue some = bsts_option_some(word);
    assert(!bsts_is_immediate(some), "a Some is a pointer, whatever it holds");
    assert(some != word, "a Some is not the value it holds");
    assert(some != none, "a Some is not None");
    assert(bsts_option_is_some(some), "a Some is a Some");
    assert(get_variant_tagless(some, 1) == 1, "a Some is variant 1");
    assert(bsts_option_get(some) == word, "a Some gives back the word it was given");

    // The same holds when the variant with fields is not the last one, as
    // in enum E: A, B(x), C: the constants keep their own numbers.
    BValue boxed = alloc_tagless1(word);
    assert(get_variant_tagless(boxed, 1) == 1, "the variant with a field, among constants");
    assert(get_variant_tagless(alloc_enum0(0), 1) == 0, "the constant before it");
    assert(get_variant_tagless(alloc_enum0(2), 1) == 2, "the constant after it");
    assert(get_tagless_index(boxed, 0) == word, "its field");

    // A Some of a Some of the word, down to the word again.
    BValue nested = bsts_option_some(some);
    assert(bsts_option_is_some(nested) && bsts_option_get(nested) == some, "Some(Some(x)) holds Some(x)");
    assert(bsts_option_get(bsts_option_get(nested)) == word, "Some(Some(x)) holds x");

    BValue cons = bsts_list_cons(word, bsts_list_empty());
    assert(!bsts_list_is_empty(cons), "a list of one word is not empty");
    assert(bsts_list_head(cons) == word, "the head of a list of one word");
    assert(bsts_list_is_empty(bsts_list_tail(cons)), "the tail of a list of one word");
  }
}

// Cells come from per-thread lists of free cells (see bsts_alloc_cell). The
// widths here are the narrowest, the widest that has a list, and the first
// that does not.
#define CELL_TEST_COUNT 6000
#define CELL_ARGS16(n) n, n, n, n, n, n, n, n, n, n, n, n, n, n, n, n
static BValue cell_test_roots[CELL_TEST_COUNT];

static int cell_test_width(int i) {
  switch (i % 4) {
    case 0: return 2;
    case 1: return 3;
    case 2: return 16;
    default: return 17;
  }
}

static BValue cell_test_make(int i) {
  BValue n = bsts_integer_from_int(i);
  switch (cell_test_width(i)) {
    case 2: return alloc_struct2(n, n);
    case 3: return alloc_struct3(n, n, n);
    case 16: return alloc_struct16(CELL_ARGS16(n));
    default: return alloc_struct17(CELL_ARGS16(n), n);
  }
}

// Far more cells of each width than one refill of its list brings, with
// garbage of the same widths between them and collections along the way: a
// cell that is in use must never be handed out again, or lose a field.
static void test_cells_keep_their_fields(void) {
  for (int i = 0; i < CELL_TEST_COUNT; i++) {
    cell_test_roots[i] = cell_test_make(i);
    for (int garbage = 0; garbage < 4; garbage++) {
      (void)cell_test_make(i + garbage);
    }
    if (i % 1500 == 1499) {
      GC_gcollect();
    }
  }
  GC_gcollect();
  for (int i = 0; i < CELL_TEST_COUNT; i++) {
    BValue n = bsts_integer_from_int(i);
    int width = cell_test_width(i);
    for (int field = 0; field < width; field++) {
      if (get_struct_index(cell_test_roots[i], field) != n) {
        printf("cell %d of %d fields lost field %d\n", i, width, field);
        exit(1);
      }
    }
  }
  for (int i = 0; i < CELL_TEST_COUNT; i++) {
    cell_test_roots[i] = 0;
  }
}

// Header and one-item buffer both use the two-word list. With the
// padding byte, 15 items fit in the widest list and 16 go to GC_malloc.
// Only the last item keeps the pair alive, and only the slice keeps the
// buffer alive. Drop the thread's lists before checking the live values.
static void test_array_cells(void) {
  // Exercise each entry point with no lists yet. A direct GC_malloc
  // would leave the thread without lists.
  bsts_cell_lists_release();
  (void)bsts_array_wrap(NULL, 0);
  assert(bsts_cell_lists != NULL, "Array headers use the thread's cell lists");
  bsts_cell_lists_release();
  (void)bsts_array_alloc_data("test_array_cells", 1);
  assert(bsts_cell_lists != NULL, "small Array buffers use the thread's cell lists");

  const size_t lengths[] = { 1, 2, 15, 16 };
  for (int i = 0; i < CELL_TEST_COUNT; i++) {
    size_t len = lengths[i % (sizeof(lengths) / sizeof(lengths[0]))];
    BValue* items = bsts_array_alloc_data("test_array_cells", len);
    assert(GC_base(items + len) == items, "the end pointer must be inside the allocation");
    for (size_t j = 0; j + 1 < len; j++) {
      items[j] = bsts_unit_value();
    }
    items[len - 1] = alloc_struct2(bsts_integer_from_int(i), bsts_integer_from_int(-i));
    cell_test_roots[i] = bsts_array_wrap(items + len - 1, 1);
    if (i % 1500 == 1499) {
      GC_gcollect();
    }
  }
  bsts_cell_lists_release();
  GC_gcollect();
  for (int i = 0; i < CELL_TEST_COUNT; i++) {
    BSTS_Array* slice = bsts_array_unbox(cell_test_roots[i]);
    assert(slice->len == 1 && slice->data != NULL, "a live slice keeps its header");
    BValue pair = slice->data[0];
    assert(get_struct_index(pair, 0) == bsts_integer_from_int(i)
        && get_struct_index(pair, 1) == bsts_integer_from_int(-i),
        "a live slice keeps the pointer in the last item of its buffer");
    cell_test_roots[i] = 0;
  }
}

// Closures are the cells whose words the caller fills in after the
// allocation, so they have to start out zero, also when the cell was used
// before. From 3 to 22 words they cross the widest list.
#define CELL_CLOSURE_SLOTS 20
#define CELL_CLOSURE_COUNT 600
static BValue cell_closure_roots[CELL_CLOSURE_SLOTS * CELL_CLOSURE_COUNT];

static void test_closure_cells_start_zero(void) {
  BSTS_AnyFn fn = (BSTS_AnyFn)test_runtime_enum_struct;
  for (int round = 0; round < 3; round++) {
    for (size_t slot_len = 1; slot_len <= CELL_CLOSURE_SLOTS; slot_len++) {
      for (int i = 0; i < CELL_CLOSURE_COUNT; i++) {
        BValue* slots = bsts_closure_alloc(slot_len, fn);
        for (size_t slot = 0; slot < slot_len; slot++) {
          if (slots[slot] != 0) {
            printf("slot %zu of a new closure with %zu slots is not zero\n", slot, slot_len);
            exit(1);
          }
          slots[slot] = bsts_integer_from_int(i);
        }
        // only the last round's closures stay reachable, so the rounds
        // before it leave cells to reuse
        cell_closure_roots[(slot_len - 1) * CELL_CLOSURE_COUNT + (size_t)i] =
            bsts_closure_from_slots(slots);
      }
    }
    GC_gcollect();
  }
  for (size_t slot_len = 1; slot_len <= CELL_CLOSURE_SLOTS; slot_len++) {
    for (int i = 0; i < CELL_CLOSURE_COUNT; i++) {
      BSTS_Closure* closure =
          (BSTS_Closure*)cell_closure_roots[(slot_len - 1) * CELL_CLOSURE_COUNT + (size_t)i];
      assert(closure->fn == fn, "a closure keeps its function across collections");
      assert(closure->slot_len == slot_len, "a closure keeps its slot count across collections");
      for (size_t slot = 0; slot < slot_len; slot++) {
        assert(closure->slots[slot] == bsts_integer_from_int(i),
            "a closure keeps its slots across collections");
      }
    }
  }
  for (size_t i = 0; i < CELL_CLOSURE_SLOTS * CELL_CLOSURE_COUNT; i++) {
    cell_closure_roots[i] = 0;
  }
}

#if !defined(_WIN32)
// Each thread has its own lists, so threads that allocate at the same time
// must never see each other's cells, whichever of them starts a collection.
#define CELL_THREAD_COUNT 4
#define CELL_THREAD_CELLS 150000

typedef struct {
  int id;
  const char* failure;
} Cell_Thread;

static void cell_thread_run(Cell_Thread* self) {
  BValue id = bsts_integer_from_int(self->id);
  BValue end = bsts_integer_from_int(-1);
  BValue list = end;
  for (int i = 0; i < CELL_THREAD_CELLS; i++) {
    BValue n = bsts_integer_from_int(i);
    list = alloc_struct3(id, n, list);
    (void)alloc_struct3(id, n, n);
    (void)alloc_struct2(id, n);
    if (i % 40000 == 10000 * self->id) {
      GC_gcollect();
    }
  }
  for (int i = CELL_THREAD_CELLS - 1; i >= 0; i--) {
    if (list == end
        || get_struct_index(list, 0) != id
        || get_struct_index(list, 1) != bsts_integer_from_int(i)) {
      self->failure = "a thread's cells should hold what that thread stored";
      return;
    }
    list = get_struct_index(list, 2);
  }
  if (list != end) {
    self->failure = "a thread's list should end where it started";
    return;
  }
  // releasing twice does nothing, and a thread that allocates again
  // afterwards gets new lists
  bsts_cell_lists_release();
  bsts_cell_lists_release();
  BValue again = alloc_struct2(id, end);
  if (get_struct_index(again, 0) != id || get_struct_index(again, 1) != end) {
    self->failure = "a thread should be able to allocate after releasing its lists";
  }
}

static void* cell_thread_main(void* data) {
  Cell_Thread* self = data;
  struct GC_stack_base stack_base;
  int registration = GC_get_stack_base(&stack_base);
  if (registration == GC_SUCCESS) {
    registration = GC_register_my_thread(&stack_base);
  }
  if (registration != GC_SUCCESS && registration != GC_DUPLICATE) {
    self->failure = "a test thread should register with the collector";
    return NULL;
  }
  cell_thread_run(self);
  bsts_cell_lists_release();
  if (registration == GC_SUCCESS) {
    GC_unregister_my_thread();
  }
  return NULL;
}

static void test_cells_on_threads(void) {
  GC_allow_register_threads();
  pthread_t threads[CELL_THREAD_COUNT];
  Cell_Thread state[CELL_THREAD_COUNT];
  for (int i = 0; i < CELL_THREAD_COUNT; i++) {
    state[i].id = i;
    state[i].failure = NULL;
    assert(pthread_create(&threads[i], NULL, cell_thread_main, &state[i]) == 0,
        "start a thread that allocates cells");
  }
  for (int i = 0; i < CELL_THREAD_COUNT; i++) {
    assert(pthread_join(threads[i], NULL) == 0, "join a thread that allocates cells");
  }
  for (int i = 0; i < CELL_THREAD_COUNT; i++) {
    if (state[i].failure != NULL) {
      printf("thread %d: %s\n", i, state[i].failure);
      exit(1);
    }
  }
  // the main thread's own lists are untouched by all of that
  test_cells_keep_their_fields();
}
#endif

// One thread marks, unless GC_MARKERS asks for another number: see
// BSTS_GC_MARKERS in the runtime, which can set it from bdwgc 8.2.0 on.
static void test_gc_marks_with_one_thread(void) {
#if GC_VERSION_MAJOR > 8 || (GC_VERSION_MAJOR == 8 && GC_VERSION_MINOR >= 2)
  if (getenv("GC_MARKERS") != NULL) {
    return;
  }
  // A program that starts no thread never starts markers, whatever their
  // number, so ask for them: set to more than one, this starts the others.
  GC_start_mark_threads();
  // the markers besides the thread that collects
  assert(GC_get_parallel() == 0, "the collector marks with one thread");
#endif
}

// A finalizer runs inside a call into the collector, on the thread that made
// the call, and may allocate cells. The calls that give a thread its lists
// and refill them are such calls, so a finalizer can find the thread without
// lists, or with the very list that is being refilled empty.
#define CELL_FINALIZER_OBJECTS 64
#define CELL_FINALIZER_CELLS 600
static BValue cell_finalizer_roots[CELL_FINALIZER_CELLS];
static BValue cell_finalizer_caller_roots[CELL_FINALIZER_CELLS];
static int cell_finalizer_runs = 0;

static void cell_finalizer(void* obj, void* client_data) {
  (void)obj;
  (void)client_data;
  cell_finalizer_runs++;
  for (int i = 0; i < CELL_FINALIZER_CELLS; i++) {
    BValue n = bsts_integer_from_int(i);
    cell_finalizer_roots[i] = alloc_struct2(n, n);
  }
}

// Many of them, because a pointer left in a register or on the stack keeps
// one alive, and one that the collector can free is enough.
static void cell_finalizer_make_objects(void) {
  for (int i = 0; i < CELL_FINALIZER_OBJECTS; i++) {
    void* obj = GC_malloc(4 * sizeof(BValue));
    assert(obj != NULL, "allocate an object to finalize");
    GC_register_finalizer_no_order(obj, cell_finalizer, NULL, NULL, NULL);
  }
}

// Run first in main, the thread's lists are made by the first allocation of
// their size in the process, which is the case where the collector runs
// finalizers before it hands out the block for the lists. Run later, the
// finalizers run inside the refill instead.
static void test_finalizer_allocates_cells(void) {
  // without lists, the thread's next cell is a call into the collector
  bsts_cell_lists_release();
  // queue the finalizers without running them
  int on_demand = GC_get_finalize_on_demand();
  GC_set_finalize_on_demand(1);
  cell_finalizer_make_objects();
  GC_gcollect();
  assert(GC_should_invoke_finalizers() != 0, "finalizers should be waiting to run");
  GC_set_finalize_on_demand(on_demand);
  cell_finalizer_runs = 0;
  // the first of these gives the thread its lists and runs the finalizers
  for (int i = 0; i < CELL_FINALIZER_CELLS; i++) {
    BValue n = bsts_integer_from_int(i + CELL_FINALIZER_CELLS);
    cell_finalizer_caller_roots[i] = alloc_struct2(n, n);
    if (i == 0) {
      assert(cell_finalizer_runs > 0, "the first allocation should run the waiting finalizers");
    }
  }
  GC_gcollect();
  for (int i = 0; i < CELL_FINALIZER_CELLS; i++) {
    BValue n = bsts_integer_from_int(i);
    assert(get_struct_index(cell_finalizer_roots[i], 0) == n
        && get_struct_index(cell_finalizer_roots[i], 1) == n,
        "a cell that a finalizer allocated keeps its fields");
    BValue m = bsts_integer_from_int(i + CELL_FINALIZER_CELLS);
    assert(get_struct_index(cell_finalizer_caller_roots[i], 0) == m
        && get_struct_index(cell_finalizer_caller_roots[i], 1) == m,
        "a cell allocated around a finalizer keeps its fields");
    cell_finalizer_roots[i] = 0;
    cell_finalizer_caller_roots[i] = 0;
  }
}

static void test_integer_inc_dec(void) {
  BValue zero = bsts_integer_from_int(0);
  BValue max = bsts_integer_from_int64(BSTS_SMALL_INT_MAX);
  BValue min = bsts_integer_from_int64(BSTS_SMALL_INT_MIN);
  uint32_t big_words[] = { 0, 0, 1 };
  BValue big_pos = bsts_integer_from_words_copy(1, 3, big_words);
  BValue big_neg = bsts_integer_from_words_copy(0, 3, big_words);
  const struct {
    const char* name;
    BValue result;
    const char* expected;
    _Bool is_small;
  } cases[] = {
    { "inc(0)", bsts_integer_inc(zero), "1", 1 },
    { "dec(0)", bsts_integer_dec(zero), "-1", 1 },
    { "inc(-1)", bsts_integer_inc(bsts_integer_from_int(-1)), "0", 1 },
    { "dec(1)", bsts_integer_dec(bsts_integer_from_int(1)), "0", 1 },
    { "inc(MAX - 1)", bsts_integer_inc(bsts_integer_from_int64(BSTS_SMALL_INT_MAX - 1)), "4611686018427387903", 1 },
    { "dec(MIN + 1)", bsts_integer_dec(bsts_integer_from_int64(BSTS_SMALL_INT_MIN + 1)), "-4611686018427387904", 1 },
    { "inc(MAX)", bsts_integer_inc(max), "4611686018427387904", 0 },
    { "dec(MIN)", bsts_integer_dec(min), "-4611686018427387905", 0 },
    { "dec(MAX + 1)", bsts_integer_dec(bsts_integer_from_int64(BSTS_SMALL_INT_MAX + 1)), "4611686018427387903", 1 },
    { "inc(MIN - 1)", bsts_integer_inc(bsts_integer_from_int64(BSTS_SMALL_INT_MIN - 1)), "-4611686018427387904", 1 },
    { "inc(2^64)", bsts_integer_inc(big_pos), "18446744073709551617", 0 },
    { "dec(2^64)", bsts_integer_dec(big_pos), "18446744073709551615", 0 },
    { "inc(-2^64)", bsts_integer_inc(big_neg), "-18446744073709551615", 0 },
    { "dec(-2^64)", bsts_integer_dec(big_neg), "-18446744073709551617", 0 },
  };
  for (size_t i = 0; i < sizeof(cases) / sizeof(cases[0]); i++) {
    assert_int_string(cases[i].result, cases[i].expected, cases[i].name);
    if (cases[i].is_small) {
      assert_is_small_int(cases[i].result, cases[i].name);
    } else {
      assert_is_big_int(cases[i].result, cases[i].name);
    }
  }
}

void test_integer(void) {
  assert_int_string(bsts_integer_from_int(0), "0", "to_string 0");
  assert_int_string(bsts_integer_from_int(-1), "-1", "to_string -1");
  assert_int_string(bsts_integer_from_int(123456), "123456", "to_string 123456");

  BValue i32_pos = bsts_integer_from_int(305419896); // 0x12345678
  BValue i32_neg = bsts_integer_from_int(-305419896);
  BValue i32_max = bsts_integer_from_int(INT32_MAX);
  BValue i32_min = bsts_integer_from_int(INT32_MIN);

  uint32_t i32_words[1] = { 0x12345678 };
  BValue i32_pos_big = bsts_integer_from_words_copy(1, 1, i32_words);
  BValue i32_neg_big = bsts_integer_from_words_copy(0, 1, i32_words);

  uint32_t i64_words[2] = { 0x9abcdef0, 0x12345678 };
  BValue i64_pos = bsts_integer_from_words_copy(1, 2, i64_words);
  BValue i64_neg = bsts_integer_from_words_copy(0, 2, i64_words);
  BValue i61_max = bsts_integer_from_int64((INT64_C(1) << 61) - 1);
  BValue i61_min = bsts_integer_from_int64(-(INT64_C(1) << 61));
  BValue i62_max = bsts_integer_from_int64((INT64_C(1) << 62) - 1);
  BValue i62_min = bsts_integer_from_int64(-(INT64_C(1) << 62));

  uint32_t i61_max_mag_words[2] = { 0xffffffff, 0x1fffffff };
  uint32_t i61_min_mag_words[2] = { 0x00000000, 0x20000000 };
  uint32_t i61_under_mag_words[2] = { 0x00000001, 0x20000000 };
  BValue i61_max_from_words = bsts_integer_from_words_copy(1, 2, i61_max_mag_words);
  BValue i61_min_from_words = bsts_integer_from_words_copy(0, 2, i61_min_mag_words);
  BValue i61_over = bsts_integer_from_words_copy(1, 2, i61_min_mag_words);
  BValue i61_under = bsts_integer_from_words_copy(0, 2, i61_under_mag_words);
  uint32_t i62_max_mag_words[2] = { 0xffffffff, 0x3fffffff };
  uint32_t i62_min_mag_words[2] = { 0x00000000, 0x40000000 };
  uint32_t i62_under_mag_words[2] = { 0x00000001, 0x40000000 };
  BValue i62_max_from_words = bsts_integer_from_words_copy(1, 2, i62_max_mag_words);
  BValue i62_min_from_words = bsts_integer_from_words_copy(0, 2, i62_min_mag_words);
  BValue i62_over = bsts_integer_from_words_copy(1, 2, i62_min_mag_words);
  BValue i62_under = bsts_integer_from_words_copy(0, 2, i62_under_mag_words);
  BValue s62_pos = bsts_integer_from_int64((INT64_C(1) << 40) + 1234);
  BValue s62_neg = bsts_integer_from_int64(-((INT64_C(1) << 40) + 1234));
  BValue pow40 = bsts_integer_from_int64(INT64_C(1) << 40);
  BValue pow2_32 = bsts_integer_from_int(32);
  BValue pow2_neg_32 = bsts_integer_from_int(-32);

  uint32_t i128_words[4] = { 0x9abcdef0, 0x12345678, 0x9abcdef0, 0x12345678 };
  BValue i128_pos = bsts_integer_from_words_copy(1, 4, i128_words);
  BValue i128_neg = bsts_integer_from_words_copy(0, 4, i128_words);
  uint32_t and_small_left_words[4] = { 0x12345678, 0x00000000, 0xaaaaaaaa, 0xaaaaaaaa };
  uint32_t and_small_right_words[4] = { 0xffffffff, 0x00000000, 0x55555555, 0x55555555 };
  uint32_t xor_small_left_words[4] = { 0x12345678, 0x00000000, 0xaaaaaaaa, 0xbbbbbbbb };
  uint32_t xor_small_right_words[4] = { 0x9abcdef0, 0x00000000, 0xaaaaaaaa, 0xbbbbbbbb };
  BValue and_small_left = bsts_integer_from_words_copy(1, 4, and_small_left_words);
  BValue and_small_right = bsts_integer_from_words_copy(1, 4, and_small_right_words);
  BValue xor_small_left = bsts_integer_from_words_copy(1, 4, xor_small_left_words);
  BValue xor_small_right = bsts_integer_from_words_copy(1, 4, xor_small_right_words);
  uint32_t pos_mismatch_left_words[16] = {
      123456789U, 0U, 0U, 2147483648U, 0U, 0U, 0U, 0U,
      0U, 2147483648U, 0U, 0U, 0U, 0U, 0U, 1U
  };
  uint32_t pos_mismatch_right_words[15] = {
      987654321U, 0U, 2147483648U, 0U, 0U, 0U, 0U, 2147483648U,
      0U, 0U, 0U, 0U, 0U, 0U, 2147483648U
  };
  uint32_t pos_mismatch_or_words[16] = {
      1071639989U, 0U, 2147483648U, 2147483648U, 0U, 0U, 0U, 2147483648U,
      0U, 2147483648U, 0U, 0U, 0U, 0U, 2147483648U, 1U
  };
  uint32_t pos_mismatch_xor_words[16] = {
      1032168868U, 0U, 2147483648U, 2147483648U, 0U, 0U, 0U, 2147483648U,
      0U, 2147483648U, 0U, 0U, 0U, 0U, 2147483648U, 1U
  };
  BValue pos_mismatch_left = bsts_integer_from_words_copy(1, 16, pos_mismatch_left_words);
  BValue pos_mismatch_right = bsts_integer_from_words_copy(1, 15, pos_mismatch_right_words);
  BValue pos_mismatch_or_expected = bsts_integer_from_words_copy(1, 16, pos_mismatch_or_words);
  BValue pos_mismatch_xor_expected = bsts_integer_from_words_copy(1, 16, pos_mismatch_xor_words);

  uint32_t neg_small_words[1] = { 123 };
  BValue neg_small_big = bsts_integer_from_words_copy(0, 1, neg_small_words);

  assert_int_string(i32_pos, "305419896", "i32_pos to_string");
  assert_int_string(i32_neg, "-305419896", "i32_neg to_string");
  assert_int_string(i32_max, "2147483647", "i32_max to_string");
  assert_int_string(i32_min, "-2147483648", "i32_min to_string");
  assert_int_string(i64_pos, "1311768467463790320", "i64_pos to_string");
  assert_int_string(i64_neg, "-1311768467463790320", "i64_neg to_string");
  assert_int_string(i61_max, "2305843009213693951", "i61_max to_string");
  assert_int_string(i61_min, "-2305843009213693952", "i61_min to_string");
  assert_int_string(i62_max, "4611686018427387903", "i62_max to_string");
  assert_int_string(i62_min, "-4611686018427387904", "i62_min to_string");
  assert_int_string(i61_over, "2305843009213693952", "i61_over to_string");
  assert_int_string(i61_under, "-2305843009213693953", "i61_under to_string");
  assert_int_string(i62_over, "4611686018427387904", "i62_over to_string");
  assert_int_string(i62_under, "-4611686018427387905", "i62_under to_string");
  assert_int_string(s62_pos, "1099511629010", "s62_pos to_string");
  assert_int_string(s62_neg, "-1099511629010", "s62_neg to_string");
  assert_int_string(i128_pos, "24197857203266734864793317670504947440", "i128_pos to_string");
  assert_int_string(i128_neg, "-24197857203266734864793317670504947440", "i128_neg to_string");

  assert_is_small_int(i64_pos, "i64_pos should be immediate");
  assert_is_small_int(i64_neg, "i64_neg should be immediate");
  assert_is_small_int(i61_max, "i61_max should be immediate");
  assert_is_small_int(i61_min, "i61_min should be immediate");
  assert_is_small_int(i62_max, "i62_max should be immediate");
  assert_is_small_int(i62_min, "i62_min should be immediate");
  assert_is_small_int(i61_max_from_words, "i61_max_from_words should canonicalize to immediate");
  assert_is_small_int(i61_min_from_words, "i61_min_from_words should canonicalize to immediate");
  assert_is_small_int(i62_max_from_words, "i62_max_from_words should canonicalize to immediate");
  assert_is_small_int(i62_min_from_words, "i62_min_from_words should canonicalize to immediate");
  assert_is_small_int(i61_over, "i61_over should now be immediate");
  assert_is_small_int(i61_under, "i61_under should now be immediate");
  assert_is_small_int(s62_pos, "s62_pos should be immediate");
  assert_is_small_int(s62_neg, "s62_neg should be immediate");
  assert_is_big_int(i62_over, "i62_over should spill to big-int");
  assert_is_big_int(i62_under, "i62_under should spill to big-int");

  assert(bsts_integer_equals(i32_pos, i32_pos), "i32_pos equals self");
  assert(bsts_integer_equals(i32_pos, i32_pos_big), "i32_pos equals big");
  assert(bsts_integer_equals(i32_neg, i32_neg_big), "i32_neg equals big");
  assert(!bsts_integer_equals(i32_pos, i32_neg), "i32_pos not equal i32_neg");
  assert(bsts_integer_equals(i128_pos, i128_pos), "i128_pos equals self");
  assert(!bsts_integer_equals(i64_pos, i64_neg), "i64_pos not equal i64_neg");

  assert_int_string(bsts_integer_negate(i32_pos), "-305419896", "negate i32_pos");
  assert_int_string(bsts_integer_negate(i32_neg), "305419896", "negate i32_neg");
  assert_int_string(bsts_integer_negate(i64_pos), "-1311768467463790320", "negate i64_pos");
  assert_int_string(bsts_integer_negate(i64_neg), "1311768467463790320", "negate i64_neg");
  assert_int_string(bsts_integer_negate(i128_pos), "-24197857203266734864793317670504947440", "negate i128_pos");
  assert_int_string(bsts_integer_negate(i128_neg), "24197857203266734864793317670504947440", "negate i128_neg");
  assert_int_string(bsts_integer_negate(i32_min), "2147483648", "negate i32_min");

  BValue add_i61_over = bsts_integer_add(i61_max, bsts_integer_from_int(1));
  BValue sub_i61_under = bsts_integer_add(i61_min, bsts_integer_from_int(-1));
  BValue neg_i61_min = bsts_integer_negate(i61_min);
  BValue add_i62_over = bsts_integer_add(i62_max, bsts_integer_from_int(1));
  BValue sub_i62_under = bsts_integer_add(i62_min, bsts_integer_from_int(-1));
  BValue neg_i62_min = bsts_integer_negate(i62_min);
  assert_int_string(add_i61_over, "2305843009213693952", "add i61_max 1");
  assert_int_string(sub_i61_under, "-2305843009213693953", "sub i61_min 1");
  assert_int_string(neg_i61_min, "2305843009213693952", "negate i61_min");
  assert_int_string(add_i62_over, "4611686018427387904", "add i62_max 1");
  assert_int_string(sub_i62_under, "-4611686018427387905", "sub i62_min 1");
  assert_int_string(neg_i62_min, "4611686018427387904", "negate i62_min");
  assert_is_small_int(add_i61_over, "add i61_max 1 should stay immediate");
  assert_is_small_int(sub_i61_under, "sub i61_min 1 should stay immediate");
  assert_is_small_int(neg_i61_min, "negate i61_min should stay immediate");
  assert_is_big_int(add_i62_over, "add i62_max 1 should spill to big-int");
  assert_is_big_int(sub_i62_under, "sub i62_min 1 should spill to big-int");
  assert_is_big_int(neg_i62_min, "negate i62_min should spill to big-int");

  assert(bsts_integer_to_int32(i32_pos) == 305419896, "to_int32 i32_pos");
  assert(bsts_integer_to_int32(i32_neg) == -305419896, "to_int32 i32_neg");
  assert(bsts_integer_to_int32(i32_pos_big) == 305419896, "to_int32 i32_pos_big");
  assert(bsts_integer_to_int32(neg_small_big) == -123, "to_int32 neg_small_big");
  assert(bsts_integer_to_int32(i64_pos) == -1698898192, "to_int32 i64_pos trunc");
  assert(bsts_integer_to_int32(i64_neg) == INT32_MIN, "to_int32 i64_neg sentinel");
  assert(bsts_integer_to_int32(i61_max) == -1, "to_int32 i61_max trunc");
  assert(bsts_integer_to_int32(i61_min) == INT32_MIN, "to_int32 i61_min sentinel");

  struct IntBinCase { const char* name; BValue a; BValue b; const char* expected; };
  struct IntBinCase add_cases[] = {
    { "add i32_pos i32_neg", i32_pos, i32_neg, "0" },
    { "add i64_pos i32_pos", i64_pos, i32_pos, "1311768467769210216" },
    { "add i128_pos i64_neg", i128_pos, i64_neg, "24197857203266734863481549203041157120" },
    { "add i128_neg i32_pos", i128_neg, i32_pos, "-24197857203266734864793317670199527544" },
  };
  for (size_t i = 0; i < sizeof(add_cases) / sizeof(add_cases[0]); i++) {
    assert_int_string(bsts_integer_add(add_cases[i].a, add_cases[i].b), add_cases[i].expected, add_cases[i].name);
  }

  struct IntBinCase mul_cases[] = {
    { "mul i32_pos i32_neg", i32_pos, i32_neg, "-93281312872650816" },
    { "mul i64_pos i32_pos", i64_pos, i32_pos, "400640188908870223300206720" },
    { "mul i128_pos i32_neg", i128_pos, i32_neg, "-7390507030444577022664749144420583314610266240" },
    { "mul i128_pos 32", i128_pos, pow2_32, "774331430504535515673386165456158318080" },
    { "mul i128_pos -32", i128_pos, pow2_neg_32, "-774331430504535515673386165456158318080" },
    { "mul i64_neg i64_neg", i64_neg, i64_neg, "1720736512232301123366780340925702400" },
  };
  for (size_t i = 0; i < sizeof(mul_cases) / sizeof(mul_cases[0]); i++) {
    assert_int_string(bsts_integer_times(mul_cases[i].a, mul_cases[i].b), mul_cases[i].expected, mul_cases[i].name);
  }

  BValue mul_small_small = bsts_integer_times(
      bsts_integer_from_int64(INT64_C(1) << 30),
      bsts_integer_from_int64(INT64_C(1) << 20));
  BValue mul_small_over = bsts_integer_times(
      bsts_integer_from_int64(INT64_C(1) << 31),
      bsts_integer_from_int64(INT64_C(1) << 31));
  assert_int_string(mul_small_small, "1125899906842624", "mul small range stays immediate");
  assert_int_string(mul_small_over, "4611686018427387904", "mul small overflow spills");
  assert_is_small_int(mul_small_small, "mul small range should stay immediate");
  assert_is_big_int(mul_small_over, "mul small overflow should spill to big-int");

  struct IntBinCase and_cases[] = {
    { "and i32_pos i32_neg", i32_pos, i32_neg, "8" },
    { "and i64_pos i64_neg", i64_pos, i64_neg, "16" },
    { "and i128_pos i64_pos", i128_pos, i64_pos, "1311768467463790320" },
    { "and s62_pos s62_neg", s62_pos, s62_neg, "2" },
  };
  for (size_t i = 0; i < sizeof(and_cases) / sizeof(and_cases[0]); i++) {
    assert_int_string(bsts_integer_and(and_cases[i].a, and_cases[i].b), and_cases[i].expected, and_cases[i].name);
  }

  struct IntBinCase or_cases[] = {
    { "or i32_pos i32_neg", i32_pos, i32_neg, "-8" },
    { "or i64_pos i64_neg", i64_pos, i64_neg, "-16" },
    { "or i128_pos i64_pos", i128_pos, i64_pos, "24197857203266734864793317670504947440" },
    { "or s62_pos s62_neg", s62_pos, s62_neg, "-2" },
  };
  for (size_t i = 0; i < sizeof(or_cases) / sizeof(or_cases[0]); i++) {
    assert_int_string(bsts_integer_or(or_cases[i].a, or_cases[i].b), or_cases[i].expected, or_cases[i].name);
  }

  struct IntBinCase xor_cases[] = {
    { "xor i32_pos i32_neg", i32_pos, i32_neg, "-16" },
    { "xor i64_pos i64_neg", i64_pos, i64_neg, "-32" },
    { "xor i128_pos i64_pos", i128_pos, i64_pos, "24197857203266734863481549203041157120" },
    { "xor s62_pos s62_neg", s62_pos, s62_neg, "-4" },
  };
  for (size_t i = 0; i < sizeof(xor_cases) / sizeof(xor_cases[0]); i++) {
    assert_int_string(bsts_integer_xor(xor_cases[i].a, xor_cases[i].b), xor_cases[i].expected, xor_cases[i].name);
  }

  BValue and_small_result = bsts_integer_and(and_small_left, and_small_right);
  BValue xor_small_result = bsts_integer_xor(xor_small_left, xor_small_right);
  BValue and_zero_result = bsts_integer_and(i128_pos, bsts_integer_from_int(0));
  BValue and_neg1_result = bsts_integer_and(i128_pos, bsts_integer_from_int(-1));
  BValue or_zero_result = bsts_integer_or(i128_pos, bsts_integer_from_int(0));
  BValue or_neg1_result = bsts_integer_or(i128_pos, bsts_integer_from_int(-1));
  BValue xor_zero_result = bsts_integer_xor(i128_pos, bsts_integer_from_int(0));
  BValue xor_neg1_result = bsts_integer_xor(i128_pos, bsts_integer_from_int(-1));
  assert_int_string(and_small_result, "305419896", "and big big small result");
  assert_int_string(xor_small_result, "2290649224", "xor big big small result");
  assert_int_string(and_zero_result, "0", "and big zero");
  assert_int_string(and_neg1_result, "24197857203266734864793317670504947440", "and big neg1");
  assert_int_string(or_zero_result, "24197857203266734864793317670504947440", "or big zero");
  assert_int_string(or_neg1_result, "-1", "or big neg1");
  assert_int_string(xor_zero_result, "24197857203266734864793317670504947440", "xor big zero");
  assert(bsts_integer_equals(xor_neg1_result, bsts_integer_not(i128_pos)), "xor big neg1 equals not");
  assert(bsts_integer_equals(
      bsts_integer_or(pos_mismatch_left, pos_mismatch_right),
      pos_mismatch_or_expected),
      "or positive mismatched lengths");
  assert(bsts_integer_equals(
      bsts_integer_xor(pos_mismatch_left, pos_mismatch_right),
      pos_mismatch_xor_expected),
      "xor positive mismatched lengths");
  assert_is_small_int(and_small_result, "and big big small should canonicalize to immediate");
  assert_is_small_int(xor_small_result, "xor big big small should canonicalize to immediate");
  assert_is_small_int(and_zero_result, "and big zero should be immediate");
  assert_is_small_int(or_neg1_result, "or big neg1 should be immediate");

  struct IntShiftCase { const char* name; BValue value; int shift; const char* expected; };
  struct IntShiftCase shift_cases[] = {
    { "shift i32_pos << 5", i32_pos, 5, "9773436672" },
    { "shift i32_neg << 1", i32_neg, 1, "-610839792" },
    { "shift i32_pos >> 1", i32_pos, -1, "152709948" },
    { "shift i32_neg >> 5", i32_neg, -5, "-9544372" },
    { "shift i64_pos << 17", i64_pos, 17, "171936116567413924823040" },
    { "shift pow40 >> 32", pow40, -32, "256" },
    { "shift i64_neg >> 17", i64_neg, -17, "-10007999171935" },
    { "shift pow40 << 5", pow40, 5, "35184372088832" },
    { "shift pow40 << 30", pow40, 30, "1180591620717411303424" },
    { "shift i128_pos << 33", i128_pos, 33, "207858010642617301217980562388315306121997844480" },
    { "shift i128_pos >> 33", i128_pos, -33, "2817001333840509744453397308" },
    { "shift i128_neg >> 33", i128_neg, -33, "-2817001333840509744453397309" },
  };
  for (size_t i = 0; i < sizeof(shift_cases) / sizeof(shift_cases[0]); i++) {
    BValue shift = bsts_integer_from_int(shift_cases[i].shift);
    assert_int_string(bsts_integer_shift_left(shift_cases[i].value, shift), shift_cases[i].expected, shift_cases[i].name);
  }

  // counts too large for a small int: right shifts leave the sign, and 0
  // shifted either way is 0 (shift_right_Int negates its count)
  BValue pow70 = bsts_integer_shift_left(bsts_integer_from_int(1), bsts_integer_from_int(70));
  BValue neg_pow70 = bsts_integer_negate(pow70);
  BValue pow40_count = bsts_integer_shift_left(bsts_integer_from_int(1), bsts_integer_from_int(40));
  assert_int_string(bsts_integer_shift_left(i32_pos, neg_pow70), "0", "shift i32_pos >> 2^70");
  assert_int_string(bsts_integer_shift_left(i32_neg, neg_pow70), "-1", "shift i32_neg >> 2^70");
  assert_int_string(bsts_integer_shift_left(i128_pos, neg_pow70), "0", "shift i128_pos >> 2^70");
  assert_int_string(bsts_integer_shift_left(i128_neg, neg_pow70), "-1", "shift i128_neg >> 2^70");
  assert_int_string(bsts_integer_shift_left(bsts_integer_from_int(0), pow70), "0", "shift 0 << 2^70");
  assert_int_string(bsts_integer_shift_left(bsts_integer_from_int(0), pow40_count), "0", "shift 0 << 2^40");
  assert_int_string(bsts_integer_shift_left(bsts_integer_from_int(0), neg_pow70), "0", "shift 0 >> 2^70");
  assert_int_string(
      bsts_glob_Bosatsu_l_Predef_l_shift__right__Int(i32_neg, pow70),
      "-1",
      "shift_right_Int(i32_neg, 2^70)");
  assert_int_string(
      bsts_glob_Bosatsu_l_Predef_l_shift__right__Int(bsts_integer_from_int(-1), pow40_count),
      "-1",
      "shift_right_Int(-1, 2^40)");

  BValue shift_twos_small = bsts_integer_shift_left(bsts_integer_from_int(1), bsts_integer_from_int(40));
  BValue shift_small_left1 = bsts_integer_shift_left(i32_pos, bsts_integer_from_int(1));
  BValue shift_small_right1 = bsts_integer_shift_left(i32_pos, bsts_integer_from_int(-1));
  BValue shift_big_right64_small = bsts_integer_shift_left(i128_pos, bsts_integer_from_int(-64));
  BValue shift_big_right96_small = bsts_integer_shift_left(i128_pos, bsts_integer_from_int(-96));
  BValue shift_twos_big = bsts_integer_shift_left(pow40, bsts_integer_from_int(30));
  assert_int_string(shift_twos_small, "1099511627776", "shift twos small canonicalization");
  assert_int_string(shift_small_left1, "610839792", "shift small left1 canonicalization");
  assert_int_string(shift_small_right1, "152709948", "shift small right1 canonicalization");
  assert_int_string(shift_big_right64_small, "1311768467463790320", "shift big right64 canonicalization");
  assert_int_string(shift_big_right96_small, "305419896", "shift big right96 canonicalization");
  assert_is_small_int(shift_twos_small, "shift twos small should stay immediate");
  assert_is_small_int(shift_small_left1, "shift small left1 should stay immediate");
  assert_is_small_int(shift_small_right1, "shift small right1 should stay immediate");
  assert_is_small_int(shift_big_right64_small, "shift big right64 should canonicalize to immediate");
  assert_is_small_int(shift_big_right96_small, "shift big right96 should canonicalize to immediate");
  assert_is_big_int(shift_twos_big, "shift pow40 << 30 should spill to big-int");

  struct IntCmpCase { const char* name; BValue a; BValue b; int expected; };
  struct IntCmpCase cmp_cases[] = {
    { "cmp i32_neg i32_pos", i32_neg, i32_pos, -1 },
    { "cmp i64_pos i32_pos", i64_pos, i32_pos, 1 },
    { "cmp i64_neg i32_neg", i64_neg, i32_neg, -1 },
    { "cmp i128_pos i128_pos", i128_pos, i128_pos, 0 },
    { "cmp i128_neg i64_neg", i128_neg, i64_neg, -1 },
  };
  for (size_t i = 0; i < sizeof(cmp_cases) / sizeof(cmp_cases[0]); i++) {
    int cmp = bsts_integer_cmp(cmp_cases[i].a, cmp_cases[i].b);
    if ((cmp_cases[i].expected < 0 && cmp >= 0) ||
        (cmp_cases[i].expected == 0 && cmp != 0) ||
        (cmp_cases[i].expected > 0 && cmp <= 0)) {
      printf("cmp failed: %s got %d\n", cmp_cases[i].name, cmp);
      exit(1);
    }
  }

  struct IntDivModCase { const char* name; BValue a; BValue b; const char* div; const char* mod; };
  struct IntDivModCase div_cases[] = {
    { "divmod i32_pos 7", i32_pos, bsts_integer_from_int(7), "43631413", "5" },
    { "divmod i32_neg 7", i32_neg, bsts_integer_from_int(7), "-43631414", "2" },
    { "divmod i64_pos -12345", i64_pos, bsts_integer_from_int(-12345), "-106259090114524", "-8460" },
    { "divmod i61_max 7", i61_max, bsts_integer_from_int(7), "329406144173384850", "1" },
    { "divmod i61_min 7", i61_min, bsts_integer_from_int(7), "-329406144173384851", "5" },
    { "divmod i128_neg i64_pos", i128_neg, i64_pos, "-18446744073709551617", "0" },
    { "divmod i128_pos 32", i128_pos, bsts_integer_from_int(32), "756183037602085464524791177203279607", "16" },
    { "divmod i128_neg 32", i128_neg, bsts_integer_from_int(32), "-756183037602085464524791177203279608", "16" },
    { "divmod i128_pos -32", i128_pos, bsts_integer_from_int(-32), "-756183037602085464524791177203279608", "-16" },
    { "divmod i128_neg -32", i128_neg, bsts_integer_from_int(-32), "756183037602085464524791177203279607", "-16" },
    { "divmod i128_pos 2^65", i128_pos, bsts_integer_shift_left(bsts_integer_from_int(1), bsts_integer_from_int(65)), "655884233731895160", "1311768467463790320" },
    { "divmod i128_neg 2^65", i128_neg, bsts_integer_shift_left(bsts_integer_from_int(1), bsts_integer_from_int(65)), "-655884233731895161", "35581719679955312912" },
    { "divmod i128_pos -2^65", i128_pos, bsts_integer_negate(bsts_integer_shift_left(bsts_integer_from_int(1), bsts_integer_from_int(65))), "-655884233731895161", "-35581719679955312912" },
    { "divmod i64_pos 0", i64_pos, bsts_integer_from_int(0), "0", "1311768467463790320" },
  };
  for (size_t i = 0; i < sizeof(div_cases) / sizeof(div_cases[0]); i++) {
    BValue dm = bsts_integer_div_mod(div_cases[i].a, div_cases[i].b);
    BValue div = get_struct_index(dm, 0);
    BValue mod = get_struct_index(dm, 1);
    assert_int_string(div, div_cases[i].div, div_cases[i].name);
    assert_int_string(mod, div_cases[i].mod, div_cases[i].name);
  }

  assert_int_string(
      bsts_glob_Bosatsu_l_Predef_l_gcd__Int(
          i128_pos,
          bsts_integer_shift_left(bsts_integer_from_int(1), bsts_integer_from_int(65))),
      "16",
      "gcd i128_pos 2^65");

  struct StrToIntCase { const char* name; const char* text; const char* expected; };
  struct StrToIntCase str_cases[] = {
    { "stoi i32_pos", "305419896", "305419896" },
    { "stoi i32_neg", "-305419896", "-305419896" },
    { "stoi i32_max", "2147483647", "2147483647" },
    { "stoi i32_min", "-2147483648", "-2147483648" },
    { "stoi i64_pos", "1311768467463790320", "1311768467463790320" },
    { "stoi i64_neg", "-1311768467463790320", "-1311768467463790320" },
    { "stoi i61_max", "2305843009213693951", "2305843009213693951" },
    { "stoi i61_min", "-2305843009213693952", "-2305843009213693952" },
    { "stoi i61_over", "2305843009213693952", "2305843009213693952" },
    { "stoi i61_under", "-2305843009213693953", "-2305843009213693953" },
    { "stoi i128_pos", "24197857203266734864793317670504947440", "24197857203266734864793317670504947440" },
    { "stoi i128_neg", "-24197857203266734864793317670504947440", "-24197857203266734864793317670504947440" },
  };
  for (size_t i = 0; i < sizeof(str_cases) / sizeof(str_cases[0]); i++) {
    BValue s = bsts_string_from_utf8_bytes_static(strlen(str_cases[i].text), str_cases[i].text);
    BValue opt = bsts_string_to_integer(s);
    assert_option_int(opt, str_cases[i].expected, str_cases[i].name);
  }

  struct StrToIntCase none_cases[] = {
    { "stoi empty", "", NULL },
    { "stoi dash", "-", NULL },
    { "stoi junk", "12x3", NULL },
  };
  for (size_t i = 0; i < sizeof(none_cases) / sizeof(none_cases[0]); i++) {
    BValue s = bsts_string_from_utf8_bytes_static(strlen(none_cases[i].text), none_cases[i].text);
    BValue opt = bsts_string_to_integer(s);
    assert_option_none(opt, none_cases[i].name);
  }
}

static int bytes_to_string_finalized = 0;

static void count_bytes_to_string_finalized(void* obj, void* client_data) {
  (void)obj;
  (void)client_data;
  bytes_to_string_finalized++;
}

#define BYTES_TO_STRING_COUNT 64
// longer than a String holds in its header, so the String shares the buffer
#define BYTES_TO_STRING_LEN 64
// a root for the collector: every String here stays reachable
static BValue bytes_to_string_roots[BYTES_TO_STRING_COUNT];

static int bytes_to_string_offset(int i) {
  // half are slices, whose bytes start inside the buffer
  return (i % 2) * 8;
}

static void bytes_to_string_make(int i) {
  uint8_t* data = bsts_bytes_alloc_data(BYTES_TO_STRING_LEN);
  memset(data, 'a' + (i % 26), BYTES_TO_STRING_LEN);
  GC_register_finalizer_no_order(data, count_bytes_to_string_finalized, NULL, NULL, NULL);
  int offset = bytes_to_string_offset(i);
  BValue bytes = bsts_bytes_wrap(data + offset, (size_t)(BYTES_TO_STRING_LEN - offset));
  BValue opt = bsts_glob_Bosatsu_l_Bytes_l_utf8__Bytes__to__String(bytes);
  assert(bsts_option_is_some(opt), "valid utf8 bytes should convert to a String");
  bytes_to_string_roots[i] = bsts_option_get(opt);
}

// utf8_Bytes_to_String shares the buffer of its Bytes with the String. The
// String has to keep that buffer alive after the Bytes is gone.
static void test_bytes_to_string_keeps_buffer_alive(void) {
  bytes_to_string_finalized = 0;
  for (int i = 0; i < BYTES_TO_STRING_COUNT; i++) {
    bytes_to_string_make(i);
  }
  for (int round = 0; round < 3; round++) {
    GC_gcollect();
    GC_invoke_finalizers();
  }
  if (bytes_to_string_finalized != 0) {
    printf("%d of %d buffers were collected while their String was reachable\n",
        bytes_to_string_finalized, BYTES_TO_STRING_COUNT);
    exit(1);
  }
  // anything collected by mistake would be reused here
  for (int i = 0; i < 8 * BYTES_TO_STRING_COUNT; i++) {
    char* reuse = GC_malloc_atomic(BYTES_TO_STRING_LEN);
    assert(reuse != NULL, "GC_malloc_atomic should succeed");
    memset(reuse, '!', BYTES_TO_STRING_LEN);
  }
  char expected[BYTES_TO_STRING_LEN];
  for (int i = 0; i < BYTES_TO_STRING_COUNT; i++) {
    memset(expected, 'a' + (i % 26), BYTES_TO_STRING_LEN);
    assert_string_bytes(
        bytes_to_string_roots[i],
        expected,
        (size_t)(BYTES_TO_STRING_LEN - bytes_to_string_offset(i)),
        "a String made from Bytes should keep its contents across collections");
  }
  for (int i = 0; i < BYTES_TO_STRING_COUNT; i++) {
    bytes_to_string_roots[i] = 0;
  }
}

static int slice_storage_finalized = 0;

static void count_slice_storage_finalized(void* obj, void* client_data) {
  (void)obj;
  (void)client_data;
  slice_storage_finalized++;
}

#define SLICE_KEEPS_COUNT 32
// Longer than BSTS_TINY_BYTES_MAX_LEN: a shorter Bytes slice is copied into
// an immediate and shares nothing.
#define SLICE_KEEPS_TAIL 8
// Two storage sizes: one the collector keeps among its small objects, and
// one that spans several of its heap blocks, where a pointer into a later
// block has to be traced back to the start of the object.
static const size_t slice_keeps_lens[2] = { 64, 8192 };
// A root for the collector. Only slices are kept, and a slice holds no
// pointer to the start of the storage it reads.
static BValue slice_keeps_arrays[2][SLICE_KEEPS_COUNT];
static BValue slice_keeps_bytes[2][SLICE_KEEPS_COUNT];

static int64_t slice_keeps_item(int size, int i, size_t idx) {
  return (int64_t)size * 1000000 + (int64_t)i * 10000 + (int64_t)idx;
}

static uint8_t slice_keeps_byte(int i, size_t idx) {
  return (uint8_t)(i * 31 + (int)(idx % 251));
}

// In a function of its own, so that no pointer to the whole value stays in
// the frame of the test.
static void slice_keeps_make(int size, int i) {
  size_t len = slice_keeps_lens[size];
  BValue start = bsts_int64_from_int64((int64_t)(len - SLICE_KEEPS_TAIL));
  BValue end = bsts_int64_from_int64((int64_t)len);

  BValue* items = bsts_array_alloc_data("slice_keeps_make", len);
  for (size_t idx = 0; idx < len; idx++) {
    items[idx] = bsts_int64_from_int64(slice_keeps_item(size, i, idx));
  }
  GC_register_finalizer_no_order(items, count_slice_storage_finalized, NULL, NULL, NULL);
  slice_keeps_arrays[size][i] =
      bsts_glob_Bosatsu_l_Array_l_slice__Array(bsts_array_wrap(items, len), start, end);

  uint8_t* bytes = bsts_bytes_alloc_data(len);
  for (size_t idx = 0; idx < len; idx++) {
    bytes[idx] = slice_keeps_byte(i, idx);
  }
  GC_register_finalizer_no_order(bytes, count_slice_storage_finalized, NULL, NULL, NULL);
  slice_keeps_bytes[size][i] =
      bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(bsts_bytes_wrap(bytes, len), start, end);
}

// An Array or Bytes header is a pointer to its first item and a length. A
// slice of the end of a value therefore points into the middle of that
// value's storage, and must keep all of it alive once the value is gone.
static void test_slices_keep_their_storage_alive(void) {
  slice_storage_finalized = 0;
  for (int size = 0; size < 2; size++) {
    for (int i = 0; i < SLICE_KEEPS_COUNT; i++) {
      slice_keeps_make(size, i);
    }
  }
  for (int round = 0; round < 3; round++) {
    GC_gcollect();
    GC_invoke_finalizers();
  }
  if (slice_storage_finalized != 0) {
    printf("%d of %d storages were collected while a slice of them was reachable\n",
        slice_storage_finalized, 4 * SLICE_KEEPS_COUNT);
    exit(1);
  }
  // anything collected by mistake would be reused here
  for (int size = 0; size < 2; size++) {
    for (int i = 0; i < 8 * SLICE_KEEPS_COUNT; i++) {
      size_t bytes = sizeof(BValue) * slice_keeps_lens[size];
      char* reuse = GC_malloc_atomic(bytes);
      assert(reuse != NULL, "GC_malloc_atomic should succeed");
      memset(reuse, '!', bytes);
    }
  }
  for (int size = 0; size < 2; size++) {
    size_t first = slice_keeps_lens[size] - SLICE_KEEPS_TAIL;
    for (int i = 0; i < SLICE_KEEPS_COUNT; i++) {
      BSTS_Array* items = BSTS_PTR(BSTS_Array, slice_keeps_arrays[size][i]);
      BValue bytes_value = slice_keeps_bytes[size][i];
      assert(!bsts_is_immediate(bytes_value), "a slice this long is not an immediate");
      BSTS_Bytes bytes = bsts_bytes_view(&bytes_value);
      assert(items->len == SLICE_KEEPS_TAIL, "an Array slice should keep its length");
      assert(bytes.len == SLICE_KEEPS_TAIL, "a Bytes slice should keep its length");
      for (size_t idx = 0; idx < SLICE_KEEPS_TAIL; idx++) {
        assert(
            bsts_int64_to_int64(items->data[idx]) == slice_keeps_item(size, i, first + idx),
            "an Array slice should keep its items across collections");
        assert(
            bytes.data[idx] == slice_keeps_byte(i, first + idx),
            "a Bytes slice should keep its bytes across collections");
      }
      slice_keeps_arrays[size][i] = 0;
      slice_keeps_bytes[size][i] = 0;
    }
  }
}

void test_runtime_strings(void) {

  char* hello = "hello1";

#if !defined(_WIN32)
  assert_child_aborts(call_string_copy_too_large, "oversized copy string should abort");
  assert_child_aborts(call_string_static_too_large, "oversized static string should abort");
  assert_child_aborts(call_string_alloc_too_large, "oversized mutable string should abort");
#endif

  {
    BValue ch_ascii = bsts_char_from_code_point('A');
    BValue ch_null = bsts_char_from_code_point(0);
    BValue ch_smile = bsts_char_from_code_point(0x1F60A);
    assert(bsts_char_code_point_from_value(ch_ascii) == 'A', "char ascii roundtrip");
    assert(bsts_char_code_point_from_value(ch_null) == 0, "char NUL roundtrip");
    assert(bsts_char_code_point_from_value(ch_smile) == 0x1F60A, "char 4-byte roundtrip");
  }

  BValue v1 = bsts_string_from_utf8_bytes_copy(5, "hello");
  // we can ignore trailing byte string on hello, by taking the front
  BValue v2 = bsts_string_from_utf8_bytes_static(5, hello);
  assert(bsts_string_equals(v1, v2), "v1 == v2");
  assert(bsts_string_equals(v1, v1), "v1 == v1");
  assert(bsts_string_equals(v2, v2), "v2 == v2");
  //codepoint tests
  assert(bsts_string_code_point_bytes(v1, 0) == 1, "code_point_bytes(v[0]) == 1");
  assert(bsts_string_char_at(v1, 0) == bsts_char_from_code_point(104), "char_at(v, 0) == 104");
  assert(bsts_string_char_at(v1, 1) == bsts_char_from_code_point(101), "char_at(v, 1) == 101");
  BValue v3 = bsts_string_from_utf8_bytes_static(4, "\x00F0\x009F\x0098\x008A");
  assert(bsts_string_char_at(v3, 0) == bsts_char_from_code_point(0x1F60A), "smiley check char");
  assert(bsts_string_code_point_bytes(v3, 0) == 4, "smiley length");

  BValue v1tail = bsts_string_substring_tail(v1, 1);
  BValue v2tail = bsts_string_substring_tail(v2, 1);
  BValue tail_expected = bsts_string_from_utf8_bytes_static(4, "ello");
  assert(bsts_string_equals(v1tail, v2tail), "v1tail == v2tail");
  assert(bsts_string_equals(v1tail, tail_expected), "v1tail == expected");

  {
    BValue hello_world1 = bsts_string_from_utf8_bytes_static(11, "hello world");
    BValue hello1 = bsts_string_from_utf8_bytes_static(5, "world");
    int64_t find1 = bsts_string_find(hello_world1, hello1, 0);
    assert(find1 == 6, "find1");
    int64_t find2 = bsts_string_find(hello_world1, hello1, 1);
    assert(find2 == 6, "find2");
    int64_t find3 = bsts_string_find(hello_world1, hello1, 7);
    assert(find3 == -1, "find3");
  }

  {
    BValue empty_a = bsts_string_from_utf8_bytes_static(0, NULL);
    BValue empty_b = bsts_string_from_utf8_bytes_static(0, "");
    assert(bsts_string_equals(empty_a, empty_b), "empty small strings compare equal");
    assert(bsts_string_utf8_len_ref(&empty_a) == 0, "empty small string has len 0");
    free_on_close(empty_a);
  }

  {
    BValue s7_static = bsts_string_from_utf8_bytes_static(7, "abcdefg");
    BValue s7_copy = bsts_string_from_utf8_bytes_copy(7, "abcdefg");
    BValue s8_static = bsts_string_from_utf8_bytes_static(8, "abcdefgh");
    assert(bsts_string_equals(s7_static, s7_copy), "small static/copy equals");
    assert(bsts_string_cmp(s7_static, s7_copy) == 0, "small static/copy cmp");
    assert(bsts_string_cmp(s7_static, s8_static) < 0, "small cmp against heap string");
    assert_string_bytes(s7_static, "abcdefg", 7, "small bytes roundtrip");
    assert_string_bytes(s8_static, "abcdefgh", 8, "heap bytes roundtrip");
  }

  {
    BValue barbara = bsts_string_from_utf8_bytes_static(7, "BARBARA");
    BValue linda = bsts_string_from_utf8_bytes_static(5, "LINDA");
    BValue a = bsts_string_from_utf8_bytes_static(1, "A");
    BValue c = bsts_string_from_utf8_bytes_static(1, "C");
    assert(bsts_string_cmp(barbara, linda) == -1, "cmp BARBARA < LINDA normalized");
    assert(bsts_string_cmp(linda, barbara) == 1, "cmp LINDA > BARBARA normalized");
    assert(bsts_string_cmp(a, c) == -1, "cmp A < C normalized");
    assert(bsts_string_cmp(c, a) == 1, "cmp C > A normalized");
  }

  {
    BValue u_e000 = bsts_char_from_code_point(0xE000);
    BValue u_ffff = bsts_char_from_code_point(0xFFFF);
    BValue u_10000 = bsts_char_from_code_point(0x10000);
    BValue a_u_e000 = bsts_string_from_utf8_bytes_static(4, "a\xEE\x80\x80");
    BValue a_u_10000 = bsts_string_from_utf8_bytes_static(5, "a\xF0\x90\x80\x80");

    assert(bsts_string_cmp(u_e000, u_10000) == -1, "cmp U+E000 < U+10000");
    assert(bsts_string_cmp(u_ffff, u_10000) == -1, "cmp U+FFFF < U+10000");
    assert(bsts_string_cmp(a_u_e000, a_u_10000) == -1, "cmp a+U+E000 < a+U+10000");
    assert(bsts_glob_Bosatsu_l_Predef_l_cmp__Char(u_e000, u_10000) == bsts_tag_value(0), "cmp_Char U+E000 < U+10000");
    assert(bsts_glob_Bosatsu_l_Predef_l_eq__Char(u_e000, u_e000) == bsts_bool(1), "eq_Char same");
    assert(bsts_glob_Bosatsu_l_Predef_l_eq__Char(u_e000, u_10000) == bsts_bool(0), "eq_Char different");
  }

  {
    BValue long_s = bsts_string_from_utf8_bytes_static(10, "0123456789");
    BValue mid = bsts_string_substring(long_s, 3, 7);
    BValue tail = bsts_string_substring_tail(long_s, 8);
    assert_string_bytes(mid, "3456", 4, "substring long->small");
    assert_string_bytes(tail, "89", 2, "substring_tail long->small");
    assert(bsts_string_find(long_s, mid, 0) == 3, "find long with small needle");
    assert(bsts_string_rfind(long_s, bsts_string_from_utf8_bytes_static(2, "89"), 9) == 8, "rfind long with small needle");
    assert(bsts_string_rfind(long_s, bsts_string_from_utf8_bytes_static(2, "89"), 100) == 8, "rfind clamps start");
    // The empty string occurs at every offset from 0 to the length.
    BValue empty = bsts_string_from_utf8_bytes_static(0, NULL);
    BValue abc = bsts_string_from_utf8_bytes_static(3, "abc");
    assert(bsts_string_find(long_s, empty, 10) == 10, "find empty at the end");
    assert(bsts_string_find(long_s, empty, 11) == -1, "find empty past the end");
    assert(bsts_string_rfind(long_s, empty, 4) == 4, "rfind empty");
    assert(bsts_string_rfind(long_s, empty, 100) == 10, "rfind empty clamps start");
    assert(bsts_string_rfind(abc, empty, 100) == 3, "rfind empty in tiny string clamps start");
    assert(bsts_string_rfind(empty, empty, 0) == 0, "rfind empty in empty");
  }

  {
    BValue small_hay = bsts_string_from_utf8_bytes_static(7, "abcbcba");
    BValue small_need = bsts_string_from_utf8_bytes_static(2, "bc");
    assert(bsts_string_find(small_hay, small_need, 0) == 1, "find in small haystack");
    assert(bsts_string_rfind(small_hay, small_need, 6) == 3, "rfind in small haystack");
    assert(bsts_string_char_at(small_hay, 6) == bsts_char_from_code_point('a'), "char_at small haystack");
  }

  {
    BValue a = bsts_string_from_utf8_bytes_static(3, "foo");
    BValue b = bsts_string_from_utf8_bytes_static(3, "bar");
    const char* a_bytes = bsts_string_utf8_bytes_ref(&a);
    char a_copy[3];
    memcpy(a_copy, a_bytes, 3);
    const char* b_bytes = bsts_string_utf8_bytes_ref(&b);
    assert(memcmp(a_copy, "foo", 3) == 0, "first small bytes survive second lookup");
    assert(memcmp(b_bytes, "bar", 3) == 0, "second small bytes are correct");
  }

  {
    BValue tiny = bsts_string_from_utf8_bytes_static(5, "abcde");
    BSTS_String_View view = bsts_string_view_ref(&tiny);
    const char* expected = ((const char*)(const void*)&tiny) + 1;
    assert(view.len == 5, "tiny view length");
    assert(view.bytes == expected, "tiny view points inside BValue storage");
    assert(view.bytes[5] == '\0', "tiny view is NUL terminated");
  }

  {
    // generated code writes a short literal as the constant the runtime
    // would build for the same bytes
    assert(BSTS_TINY_STRING_LITERAL(0, 0, 0, 0, 0, 0) ==
           bsts_string_from_utf8_bytes_static(0, ""), "tiny literal: empty");
    assert(BSTS_TINY_STRING_LITERAL(1, 'a', 0, 0, 0, 0) ==
           bsts_string_from_utf8_bytes_static(1, "a"), "tiny literal: one byte");
    assert(BSTS_TINY_STRING_LITERAL(5, 'a', 'b', 'c', 'd', 'e') ==
           bsts_string_from_utf8_bytes_static(5, "abcde"), "tiny literal: five bytes");
    assert(BSTS_TINY_STRING_LITERAL(2, 0xc3, 0xa9, 0, 0, 0) ==
           bsts_string_from_utf8_bytes_copy(2, "\xc3\xa9"), "tiny literal: two byte code point");
    assert(BSTS_TINY_STRING_LITERAL(1, 'a', 0, 0, 0, 0) ==
           bsts_char_from_code_point('a'), "tiny literal: a Char is its one code point string");

    // equality by word for two tiny strings, by bytes when a pointer is involved
    static const BSTS_String short_static = BSTS_STATIC_STRING_INIT(3, "abc");
    BValue behind_pointer = BSTS_VALUE_FROM_PTR(&short_static);
    BValue tiny_abc = BSTS_TINY_STRING_LITERAL(3, 'a', 'b', 'c', 0, 0);
    assert(bsts_string_equals(tiny_abc, tiny_abc), "tiny equals itself");
    assert(!bsts_string_equals(tiny_abc, BSTS_TINY_STRING_LITERAL(3, 'a', 'b', 'd', 0, 0)),
           "different tiny strings differ");
    assert(!bsts_string_equals(tiny_abc, BSTS_TINY_STRING_LITERAL(2, 'a', 'b', 0, 0, 0)),
           "tiny strings of different lengths differ");
    assert(bsts_string_equals(tiny_abc, behind_pointer), "tiny equals the same bytes behind a pointer");
    assert(bsts_string_equals(behind_pointer, tiny_abc), "and the other way around");
    assert(!bsts_string_equals(behind_pointer, BSTS_TINY_STRING_LITERAL(3, 'a', 'b', 'd', 0, 0)),
           "a pointer and a different tiny string differ");
  }

  {
    // A copied String is one allocation: its bytes follow its header.
    BValue copied = bsts_string_from_utf8_bytes_copy(16, "abcdefghijklmnop");
    BSTS_String* copied_str = BSTS_PTR(BSTS_String, copied);
    assert(copied_str->len == 16, "a copied string keeps its length");
    assert(copied_str->bytes == (const char*)(copied_str + 1), "a copied string's bytes follow its header");
    assert_string_bytes(copied, "abcdefghijklmnop", 16, "len16 bytes roundtrip");
    assert(GC_base((void*)copied_str->bytes) == (void*)copied_str, "a copied string is one allocation");

    BValue shortest = bsts_string_from_utf8_bytes_copy(6, "abcdef");
    assert(!bsts_is_immediate(shortest), "six bytes do not fit an immediate");
    assert_string_bytes(shortest, "abcdef", 6, "len6 bytes roundtrip");
    assert(bsts_is_immediate(bsts_string_from_utf8_bytes_copy(5, "abcde")), "five bytes are an immediate");

    // A long substring shares its parent's bytes, and a short one does not.
    BValue parent = bsts_string_from_utf8_bytes_copy(40, "0123456789abcdefghijklmnopqrstuvwxyzABCD");
    const char* parent_bytes = bsts_string_utf8_bytes_ref(&parent);
    BValue long_sub = bsts_string_substring(parent, 3, 3 + 16);
    assert(bsts_string_utf8_bytes_ref(&long_sub) == parent_bytes + 3, "a 16 byte substring points into its parent");
    assert_string_bytes(long_sub, "3456789abcdefghi", 16, "long substring bytes");
    BValue short_sub = bsts_string_substring(parent, 3, 3 + 15);
    const char* short_bytes = bsts_string_utf8_bytes_ref(&short_sub);
    assert(short_bytes < parent_bytes || short_bytes >= parent_bytes + 40, "a 15 byte substring is a copy");
    assert_string_bytes(short_sub, "3456789abcdefgh", 15, "short substring bytes");
    BValue sub_of_sub = bsts_string_substring(long_sub, 0, 16);
    assert(bsts_string_utf8_bytes_ref(&sub_of_sub) == parent_bytes + 3, "a substring of a substring points into the first parent");
  }

  {
    static const BSTS_String static_lit = BSTS_STATIC_STRING_INIT(18, "abcdefghijklmnopqr");
    BValue lit = BSTS_VALUE_FROM_PTR(&static_lit);
    const char* lit_bytes = bsts_string_utf8_bytes_ref(&lit);
    assert_string_bytes(lit, "abcdefghijklmnopqr", 18, "boxed static literal bytes");
    assert(lit_bytes == static_lit.bytes, "boxed static literal is zero-copy");
  }

}

#if !defined(_WIN32)
// Offsets past INT_MAX once wrapped in the string helpers. The string's bytes
// are a zero-filled mapping, which is valid UTF-8 (all NUL). Only its first
// page and its last, which holds the byte at offset past = 2^31, are
// readable, so an operation that reads any other byte faults: each one below
// has to reach the end of the string without scanning it.
static void test_strings_past_int_max(void) {
  const size_t len = (size_t)INT_MAX + 2;
  const size_t past = (size_t)INT_MAX + 1;
  const size_t page = (size_t)sysconf(_SC_PAGESIZE);
  void* mapping = mmap(NULL, len, PROT_NONE, MAP_PRIVATE | MAP_ANON, -1, 0);
  if (mapping == MAP_FAILED) {
    printf("skipping test_strings_past_int_max: mmap of %zu bytes failed\n", len);
    return;
  }
  const char* zeros = (const char*)mapping;
  // past is a power of two at least the page size, so zeros + past starts a
  // page
  if (mprotect(mapping, page, PROT_READ) != 0 ||
      mprotect((char*)mapping + past, len - past, PROT_READ) != 0) {
    printf("skipping test_strings_past_int_max: mprotect failed\n");
    munmap(mapping, len);
    return;
  }
  BValue value = bsts_string_from_utf8_bytes_static(len, zeros);
  BValue nul = bsts_string_from_utf8_bytes_copy(1, zeros);
  BValue nul_char = bsts_char_from_code_point(0);

  assert(bsts_string_utf8_len_ref(&value) == len, "long string length");
  assert(bsts_string_find(value, nul, 0) == 0, "find from 0 in long string");
  assert(bsts_string_find(value, nul, past) == (int64_t)past, "find past INT_MAX");
  assert(bsts_string_find(value, nul, len) == -1, "find past the end");
  assert(bsts_string_rfind(value, nul, len) == (int64_t)(len - 1), "rfind from the end of a long string");
  assert(bsts_string_rfind(value, nul, past) == (int64_t)past, "rfind past INT_MAX");
  assert(bsts_string_char_at(value, past) == nul_char, "char_at past INT_MAX");
  assert(bsts_string_code_point_bytes(value, len - 1) == 1, "code_point_bytes at the last byte");
  assert(bsts_string_code_point_bytes(value, len) == -1, "code_point_bytes past the end");
  assert(bsts_string_substring(value, past + 1, past) == 0, "substring with end before start");
  assert(bsts_string_substring(value, 0, len + 1) == 0, "substring past the end");

  BValue tail = bsts_string_substring_tail(value, past);
  assert(bsts_string_utf8_len_ref(&tail) == len - past, "substring_tail past INT_MAX");
  BValue middle = bsts_string_substring(value, 1, len - 1);
  assert(bsts_string_utf8_len_ref(&middle) == len - 2, "substring longer than INT_MAX");

  // A long slice shares the input's bytes, and find and rfind take a needle
  // cut from the haystack at the first offset they try without comparing
  // its bytes, so dropping a known prefix or suffix of a slice is O(1).
  // Compared byte by byte, each search below would fault on the second page.
  BSTS_String_View middle_view = bsts_string_view_ref(&middle);
  assert(middle_view.bytes == zeros + 1, "long substring shares bytes");
  assert(bsts_string_find(value, middle, 1) == 1, "find a slice where it was cut");
  BValue suffix = bsts_string_substring_tail(value, 1);
  assert(bsts_string_rfind(value, suffix, len) == 1, "rfind a slice where it was cut");

  BValue part = bsts_glob_Bosatsu_l_Predef_l_partition__String(value, nul);
  assert(bsts_option_is_some(part), "partition long string is Some");
  BValue part_pair = bsts_option_get(part);
  BValue part_left = get_struct_index(part_pair, 0);
  BValue part_right = get_struct_index(part_pair, 1);
  assert(bsts_string_utf8_len_ref(&part_left) == 0, "partition long string left");
  assert(bsts_string_utf8_len_ref(&part_right) == len - 1, "partition long string right");

  BValue rpart = bsts_glob_Bosatsu_l_Predef_l_rpartition__String(value, nul);
  assert(bsts_option_is_some(rpart), "rpartition long string is Some");
  BValue rpart_pair = bsts_option_get(rpart);
  BValue rpart_left = get_struct_index(rpart_pair, 0);
  BValue rpart_right = get_struct_index(rpart_pair, 1);
  assert(bsts_string_utf8_len_ref(&rpart_left) == len - 1, "rpartition long string left");
  assert(bsts_string_utf8_len_ref(&rpart_right) == 0, "rpartition long string right");

  munmap(mapping, len);
}
#endif

// The Float64 order written on bit patterns: every NaN is one value below
// all numbers, the two zeros are one value, and every other value keeps its
// numeric order. The runtime compares doubles instead, and is checked
// against this.
static _Bool float64_reference_is_nan(uint64_t bits) {
  return (bits & UINT64_C(0x7ff0000000000000)) == UINT64_C(0x7ff0000000000000) &&
      (bits & UINT64_C(0x000fffffffffffff)) != 0;
}

// A key whose unsigned order is the numeric order of the values that are
// not NaN.
static uint64_t float64_reference_key(uint64_t bits) {
  if ((bits << 1) == 0) bits = 0;
  return (bits >> 63) ? ~bits : (bits | UINT64_C(0x8000000000000000));
}

static int float64_reference_cmp(uint64_t left, uint64_t right) {
  _Bool left_nan = float64_reference_is_nan(left);
  _Bool right_nan = float64_reference_is_nan(right);
  if (left_nan || right_nan) return (int)right_nan - (int)left_nan;
  uint64_t left_key = float64_reference_key(left);
  uint64_t right_key = float64_reference_key(right);
  return (left_key > right_key) - (left_key < right_key);
}

void test_float64(void) {
  uint64_t bits_cases[] = {
    UINT64_C(0x0000000000000000),
    UINT64_C(0x8000000000000000),
    UINT64_C(0x3ff0000000000000),
    UINT64_C(0xbff0000000000000),
    UINT64_C(0x7ff0000000000000),
    UINT64_C(0xfff0000000000000),
    UINT64_C(0x7ff8000000000001),
    UINT64_C(0x7ff8000000000002),
    UINT64_C(0x0000000000000001),
    UINT64_C(0x7fefffffffffffff)
  };
  for (size_t i = 0; i < sizeof(bits_cases) / sizeof(bits_cases[0]); i++) {
    BValue v = bsts_float64_from_bits(bits_cases[i]);
    assert_u64_equals(bsts_float64_to_bits(v), bits_cases[i], "float bits roundtrip");
  }

  BValue neg_zero = bsts_float64_from_bits(UINT64_C(0x8000000000000000));
  BValue pos_zero = bsts_float64_from_bits(UINT64_C(0x0000000000000000));
  BValue nan1 = bsts_float64_from_bits(UINT64_C(0x7ff8000000000001));
  BValue nan2 = bsts_float64_from_bits(UINT64_C(0x7ff8000000000002));
  BValue one = bsts_float64_from_double(1.0);
  BValue two = bsts_float64_from_double(2.0);

  assert(bsts_float64_cmp_total(nan1, one) < 0, "nan sorts before non-nan");
  assert(bsts_float64_cmp_total(one, nan1) > 0, "non-nan sorts after nan");
  assert(bsts_float64_cmp_total(nan1, nan2) == 0, "all nan compare equal");
  assert(bsts_float64_cmp_total(neg_zero, pos_zero) == 0, "-0.0 compares equal to 0.0");
  assert(bsts_float64_cmp_total(one, two) < 0, "1.0 < 2.0");
  assert(bsts_float64_equals(neg_zero, pos_zero) == 1, "float equality treats signed zeros as equal");
  assert(bsts_float64_equals(nan1, nan2) == 1, "float equality matches all nan values");
  assert(bsts_bool_value(bsts_glob_Bosatsu_l_Predef_l_eq__Float64(neg_zero, pos_zero)),
      "predef eq_Float64 treats signed zeros as equal");
  assert(bsts_bool_value(bsts_glob_Bosatsu_l_Predef_l_eq__Float64(nan1, nan2)),
      "predef eq_Float64 treats all nan values as equal");
  assert(!bsts_bool_value(bsts_glob_Bosatsu_l_Predef_l_eq__Float64(one, two)),
      "predef eq_Float64 is false for different finite values");

  // Every relation on every pair of a table that holds each kind of value:
  // NaNs of either sign and payload, both zeros, both infinities, and the
  // smallest and largest magnitudes.
  static const uint64_t order_cases[] = {
    UINT64_C(0x7ff8000000000000), UINT64_C(0xfff8000000000000),
    UINT64_C(0x7ff0000000000001), UINT64_C(0xfff0000000000001),
    UINT64_C(0x7fffffffffffffff), UINT64_C(0xffffffffffffffff),
    UINT64_C(0xfff0000000000000), UINT64_C(0xffefffffffffffff),
    UINT64_C(0xc010000000000000), UINT64_C(0xbff0000000000000),
    UINT64_C(0x8010000000000000), UINT64_C(0x8000000000000001),
    UINT64_C(0x8000000000000000), UINT64_C(0x0000000000000000),
    UINT64_C(0x0000000000000001), UINT64_C(0x0010000000000000),
    UINT64_C(0x3ff0000000000000), UINT64_C(0x3ff0000000000001),
    UINT64_C(0x4010000000000000), UINT64_C(0x7fefffffffffffff),
    UINT64_C(0x7ff0000000000000)
  };
  enum { order_count = sizeof(order_cases) / sizeof(order_cases[0]) };
  for (size_t i = 0; i < order_count; i++) {
    for (size_t j = 0; j < order_count; j++) {
      int expected = float64_reference_cmp(order_cases[i], order_cases[j]);
      BValue l = bsts_float64_from_bits(order_cases[i]);
      BValue r = bsts_float64_from_bits(order_cases[j]);
      int cmp = bsts_float64_cmp_total(l, r);
      assert((cmp > 0) - (cmp < 0) == expected, "float order agrees with its definition on bits");
      assert(bsts_float64_lt(l, r) == (expected < 0), "float less-than agrees with the order");
      assert(bsts_float64_lte(l, r) == (expected <= 0), "float at-most agrees with the order");
      assert(bsts_float64_gt(l, r) == (expected > 0), "float greater-than agrees with the order");
      assert(bsts_float64_gte(l, r) == (expected >= 0), "float at-least agrees with the order");
      assert(bsts_float64_equals(l, r) == (expected == 0), "float equality agrees with the order");
      assert(bsts_glob_Bosatsu_l_Predef_l_cmp__Float64(l, r) == bsts_tag_value(expected + 1),
          "predef cmp_Float64 agrees with the order");
    }
  }

  // An Int is converted inline when it is a small one, and by the rounding
  // slow path otherwise. The two meet at 2^62.
  static const int64_t int_cases[] = {
    0, 1, -1, 7, -7, INT32_MAX, INT32_MIN, INT64_C(9007199254740993), -INT64_C(9007199254740993),
    (INT64_C(1) << 62) - 1, INT64_C(1) << 62, -(INT64_C(1) << 62), -(INT64_C(1) << 62) - 1, INT64_MAX, INT64_MIN
  };
  for (size_t i = 0; i < sizeof(int_cases) / sizeof(int_cases[0]); i++) {
    BValue converted = bsts_glob_Bosatsu_l_Num_l_Float64_l_int__to__Float64(bsts_integer_from_int64(int_cases[i]));
    assert_u64_equals(bsts_float64_to_bits(converted),
        bsts_float64_to_bits(bsts_float64_from_double((double)int_cases[i])),
        "int_to_Float64 rounds an Int as a C conversion does");
  }

  for (size_t i = 0; i < sizeof(bits_cases) / sizeof(bits_cases[0]); i++) {
    BValue f = bsts_float64_from_bits(bits_cases[i]);
    BValue as_int = bsts_glob_Bosatsu_l_Num_l_Float64_l_float64__bits__to__Int(f);
    BValue round = test_int_bits_to_float64(as_int);
    assert_u64_equals(bsts_float64_to_bits(round), bits_cases[i], "float64 <-> int bits roundtrip");
  }

  BValue minus_one = bsts_integer_from_int(-1);
  BValue minus_one_float = test_int_bits_to_float64(minus_one);
  assert_u64_equals(bsts_float64_to_bits(minus_one_float), UINT64_C(0xffffffffffffffff), "int_bits uses low 64 two's complement");

  {
    BValue inf_str = bsts_string_from_utf8_bytes_static(3, "\xE2\x88\x9E");
    BValue parsed = bsts_glob_Bosatsu_l_Num_l_Float64_l_string__to__Float64(inf_str);
    assert_option_float_bits(parsed, UINT64_C(0x7ff0000000000000), "parse +infinity");
  }
  {
    BValue ninf_str = bsts_string_from_utf8_bytes_static(4, "-\xE2\x88\x9E");
    BValue parsed = bsts_glob_Bosatsu_l_Num_l_Float64_l_string__to__Float64(ninf_str);
    assert_option_float_bits(parsed, UINT64_C(0xfff0000000000000), "parse -infinity");
  }
  {
    uint64_t nan_bits = UINT64_C(0x7ff80000000000ab);
    BValue nanv = bsts_float64_from_bits(nan_bits);
    BValue nan_str = bsts_glob_Bosatsu_l_Num_l_Float64_l_float64__to__String(nanv);
    BValue parsed = bsts_glob_Bosatsu_l_Num_l_Float64_l_string__to__Float64(nan_str);
    assert_option_float_bits(parsed, nan_bits, "parse NaN payload");
  }
  {
    BValue nan_lit = bsts_string_from_utf8_bytes_static(4, ".NaN");
    BValue parsed = bsts_glob_Bosatsu_l_Num_l_Float64_l_string__to__Float64(nan_lit);
    assert(bsts_option_is_some(parsed), "parse .NaN returns Some");
    assert(isnan(bsts_float64_to_double(bsts_option_get(parsed))), "parse .NaN produces NaN");
  }
  {
    BValue bad = bsts_string_from_utf8_bytes_static(6, "nope42");
    BValue parsed = bsts_glob_Bosatsu_l_Num_l_Float64_l_string__to__Float64(bad);
    assert(!bsts_option_is_some(parsed), "invalid float string returns None");
  }
}

void test_int64(void) {
  uint64_t bits_cases[] = {
    UINT64_C(0x0000000000000000),
    UINT64_C(0x0000000000000001),
    UINT64_C(0xffffffffffffffff),
    UINT64_C(0x7fffffffffffffff),
    UINT64_C(0x8000000000000000),
    UINT64_C(0x1234567890abcdef)
  };

  for (size_t i = 0; i < sizeof(bits_cases) / sizeof(bits_cases[0]); i++) {
    BValue v = bsts_int64_from_bits(bits_cases[i]);
    assert_u64_equals(bsts_int64_to_bits(v), bits_cases[i], "int64 bits roundtrip");
  }

  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_min__value__Int64(),
      UINT64_C(0x8000000000000000),
      "min_value_Int64 bits");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_max__value__Int64(),
      UINT64_C(0x7fffffffffffffff),
      "max_value_Int64 bits");

  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_int__to__Int64(bsts_integer_from_int64(INT64_MIN)),
      UINT64_C(0x8000000000000000),
      "safe int64 min conversion");
  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_int__to__Int64(bsts_integer_from_int64(INT64_MAX)),
      UINT64_C(0x7fffffffffffffff),
      "safe int64 max conversion");
  {
    BValue too_big = bsts_integer_add(
        bsts_integer_from_int64(INT64_MAX),
        bsts_integer_from_int(1));
    BValue too_small = bsts_integer_add(
        bsts_integer_from_int64(INT64_MIN),
        bsts_integer_from_int(-1));
    assert_option_none(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_int__to__Int64(too_big),
        "safe int64 rejects max + 1");
    assert_option_none(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_int__to__Int64(too_small),
        "safe int64 rejects min - 1");
  }

  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_int__low__bits__to__Int64(bsts_integer_from_int(-1)),
      UINT64_C(0xffffffffffffffff),
      "low bits conversion keeps two's complement");
  assert_int_string(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_int64__to__Int(bsts_int64_from_bits(UINT64_C(0xffffffffffffffff))),
      "-1",
      "int64_to_Int decodes signed payload");

  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_add__Int64(
          bsts_int64_from_int64(INT64_MAX),
          bsts_int64_from_int64(1)),
      UINT64_C(0x8000000000000000),
      "add wraps to min_value_Int64");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_sub__Int64(
          bsts_int64_from_int64(INT64_MIN),
          bsts_int64_from_int64(1)),
      UINT64_C(0x7fffffffffffffff),
      "sub wraps to max_value_Int64");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_mul__Int64(
          bsts_int64_from_int64(INT64_MIN),
          bsts_int64_from_int64(-1)),
      UINT64_C(0x8000000000000000),
      "mul wraps min_value_Int64 * -1");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_div__Int64(
          bsts_int64_from_int64(-5),
          bsts_int64_from_int64(3)),
      UINT64_C(0xfffffffffffffffe),
      "division uses floor semantics");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_div__Int64(
          bsts_int64_from_int64(INT64_MIN),
          bsts_int64_from_int64(-1)),
      UINT64_C(0x8000000000000000),
      "division overflow wraps to min_value_Int64");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_div__Int64(
          bsts_int64_from_int64(1234),
          bsts_int64_from_int64(0)),
      UINT64_C(0x0000000000000000),
      "division by zero returns zero");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_mod__Int64(
          bsts_int64_from_int64(5),
          bsts_int64_from_int64(-3)),
      UINT64_C(0xffffffffffffffff),
      "mod_Int64 keeps the divisor sign");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_mod__Int64(
          bsts_int64_from_int64(1234),
          bsts_int64_from_int64(0)),
      UINT64_C(0x00000000000004d2),
      "mod_Int64 by zero returns the left value");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_mod__Int64(
          bsts_int64_from_int64(INT64_MIN),
          bsts_int64_from_int64(-1)),
      UINT64_C(0x0000000000000000),
      "mod_Int64 of min_value_Int64 by -1 is zero");

  // The division law, x = d * (x / d) + (x mod d) in wrapping arithmetic, on
  // every pair of these values. They include a zero divisor, where the
  // quotient is zero and the remainder is x, and min_value_Int64 with -1,
  // the one quotient that does not fit. With the law, the range of the
  // remainder fixes both results: it is zero or has the divisor's sign, and
  // is smaller than the divisor in magnitude.
  static const int64_t divmod_edges[] = {
    INT64_MIN, INT64_MIN + 1, -1000000007, -3, -2, -1, 0,
    1, 2, 3, 1000000007, INT64_MAX - 1, INT64_MAX
  };
  size_t divmod_edge_count = sizeof(divmod_edges) / sizeof(divmod_edges[0]);
  for (size_t xi = 0; xi < divmod_edge_count; xi++) {
    for (size_t di = 0; di < divmod_edge_count; di++) {
      int64_t x = divmod_edges[xi];
      int64_t d = divmod_edges[di];
      BValue quot = bsts_glob_Bosatsu_l_Num_l_Int64_l_div__Int64(
          bsts_int64_from_int64(x), bsts_int64_from_int64(d));
      BValue rem = bsts_glob_Bosatsu_l_Num_l_Int64_l_mod__Int64(
          bsts_int64_from_int64(x), bsts_int64_from_int64(d));
      assert_u64_equals(
          (uint64_t)d * bsts_int64_to_bits(quot) + bsts_int64_to_bits(rem),
          (uint64_t)x,
          "x = d * div_Int64(x, d) + mod_Int64(x, d)");
      int64_t r = bsts_int64_to_int64(rem);
      if (d == 0) {
        assert(bsts_int64_to_int64(quot) == 0, "div_Int64 by zero is zero");
        assert(r == x, "mod_Int64 by zero is the left value");
      }
      else if (d > 0) {
        assert(0 <= r && r < d, "mod_Int64 by a positive divisor is in [0, d)");
      }
      else {
        assert(d < r && r <= 0, "mod_Int64 by a negative divisor is in (d, 0]");
      }
    }
  }

  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_and__Int64(
          bsts_int64_from_bits(UINT64_C(0xffff0000ffff0000)),
          bsts_int64_from_bits(UINT64_C(0x0f0f0f0f0f0f0f0f))),
      UINT64_C(0x0f0f00000f0f0000),
      "bitwise and keeps low bits");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_or__Int64(
          bsts_int64_from_bits(UINT64_C(0xf0f00000f0f00000)),
          bsts_int64_from_bits(UINT64_C(0x0f0f0f0f0f0f0f0f))),
      UINT64_C(0xffff0f0fffff0f0f),
      "bitwise or keeps low bits");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_xor__Int64(
          bsts_int64_from_bits(UINT64_C(0xffff0000ffff0000)),
          bsts_int64_from_bits(UINT64_C(0x0f0f0f0f0f0f0f0f))),
      UINT64_C(0xf0f00f0ff0f00f0f),
      "bitwise xor keeps low bits");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_xor__Int64(
          bsts_int64_from_int64(0), bsts_int64_from_int64(-1)),
      UINT64_C(0xffffffffffffffff),
      "bitwise xor with minus one flips all bits");

  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(
          bsts_int64_from_int64(1),
          bsts_int64_from_int64(63)),
      UINT64_C(0x8000000000000000),
      "left shift keeps low 64 bits");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(
          bsts_int64_from_int64(1),
          bsts_int64_from_int64(64)),
      UINT64_C(0x0000000000000000),
      "left shift by >= 64 clears the value");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(
          bsts_int64_from_int64(1),
          bsts_int64_from_int64(-1)),
      UINT64_C(0x0000000000000000),
      "negative left shift becomes arithmetic right shift");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(
          bsts_int64_from_int64(-1),
          bsts_int64_from_int64(100)),
      UINT64_C(0xffffffffffffffff),
      "right shift keeps sign for large positive counts");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(
          bsts_int64_from_int64(1),
          bsts_int64_from_int64(-63)),
      UINT64_C(0x8000000000000000),
      "negative right shift becomes wrapped left shift");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(
          bsts_int64_from_bits(UINT64_C(0xffffffffffffffff)),
          bsts_int64_from_int64(1)),
      UINT64_C(0x7fffffffffffffff),
      "unsigned right shift clears the sign bit");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(
          bsts_int64_from_int64(1),
          bsts_int64_from_int64(-63)),
      UINT64_C(0x8000000000000000),
      "negative unsigned right shift becomes wrapped left shift");
  {
    // The extreme counts: INT64_MIN has no positive counterpart, so the
    // shifts must saturate without negating it.
    BValue huge_shift = bsts_int64_from_int64(INT64_MAX);
    BValue huge_neg_shift = bsts_int64_from_int64(INT64_MIN);
    assert_int64_bits(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(
            bsts_int64_from_int64(1),
            huge_shift),
        UINT64_C(0x0000000000000000),
        "huge left shift clears the value");
    assert_int64_bits(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(
            bsts_int64_from_int64(-1),
            huge_neg_shift),
        UINT64_C(0xffffffffffffffff),
        "huge negative left shift sign-fills");
    assert_int64_bits(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(
            bsts_int64_from_int64(-1),
            huge_shift),
        UINT64_C(0xffffffffffffffff),
        "huge right shift keeps the sign bit");
    assert_int64_bits(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(
            bsts_int64_from_int64(-1),
            huge_neg_shift),
        UINT64_C(0x0000000000000000),
        "huge negative right shift clears the value");
    assert_int64_bits(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(
            bsts_int64_from_bits(UINT64_C(0xffffffffffffffff)),
            huge_shift),
        UINT64_C(0x0000000000000000),
        "huge unsigned right shift clears the value");
    assert_int64_bits(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(
            bsts_int64_from_bits(UINT64_C(0xffffffffffffffff)),
            huge_neg_shift),
        UINT64_C(0x0000000000000000),
        "huge negative unsigned right shift clears the value");
  }
  {
    // Every count from -64 through 64 agrees with shifting one bit at a time.
    uint64_t samples[] = {
        UINT64_C(0), UINT64_C(1), UINT64_C(0x8000000000000000),
        UINT64_C(0xffffffffffffffff), UINT64_C(0x0123456789abcdef),
        UINT64_C(0xfedcba9876543210)};
    for (size_t sample = 0; sample < sizeof(samples) / sizeof(samples[0]); sample++) {
      uint64_t bits = samples[sample];
      uint64_t sign_bit = bits & UINT64_C(0x8000000000000000);
      uint64_t left = bits;
      uint64_t arithmetic = bits;
      uint64_t logical = bits;
      for (int64_t count = 0; count <= 64; count++) {
        BValue value = bsts_int64_from_bits(bits);
        assert_int64_bits(
            bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(
                value, bsts_int64_from_int64(count)),
            left, "left shift by each count");
        assert_int64_bits(
            bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(
                value, bsts_int64_from_int64(-count)),
            left, "negative right shift by each count");
        assert_int64_bits(
            bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(
                value, bsts_int64_from_int64(-count)),
            left, "negative unsigned right shift by each count");
        assert_int64_bits(
            bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(
                value, bsts_int64_from_int64(count)),
            arithmetic, "arithmetic right shift by each count");
        assert_int64_bits(
            bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(
                value, bsts_int64_from_int64(-count)),
            arithmetic, "negative left shift by each count");
        assert_int64_bits(
            bsts_glob_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(
                value, bsts_int64_from_int64(count)),
            logical, "unsigned right shift by each count");
        left <<= 1;
        logical >>= 1;
        arithmetic = (arithmetic >> 1) | sign_bit;
      }
    }
  }
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_popcount__Int64(
          bsts_int64_from_bits(UINT64_C(0xffffffffffffffff))),
      UINT64_C(64),
      "popcount_Int64 counts raw bits");
  {
    // The bit conversions reread the same word, so a NaN payload survives.
    uint64_t patterns[] = {
        UINT64_C(0), UINT64_C(0x8000000000000000), UINT64_C(0x3ff0000000000000),
        UINT64_C(0x7ff8000000000001), UINT64_C(0xfff0dead0000beef)};
    for (size_t idx = 0; idx < sizeof(patterns) / sizeof(patterns[0]); idx++) {
      BValue as_float =
          bsts_glob_Bosatsu_l_Num_l_Int64_l_int64__bits__to__Float64(
              bsts_int64_from_bits(patterns[idx]));
      assert(bsts_float64_to_bits(as_float) == patterns[idx],
             "int64_bits_to_Float64 keeps every bit");
      assert_int64_bits(
          bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__bits__to__Int64(as_float),
          patterns[idx],
          "float64_bits_to_Int64 keeps every bit");
    }
    assert_int64_bits(
        bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__bits__to__Int64(
            bsts_float64_from_double(1.0)),
        UINT64_C(0x3ff0000000000000),
        "float64_bits_to_Int64 of 1.0");
  }
  assert(
      bsts_bool_value(
          bsts_glob_Bosatsu_l_Num_l_Int64_l_eq__Int64(
              bsts_int64_from_int64(7),
              bsts_int64_from_int64(7))),
      "eq_Int64 true");
  assert(
      !bsts_bool_value(
          bsts_glob_Bosatsu_l_Num_l_Int64_l_eq__Int64(
              bsts_int64_from_int64(7),
              bsts_int64_from_int64(8))),
      "eq_Int64 false");

  assert(
      bsts_tag_of(
          bsts_glob_Bosatsu_l_Num_l_Int64_l_cmp__Int64(
              bsts_int64_from_int64(-1),
              bsts_int64_from_int64(1))) == 0,
      "cmp_Int64 sorts signed values");
  assert(
      bsts_tag_of(
          bsts_glob_Bosatsu_l_Num_l_Int64_l_cmp__Int64(
              bsts_int64_from_int64(7),
              bsts_int64_from_int64(7))) == 1,
      "cmp_Int64 eq");

  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(
          bsts_float64_from_double(1.5)),
      UINT64_C(0x0000000000000002),
      "float64_to_Int64 rounds ties to even");
  assert_u64_equals(
      bsts_float64_to_bits(bsts_float64_from_double(bsts_round_ties_even(0.5))),
      UINT64_C(0x0000000000000000),
      "round_ties_even rounds +0.5 to +0.0");
  assert_u64_equals(
      bsts_float64_to_bits(bsts_float64_from_double(bsts_round_ties_even(-0.5))),
      UINT64_C(0x8000000000000000),
      "round_ties_even rounds -0.5 to -0.0");
  assert_u64_equals(
      bsts_float64_to_bits(bsts_float64_from_double(bsts_round_ties_even(2.5))),
      UINT64_C(0x4000000000000000),
      "round_ties_even keeps even integer ties");
  assert_u64_equals(
      bsts_float64_to_bits(bsts_float64_from_double(bsts_round_ties_even(-1.5))),
      UINT64_C(0xc000000000000000),
      "round_ties_even handles negative half steps");
  assert_u64_equals(
      bsts_float64_to_bits(bsts_float64_from_double(bsts_round_ties_even(4503599627370496.0))),
      UINT64_C(0x4330000000000000),
      "round_ties_even leaves large integral values unchanged");
  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(
          bsts_float64_from_double(2.5)),
      UINT64_C(0x0000000000000002),
      "float64_to_Int64 keeps even ties");
  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(
          bsts_float64_from_double(-0.5)),
      UINT64_C(0x0000000000000000),
      "float64_to_Int64 handles negative ties");
  assert_option_none(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(
          bsts_float64_from_double(NAN)),
      "float64_to_Int64 rejects NaN");
  assert_option_none(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(
          bsts_float64_from_double(INFINITY)),
      "float64_to_Int64 rejects infinity");
  assert_option_none(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(
          bsts_float64_from_double(ldexp(1.0, 63))),
      "float64_to_Int64 rejects 2^63");
  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(
          bsts_float64_from_double(-ldexp(1.0, 63))),
      UINT64_C(0x8000000000000000),
      "float64_to_Int64 accepts -2^63");
  assert(
      bsts_float64_to_double(
          bsts_glob_Bosatsu_l_Num_l_Int64_l_int64__to__Float64(
              bsts_int64_from_int64(INT64_MIN))) == -ldexp(1.0, 63),
      "int64_to_Float64 matches Int conversion semantics");
}

#if !defined(_WIN32)
// Only the length is read before these calls abort, so the huge values need
// no storage.
static BValue test_huge_array(void) {
  static const BSTS_Array huge = { NULL, BSTS_ARRAY_MAX_LEN };
  return BSTS_VALUE_FROM_PTR(&huge);
}

static BValue array_huge_fn(BValue arg) {
  (void)arg;
  return test_huge_array();
}

static void call_wrap_array_too_large(void) {
  (void)bsts_array_wrap(NULL, BSTS_ARRAY_MAX_LEN + 1);
}

static void call_wrap_array_missing_data(void) {
  (void)bsts_array_wrap(NULL, 1);
}

static void call_range_too_large(void) {
  (void)bsts_glob_Bosatsu_l_Array_l_oversized__range(
      bsts_integer_from_uint64(UINT64_C(1) << 63));
}

static void call_payload_too_large(void) {
  (void)bsts_glob_Bosatsu_l_Proto_l_Wire_l_oversized__payload(
      bsts_int64_from_int64(INT64_C(1) << 31), bsts_int64_from_int64(INT32_MAX));
}

static void call_tabulate_array_too_large(void) {
  (void)bsts_glob_Bosatsu_l_Array_l_tabulate__Array(
      bsts_int64_from_int64(INT64_MAX),
      alloc_boxed_pure_fn1(array_identity_i64_fn));
}

static void call_concat_all_array_too_large(void) {
  BValue huge = test_huge_array();
  (void)bsts_glob_Bosatsu_l_Array_l_concat__all__Array(
      bsts_list_cons(huge, bsts_list_cons(huge, bsts_list_empty())));
}

static void call_flat_map_array_too_large(void) {
  BValue two =
      bsts_glob_Bosatsu_l_Array_l_tabulate__Array(
          bsts_int64_from_int64(2),
          alloc_boxed_pure_fn1(array_identity_i64_fn));
  (void)bsts_glob_Bosatsu_l_Array_l_flat__map__Array(
      two, alloc_boxed_pure_fn1(array_huge_fn));
}

static void call_insert_array_too_large(void) {
  (void)test_array_append(test_huge_array(), bsts_int64_from_int64(0));
}

static void call_tabulate_bytes_too_large(void) {
  (void)bsts_glob_Bosatsu_l_Bytes_l_tabulate__Bytes(
      bsts_int64_from_int64(INT64_MAX),
      alloc_boxed_pure_fn1(array_identity_i64_fn));
}

static void call_concat_all_bytes_too_large(void) {
  // Two lengths whose sum passes INT64_MAX, so it is no signed length.
  BValue huge = bsts_bytes_wrap(NULL, (size_t)INT64_MAX - 1);
  (void)bsts_glob_Bosatsu_l_Bytes_l_concat__all__Bytes(
      bsts_list_cons(huge, bsts_list_cons(huge, bsts_list_empty())));
}

// A result too long to allocate stops the program instead of coming back
// empty.
static void test_oversized_results_abort(void) {
  assert_child_aborts(call_wrap_array_too_large, "oversized array header should abort");
  assert_child_aborts(call_wrap_array_missing_data, "missing array data should abort");
  assert_child_aborts(call_range_too_large, "oversized range_Array should abort");
  assert_child_aborts(call_payload_too_large, "oversized field_length_delimited should abort");
  assert_child_aborts(call_tabulate_array_too_large, "oversized tabulate_Array should abort");
  assert_child_aborts(call_concat_all_array_too_large, "oversized concat_all_Array should abort");
  assert_child_aborts(call_flat_map_array_too_large, "oversized flat_map_Array should abort");
  assert_child_aborts(call_insert_array_too_large, "oversized insert_or_self_Array should abort");
  assert_child_aborts(call_tabulate_bytes_too_large, "oversized tabulate_Bytes should abort");
  assert_child_aborts(call_concat_all_bytes_too_large, "oversized concat_all_Bytes should abort");
}
#endif

static void test_array_single_element_updates(void) {
  BValue identity_fn = alloc_boxed_pure_fn1(array_identity_i64_fn);
  BValue base =
      bsts_glob_Bosatsu_l_Array_l_tabulate__Array(bsts_int64_from_int64(3), identity_fn);
  BValue view =
      bsts_glob_Bosatsu_l_Array_l_slice__Array(
          base, bsts_int64_from_int64(1), bsts_int64_from_int64(3));
  BValue empty = bsts_glob_Bosatsu_l_Array_l_empty__Array();
  BValue nine = bsts_int64_from_int64(9);

  uint64_t base_bits[] = { 0, 1, 2 };
  uint64_t front_bits[] = { 9, 0, 1, 2 };
  uint64_t middle_bits[] = { 0, 9, 1, 2 };
  uint64_t back_bits[] = { 0, 1, 2, 9 };
  uint64_t one_bits[] = { 9 };

  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(base, bsts_int64_from_int64(0), nine),
      front_bits, 4, "insert_or_self_Array at the front");
  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(base, bsts_int64_from_int64(1), nine),
      middle_bits, 4, "insert_or_self_Array in the middle");
  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(base, bsts_int64_from_int64(3), nine),
      back_bits, 4, "insert_or_self_Array at the length appends");
  assert(
      bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(base, bsts_int64_from_int64(4), nine) == base,
      "insert_or_self_Array past the length returns the array");
  assert(
      bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(base, bsts_int64_from_int64(-1), nine) == base,
      "insert_or_self_Array below zero returns the array");
  // An index whose low 32 bits are in range is still out of range.
  assert(
      bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(
          base, bsts_int64_from_int64((INT64_C(1) << 32) + 1), nine) == base,
      "insert_or_self_Array does not narrow the index");
  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(empty, bsts_int64_from_int64(0), nine),
      one_bits, 1, "insert_or_self_Array into an empty array");
  assert_int64_array_bits(base, base_bits, 3, "insert_or_self_Array leaves its input unchanged");

  uint64_t view_insert_bits[] = { 1, 9, 2 };
  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(view, bsts_int64_from_int64(1), nine),
      view_insert_bits, 3, "insert_or_self_Array uses slice-relative indexes");

  uint64_t no_front_bits[] = { 1, 2 };
  uint64_t no_middle_bits[] = { 0, 2 };
  uint64_t no_back_bits[] = { 0, 1 };
  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(base, bsts_int64_from_int64(0)),
      no_front_bits, 2, "remove_or_self_Array at the front");
  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(base, bsts_int64_from_int64(1)),
      no_middle_bits, 2, "remove_or_self_Array in the middle");
  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(base, bsts_int64_from_int64(2)),
      no_back_bits, 2, "remove_or_self_Array at the back");
  assert(
      bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(base, bsts_int64_from_int64(3)) == base,
      "remove_or_self_Array at the length returns the array");
  assert(
      bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(base, bsts_int64_from_int64(INT64_MIN)) == base,
      "remove_or_self_Array below zero returns the array");
  assert(
      bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(empty, bsts_int64_from_int64(0)) == empty,
      "remove_or_self_Array on an empty array returns it");
  assert(
      test_array_unbox(
          bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(
              test_array_append(empty, nine),
              bsts_int64_from_int64(0)))->len == 0,
      "remove_or_self_Array of the only item is empty");
  uint64_t view_remove_bits[] = { 2 };
  assert_int64_array_bits(
      bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(view, bsts_int64_from_int64(0)),
      view_remove_bits, 1, "remove_or_self_Array uses slice-relative indexes");
  assert_int64_array_bits(base, base_bits, 3, "remove_or_self_Array leaves its input unchanged");

  uint64_t view_append_bits[] = { 1, 2, 9 };
  assert_int64_array_bits(
      test_array_append(base, nine),
      back_bits, 4, "insert_or_self_Array at the length adds at the end");
  assert_int64_array_bits(
      test_array_append(empty, nine),
      one_bits, 1, "insert_or_self_Array at the length of an empty array");
  assert_int64_array_bits(
      test_array_append(view, nine),
      view_append_bits, 3, "insert_or_self_Array at the length copies only the slice");
}

static BValue bytes_index_plus_250_fn(BValue idx) {
  return bsts_int64_from_int64(bsts_int64_to_int64(idx) + 250);
}

// Not commutative, so the fold order shows in the result.
static BValue bytes_fold_times_3_plus_fn(BValue acc, BValue byte) {
  return bsts_int64_from_int64(bsts_int64_to_int64(acc) * 3 + bsts_int64_to_int64(byte));
}

// The same step for a right fold, which passes the byte first.
static BValue bytes_foldr_times_3_plus_fn(BValue byte, BValue acc) {
  return bytes_fold_times_3_plus_fn(acc, byte);
}

static BValue bytes_sum_int64_fn(BValue acc, BValue item) {
  return bsts_int64_from_int64(bsts_int64_to_int64(acc) + bsts_int64_to_int64(item));
}

// "acc * 256 + item" from the left, or "item * 256 + acc" from the right, so
// the result shows the order of the items.
static BValue bytes_shift_in_fn(BValue acc, BValue item) {
  return bsts_int64_from_int64(bsts_int64_to_int64(acc) * 256 + bsts_int64_to_int64(item));
}

static BValue bytes_shift_in_right_fn(BValue item, BValue acc) {
  return bytes_shift_in_fn(acc, item);
}

// A Bytes of the first `len` of `source`, built by a different external each
// time `how` changes, so that each one is seen to make the same value.
static BValue bytes_built(int how, const uint8_t* source, size_t len) {
  BValue list = bsts_list_empty();
  for (size_t i = len; i > 0; i--) {
    list = bsts_list_cons(bsts_integer_from_int((int)source[i - 1]), list);
  }
  switch (how) {
    case 0:
      return bsts_bytes_wrap(source, len);
    case 1:
      return bsts_glob_Bosatsu_l_Bytes_l_int__List__to__Bytes(list);
    case 2:
      return bsts_glob_Bosatsu_l_Bytes_l_int__Array__to__Bytes(
          bsts_glob_Bosatsu_l_Array_l_list__to__Array(list));
    case 3: {
      // one chunk per byte
      BValue chunks = bsts_list_empty();
      for (size_t i = len; i > 0; i--) {
        chunks = bsts_list_cons(bsts_bytes_wrap(source + (i - 1), 1), chunks);
      }
      return bsts_glob_Bosatsu_l_Bytes_l_concat__all__Bytes(chunks);
    }
    default: {
      // Leave padding on both sides and start the slice at an odd offset.
      size_t padded_len = 7 + len + 1;
      uint8_t* owned = bsts_bytes_alloc_data(padded_len);
      memset(owned, 0xEE, padded_len);
      memcpy(owned + 7, source, len);
      return bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
          bsts_bytes_wrap(owned, padded_len),
          bsts_int64_from_int64(7),
          bsts_int64_from_int64(7 + (int64_t)len));
    }
  }
}

#define BYTES_BUILT_WAYS 5

// A Bytes of at most BSTS_TINY_BYTES_MAX_LEN bytes is an immediate, however
// it was made, and every external reads both forms alike.
static void test_bytes_immediate(void) {
  // Include a full 16-byte block and a tail in the conversion loops.
  static const uint8_t source[] = {
    0, 255, 1, 128, 97, 98, 99, 7, 0, 200, 31, 32, 33, 34, 35, 36, 254, 127, 128, 0, 255
  };
  BValue echo_fn = alloc_boxed_pure_fn1(array_echo_i64_fn);

  for (size_t len = 0; len <= sizeof(source); len++) {
    BValue first = bytes_built(0, source, len);
    for (int how = 0; how < BYTES_BUILT_WAYS; how++) {
      BValue bytes = bytes_built(how, source, len);
      assert(
          bsts_is_immediate(bytes) == (len <= BSTS_TINY_BYTES_MAX_LEN),
          "a Bytes is an immediate exactly when it has at most five bytes");
      assert_bytes_equal(bytes, source, (int)len, "each way of building a Bytes gives the same bytes");
      if (len <= BSTS_TINY_BYTES_MAX_LEN) {
        assert(bytes == first, "equal short Bytes are the same word");
      }
      assert_int64_bits(
          bsts_glob_Bosatsu_l_Bytes_l_length__Bytes(bytes), (int64_t)len, "length_Bytes in both forms");
      assert(
          bsts_tag_of(bsts_glob_Bosatsu_l_Bytes_l_cmp__Bytes(bytes, first)) == 1,
          "cmp_Bytes of equal values is EQ");
      BValue ints = bsts_glob_Bosatsu_l_Bytes_l_bytes__to__Int__Array(bytes);
      const BSTS_Array* arr = bsts_array_unbox(ints);
      assert(arr->len == len, "bytes_to_Int_Array preserves the visible length");

      // unsigned, since past seven bytes the shifts drop the high ones
      uint64_t sum = 0;
      uint64_t from_left = 0;
      uint64_t from_right = 0;
      for (size_t i = 0; i < len; i++) {
        assert(arr->data[i] == bsts_integer_from_int(source[i]), "bytes_to_Int_Array widens unsigned bytes");
        sum += source[i];
        from_left = (from_left << 8) + source[i];
        from_right = (from_right << 8) + source[len - 1 - i];
        assert_int64_bits(
            test_bytes_get_or_else(bytes, bsts_int64_from_int64((int64_t)i), echo_fn),
            (int64_t)source[i],
            "get_map_Bytes reads each byte in both forms");
      }
      assert_int64_bits(
          test_bytes_get_or_else(bytes, bsts_int64_from_int64((int64_t)len), echo_fn),
          (int64_t)len,
          "get_map_Bytes past the end calls the default");
      if (len <= 7) {
        // more bytes than that would overflow the Int64 that shows the order
        assert_int64_bits(
            bsts_glob_Bosatsu_l_Bytes_l_foldl__Bytes(
                bytes, bsts_int64_from_int64(0), alloc_boxed_pure_fn2(bytes_shift_in_fn)),
            from_left,
            "foldl_Bytes visits the bytes first to last in both forms");
        assert_int64_bits(
            bsts_glob_Bosatsu_l_Bytes_l_foldr__Bytes(
                bytes, alloc_boxed_pure_fn2(bytes_shift_in_right_fn), bsts_int64_from_int64(0)),
            from_right,
            "foldr_Bytes visits the bytes last to first in both forms");
      }
      assert_int64_bits(
          bsts_glob_Bosatsu_l_Bytes_l_foldl__Bytes(
              bytes, bsts_int64_from_int64(0), alloc_boxed_pure_fn2(bytes_sum_int64_fn)),
          sum,
          "foldl_Bytes sums the bytes in both forms");

      // round trips through List and Array
      assert_bytes_equal(
          bsts_glob_Bosatsu_l_Bytes_l_int__List__to__Bytes(
              test_bytes_to_int_list(bytes)),
          source, (int)len, "a Bytes survives the trip through an Int List");
      assert_bytes_equal(
          bsts_glob_Bosatsu_l_Bytes_l_int__Array__to__Bytes(ints),
          source, (int)len, "a Bytes survives the trip through an Int Array");

      // every prefix, suffix and place of a byte
      for (size_t cut = 0; cut <= len; cut++) {
        BValue prefix = bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
            bytes, bsts_int64_from_int64(0), bsts_int64_from_int64((int64_t)cut));
        BValue suffix = bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
            bytes, bsts_int64_from_int64((int64_t)cut), bsts_int64_from_int64((int64_t)len));
        assert_bytes_equal(prefix, source, (int)cut, "a prefix slice in both forms");
        assert_bytes_equal(suffix, source + cut, (int)(len - cut), "a suffix slice in both forms");
        assert(
            bsts_is_immediate(prefix) == (cut <= BSTS_TINY_BYTES_MAX_LEN),
            "a slice is an immediate exactly when it has at most five bytes");
        assert(
            bsts_bool_value(bsts_glob_Bosatsu_l_Bytes_l_starts__with__Bytes(bytes, prefix)),
            "a Bytes starts with each of its prefixes");
        assert(
            bsts_bool_value(bsts_glob_Bosatsu_l_Bytes_l_ends__with__Bytes(bytes, suffix)),
            "a Bytes ends with each of its suffixes");
        assert_bytes_equal(
            bsts_glob_Bosatsu_l_Bytes_l_concat__all__Bytes(
                bsts_list_cons(prefix, bsts_list_cons(suffix, bsts_list_empty()))),
            source, (int)len, "a prefix and its suffix concatenate to the whole");
        if (cut < len) {
          int cmp = bsts_tag_of(bsts_glob_Bosatsu_l_Bytes_l_cmp__Bytes(prefix, bytes));
          assert(cmp == 0, "a proper prefix compares below the whole");
          // the suffix is found where it starts, or earlier if it repeats
          int64_t at = bsts_int64_to_int64(bsts_option_get(
              bsts_glob_Bosatsu_l_Bytes_l_index__of__Bytes(bytes, suffix, bsts_int64_from_int64(0))));
          assert(at >= 0 && (size_t)at <= cut, "index_of_Bytes finds a suffix");
          assert(
              memcmp(source + at, source + cut, len - cut) == 0,
              "index_of_Bytes points at a match");
        }
      }
    }
  }

  // A short String and its UTF-8 bytes are the same word, and a long one
  // shares its bytes with the Bytes made from it.
  static const char* texts[] = { "", "a", "ab", "h\xC3\xA9", "abcde", "abcdef", "a longer string of text" };
  for (size_t i = 0; i < sizeof(texts) / sizeof(texts[0]); i++) {
    size_t len = strlen(texts[i]);
    BValue str = bsts_string_from_utf8_bytes_copy(len, texts[i]);
    BValue bytes = bsts_glob_Bosatsu_l_Bytes_l_string__to__utf8__Bytes(str);
    assert_bytes_equal(bytes, (const uint8_t*)texts[i], (int)len, "string_to_utf8_Bytes keeps the bytes");
    BValue back = bsts_option_get(bsts_glob_Bosatsu_l_Bytes_l_utf8__Bytes__to__String(bytes));
    assert_string_bytes(back, texts[i], len, "utf8_Bytes_to_String keeps the bytes");
    if (len <= BSTS_TINY_BYTES_MAX_LEN) {
      assert(bytes == str, "a short String and its bytes are the same word");
      assert(back == str, "a short Bytes and its String are the same word");
    } else {
      BSTS_String_View str_view = bsts_string_view_ref(&str);
      BSTS_Bytes bytes_view = bsts_bytes_view(&bytes);
      assert(
          bytes_view.data == (const uint8_t*)str_view.bytes,
          "a long String shares its bytes with its Bytes");
    }
  }

  // Invalid UTF-8 is refused in the immediate form too.
  static const uint8_t bad[] = { 0xC3 };
  assert_option_none(
      bsts_glob_Bosatsu_l_Bytes_l_utf8__Bytes__to__String(bsts_bytes_wrap(bad, 1)),
      "utf8_Bytes_to_String refuses a short invalid value");

  // A BSTS_Bytes written by hand may be short. The externals read it as they
  // read an immediate.
  static const uint8_t two[] = { 4, 5 };
  static const BSTS_Bytes by_hand = { two, 2 };
  BValue by_hand_value = BSTS_VALUE_FROM_PTR(&by_hand);
  assert(!bsts_is_immediate(by_hand_value), "a static BSTS_Bytes is behind a pointer");
  BValue same = bsts_bytes_wrap(two, 2);
  assert(
      bsts_tag_of(bsts_glob_Bosatsu_l_Bytes_l_cmp__Bytes(by_hand_value, same)) == 1,
      "a short BSTS_Bytes equals the immediate with its bytes");
  BValue zero = bsts_int64_from_int64(0);
  BValue miss = bsts_int64_from_int64(-1);
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_get__le16__or__Bytes(by_hand_value, zero, miss),
      UINT64_C(0x0504), "le16 reads a short pointer-backed Bytes");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_get__be16__or__Bytes(by_hand_value, zero, miss),
      UINT64_C(0x0405), "be16 reads a short pointer-backed Bytes");
  assert_bytes_equal(
      bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
          by_hand_value, bsts_int64_from_int64(1), bsts_int64_from_int64(2)),
      two + 1, 1, "a slice of a short BSTS_Bytes");

  // The hex text names the bytes, not the word that holds them.
  static const uint8_t hex_bytes[] = { 0x00, 0xFF, 0x1a };
  BValue hex = bsts_glob_Bosatsu_l_Bytes_l_bytes__to__hex__String(bsts_bytes_wrap(hex_bytes, 3));
  assert_string_bytes(hex, "00ff1a", 6, "bytes_to_hex_String of an immediate");
}

// The two functions a 64-bit read is given: a hit becomes a Some of the
// number, and a miss, which receives the requested index, becomes None.
static BValue bytes_some_fn(BValue bits) {
  return bsts_option_some(bits);
}

static BValue bytes_none_fn(BValue index) {
  (void)index;
  return bsts_option_none();
}

// The 16, 32 and 64 bit readers against a byte-by-byte model, at every index
// around values of every short length, in both forms and on a slice.
static void test_bytes_fixed_width(void) {
  static const uint8_t source[] = {
    0x01, 0x80, 0xFF, 0x00, 0x7F, 0xA5, 0x10, 0xFE, 0x02, 0x81, 0x33, 0xC0, 0x44, 0x9D, 0x00, 0xFF, 0x08
  };
  typedef BValue (*ReaderOr)(BValue, BValue, BValue);
  typedef BValue (*ReaderMap)(BValue, BValue, BValue, BValue);
  static const struct { size_t width; ReaderOr read_or; ReaderMap read_map; int big; const char* name; } readers[] = {
    { 2, bsts_glob_Bosatsu_l_Bytes_l_get__le16__or__Bytes, NULL, 0, "get_le16_or_Bytes" },
    { 2, bsts_glob_Bosatsu_l_Bytes_l_get__be16__or__Bytes, NULL, 1, "get_be16_or_Bytes" },
    { 4, bsts_glob_Bosatsu_l_Bytes_l_get__le32__or__Bytes, NULL, 0, "get_le32_or_Bytes" },
    { 4, bsts_glob_Bosatsu_l_Bytes_l_get__be32__or__Bytes, NULL, 1, "get_be32_or_Bytes" },
    { 8, NULL, bsts_glob_Bosatsu_l_Bytes_l_get__le64__map__Bytes, 0, "get_le64_map_Bytes" },
    { 8, NULL, bsts_glob_Bosatsu_l_Bytes_l_get__be64__map__Bytes, 1, "get_be64_map_Bytes" },
  };
  BValue some_fn = alloc_boxed_pure_fn1(bytes_some_fn);
  BValue none_fn = alloc_boxed_pure_fn1(bytes_none_fn);
  BValue echo_fn = alloc_boxed_pure_fn1(array_echo_i64_fn);
  // Outside both unsigned ranges.
  const uint64_t miss = UINT64_MAX;
  static const int64_t far[] = { INT64_MIN, INT64_MIN + 1, INT64_MAX, INT64_MAX - 3, INT64_MAX - 7, (INT64_C(1) << 32), (INT64_C(1) << 32) + 1 };
  const int64_t near_count = 9;
  const size_t far_count = sizeof(far) / sizeof(far[0]);

  for (size_t len = 0; len <= sizeof(source); len++) {
    for (int how = 0; how < BYTES_BUILT_WAYS; how += BYTES_BUILT_WAYS - 1) {
      // how is 0, a wrapped buffer, then the slice out of a longer one
      BValue bytes = bytes_built(how, source, len);
      for (size_t r = 0; r < sizeof(readers) / sizeof(readers[0]); r++) {
        size_t width = readers[r].width;
        // every index from near_count below zero to near_count past the
        // end, then the far ones
        size_t near_total = (size_t)(2 * near_count) + len + 1;
        for (size_t c = 0; c < near_total + far_count; c++) {
          int64_t idx = c < near_total ? (int64_t)c - near_count : far[c - near_total];
          _Bool hit = idx >= 0 && (uint64_t)idx <= (uint64_t)len && (size_t)idx + width <= len;
          uint64_t expected = 0;
          if (hit) {
            for (size_t k = 0; k < width; k++) {
              // most significant byte first
              size_t at = readers[r].big ? k : width - 1 - k;
              expected = (expected << 8) | source[(size_t)idx + at];
            }
          }
          BValue index = bsts_int64_from_int64(idx);
          if (readers[r].read_or != NULL) {
            assert_int64_bits(
                readers[r].read_or(bytes, index, bsts_int64_from_bits(miss)),
                hit ? expected : miss, readers[r].name);
            // a miss is whatever default it is given
            assert_int64_bits(
                readers[r].read_or(bytes, index, bsts_int64_from_int64(idx)),
                hit ? expected : (uint64_t)idx, readers[r].name);
          } else {
            BValue words = bsts_glob_Bosatsu_l_Bytes_l_get64__array__Bytes(
                bytes, index, bsts_int64_from_int64(INT64_MAX), bsts_bool(readers[r].big));
            const BSTS_Array* arr = bsts_array_unbox(words);
            assert(arr->len == (hit ? (len - (size_t)idx) / width : 0), "complete words only");
            if (hit) {
              assert_int64_bits(arr->data[0], expected, "array starts at the byte index");
            }
            BValue read = readers[r].read_map(bytes, index, none_fn, some_fn);
            assert(bsts_option_is_some(read) == hit, readers[r].name);
            if (hit) {
              assert_int64_bits(bsts_option_get(read), expected, readers[r].name);
            } else {
              assert(readers[r].read_map(bytes, index, echo_fn, some_fn) == index, readers[r].name);
            }
          }
        }
      }
    }
  }

  // Eight bytes of 255 are the Int64 -1, and eight bytes with only the low
  // bit set are 1, the word of None: both are read as a Some, and a miss
  // beside them is not.
  static const uint8_t all_ones[] = { 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF };
  static const uint8_t le_one[] = { 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00 };
  BValue zero = bsts_int64_from_int64(0);
  BValue one = bsts_int64_from_int64(1);
  BValue ones_read = bsts_glob_Bosatsu_l_Bytes_l_get__be64__map__Bytes(
      bsts_bytes_wrap(all_ones, 8), zero, none_fn, some_fn);
  assert(bsts_option_is_some(ones_read), "a 64-bit read of all ones is a hit");
  assert_int64_bits(bsts_option_get(ones_read), UINT64_C(0xFFFFFFFFFFFFFFFF), "a 64-bit read of all ones is -1");
  BValue one_read = bsts_glob_Bosatsu_l_Bytes_l_get__le64__map__Bytes(
      bsts_bytes_wrap(le_one, 8), zero, none_fn, some_fn);
  assert(bsts_option_is_some(one_read), "a 64-bit read of 1 is a hit");
  assert(one_read != bsts_option_none(), "a 64-bit read of 1 is not None");
  assert_int64_bits(bsts_option_get(one_read), UINT64_C(1), "a 64-bit read of 1 is 1");
  assert(
      !bsts_option_is_some(bsts_glob_Bosatsu_l_Bytes_l_get__le64__map__Bytes(
          bsts_bytes_wrap(le_one, 8), one, none_fn, some_fn)),
      "a 64-bit read with seven bytes left is a miss");
}

static void test_bytes_int64(void) {
  BValue echo_fn = alloc_boxed_pure_fn1(array_echo_i64_fn);
  BValue build_fn = alloc_boxed_pure_fn1(bytes_index_plus_250_fn);
  BValue empty = bsts_glob_Bosatsu_l_Bytes_l_empty__Bytes();

  BValue bytes =
      bsts_glob_Bosatsu_l_Bytes_l_tabulate__Bytes(bsts_int64_from_int64(9), build_fn);
  const uint8_t all[] = { 250, 251, 252, 253, 254, 255, 0, 1, 2 };
  assert_bytes_equal(bytes, all, 9, "tabulate_Bytes keeps the low eight bits");
  assert(
      bytes_len(
          bsts_glob_Bosatsu_l_Bytes_l_tabulate__Bytes(bsts_int64_from_int64(0), build_fn)) == 0,
      "tabulate_Bytes of zero is empty");
  assert(
      bytes_len(
          bsts_glob_Bosatsu_l_Bytes_l_tabulate__Bytes(bsts_int64_from_int64(INT64_MIN), build_fn)) == 0,
      "tabulate_Bytes of a negative count is empty");

  assert_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_length__Bytes(bytes), UINT64_C(9), "length_Bytes returns Int64");
  assert_int64_bits(
      test_bytes_get_or_else(bytes, bsts_int64_from_int64(5), echo_fn),
      UINT64_C(255), "get_map_Bytes reads an unsigned byte");
  assert_int64_bits(
      test_bytes_get_or_else(bytes, bsts_int64_from_int64(9), echo_fn),
      UINT64_C(9), "get_map_Bytes passes a high index to the fallback");
  assert_int64_bits(
      test_bytes_get_or_else(bytes, bsts_int64_from_int64(-1), echo_fn),
      UINT64_C(0xffffffffffffffff), "get_map_Bytes passes a negative index to the fallback");
  // An index whose low 32 bits are in range is still out of range.
  assert_int64_bits(
      test_bytes_get_or_else(
          bytes, bsts_int64_from_int64((INT64_C(1) << 32) + 1), echo_fn),
      UINT64_C(0x0000000100000001), "get_map_Bytes does not narrow the index");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_get__map__Bytes(
          bytes, bsts_int64_from_int64(0), echo_fn, alloc_boxed_pure_fn1(bytes_index_plus_250_fn)),
      UINT64_C(500), "get_map_Bytes maps a hit");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_get__map__Bytes(
          bytes, bsts_int64_from_int64(INT64_MIN), echo_fn, build_fn),
      UINT64_C(0x8000000000000000), "get_map_Bytes passes a miss to the fallback");

  const uint8_t head[] = { 250, 251, 252, 253 };
  const uint8_t tail[] = { 0, 1, 2 };
  BValue tail_view =
      bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
          bytes, bsts_int64_from_int64(6), bsts_int64_from_int64(INT64_MAX));
  assert_bytes_equal(
      bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
          bytes, bsts_int64_from_int64(INT64_MIN), bsts_int64_from_int64(4)),
      head, 4, "slice_Bytes clamps a negative start");
  assert_bytes_equal(tail_view, tail, 3, "slice_Bytes clamps a large end");
  assert(
      bytes_len(
          bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
              bytes, bsts_int64_from_int64(4), bsts_int64_from_int64(4))) == 0,
      "slice_Bytes of an empty range is empty");
  assert(
      bytes_len(
          bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
              bytes, bsts_int64_from_int64(5), bsts_int64_from_int64(2))) == 0,
      "slice_Bytes with the start after the end is empty");
  assert(
      bytes_len(
          bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
              bytes, bsts_int64_from_int64(0), bsts_int64_from_int64(-1))) == 0,
      "slice_Bytes with a negative end is empty");
  assert_int64_bits(
      test_bytes_get_or_else(tail_view, bsts_int64_from_int64(2), echo_fn),
      UINT64_C(2), "get_map_Bytes indexes within a slice");
  assert_int64_bits(
      test_bytes_get_or_else(tail_view, bsts_int64_from_int64(3), echo_fn),
      UINT64_C(3), "get_map_Bytes misses past the end of a slice");

  // ((0 * 3 + 0) * 3 + 1) * 3 + 2
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_foldl__Bytes(
          tail_view, bsts_int64_from_int64(0), alloc_boxed_pure_fn2(bytes_fold_times_3_plus_fn)),
      UINT64_C(5), "foldl_Bytes passes Int64 bytes left to right");
  // ((0 * 3 + 2) * 3 + 1) * 3 + 0
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_foldr__Bytes(
          tail_view, alloc_boxed_pure_fn2(bytes_foldr_times_3_plus_fn), bsts_int64_from_int64(0)),
      UINT64_C(21), "foldr_Bytes passes Int64 bytes right to left");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_foldr__Bytes(
          empty, alloc_boxed_pure_fn2(bytes_foldr_times_3_plus_fn), bsts_int64_from_int64(7)),
      UINT64_C(7), "foldr_Bytes of an empty value is the initial value");

  BValue needle =
      bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
          bytes, bsts_int64_from_int64(6), bsts_int64_from_int64(8));
  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_index__of__Bytes(bytes, needle, bsts_int64_from_int64(INT64_MIN)),
      UINT64_C(6), "index_of_Bytes clamps a negative start");
  assert_option_none(
      bsts_glob_Bosatsu_l_Bytes_l_index__of__Bytes(bytes, needle, bsts_int64_from_int64(7)),
      "index_of_Bytes misses after the match");
  assert_option_none(
      bsts_glob_Bosatsu_l_Bytes_l_index__of__Bytes(bytes, needle, bsts_int64_from_int64(INT64_MAX)),
      "index_of_Bytes with a large start misses");
  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_index__of__Bytes(bytes, empty, bsts_int64_from_int64(INT64_MAX)),
      UINT64_C(9), "index_of_Bytes of an empty needle clamps to the length");
  assert_option_int64_bits(
      bsts_glob_Bosatsu_l_Bytes_l_index__of__Bytes(tail_view, needle, bsts_int64_from_int64(0)),
      UINT64_C(0), "index_of_Bytes result is relative to the slice");

  const char text[] = "A\xc3\xa9";
  BValue utf8 = bsts_bytes_wrap((const uint8_t*)text, 3);
  assert(
      get_variant_tagless(
          bsts_glob_Bosatsu_l_Bytes_l_get__utf8__Char__Bytes(utf8, bsts_int64_from_int64(1)), 1),
      "get_utf8_Char_Bytes decodes at an Int64 index");
  assert_option_none(
      bsts_glob_Bosatsu_l_Bytes_l_get__utf8__Char__Bytes(utf8, bsts_int64_from_int64(2)),
      "get_utf8_Char_Bytes rejects a continuation byte");
  assert_option_none(
      bsts_glob_Bosatsu_l_Bytes_l_get__utf8__Char__Bytes(utf8, bsts_int64_from_int64((INT64_C(1) << 32) + 1)),
      "get_utf8_Char_Bytes does not narrow the index");

  assert(
      bsts_tag_of(bsts_glob_Bosatsu_l_Bytes_l_cmp__Bytes(bytes, tail_view)) == 2,
      "cmp_Bytes compares unsigned bytes");
  assert(
      bsts_tag_of(
          bsts_glob_Bosatsu_l_Bytes_l_cmp__Bytes(
              bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(
                  bytes, bsts_int64_from_int64(6), bsts_int64_from_int64(8)),
              tail_view)) == 0,
      "cmp_Bytes sorts a proper prefix first");
}

void test_array_int64(void) {
  BValue tabulate_fn = alloc_boxed_pure_fn1(array_identity_i64_fn);
  BValue default_fn = alloc_boxed_pure_fn1(array_echo_i64_fn);
  BValue fold_index_fn = alloc_boxed_pure_fn3(array_fold_index_sum_fn);
  BValue map_index_fn = alloc_boxed_pure_fn2(array_map_index_sum_fn);
  BValue zip_add_fn = alloc_boxed_pure_fn2(array_zip_add_fn);
  BValue zip_accum_add_fn = alloc_boxed_pure_fn3(array_zip_accum_add_fn);
  BValue float_mul_fn = alloc_boxed_pure_fn2(array_float_mul_fn);

  BValue tabulated =
      bsts_glob_Bosatsu_l_Array_l_tabulate__Array(
          bsts_int64_from_int64(3),
          tabulate_fn);
  uint64_t tabulated_bits[] = { 0, 1, 2 };
  assert_int64_array_bits(
      tabulated,
      tabulated_bits,
      3,
      "tabulate_Array uses visible Int64 indices");
  assert_int64_bits(
      bsts_glob_Bosatsu_l_Array_l_length__Array(tabulated),
      3,
      "length_Array returns Int64");

  BValue tabulated_empty =
      bsts_glob_Bosatsu_l_Array_l_tabulate__Array(
          bsts_int64_from_int64(-1),
          tabulate_fn);
  assert(test_array_unbox(tabulated_empty)->len == 0, "tabulate_Array rejects negative sizes");

  const BValue ints[] = {
    bsts_integer_from_int(0),
    bsts_integer_from_int(1),
    bsts_integer_from_int(2),
    bsts_integer_from_int(3),
    bsts_integer_from_int(4),
  };
  BValue base_ints = test_array_from_values(5, ints);
  BValue sliced =
      bsts_glob_Bosatsu_l_Array_l_slice__Array(
          base_ints,
          bsts_int64_from_int64(2),
          bsts_int64_from_int64(5));

  assert_int_string(
      test_array_get_or_else(
          sliced,
          bsts_int64_from_int64(0),
          default_fn),
      "2",
      "get_map_Array uses slice-relative visible indices");
  assert_int64_bits(
      test_array_get_or_else(
          sliced,
          bsts_int64_from_int64(9),
          default_fn),
      9,
      "get_map_Array forwards the original miss index");

  assert_int_string(
      bsts_glob_Bosatsu_l_Array_l_foldl__with__index__Array(
          sliced,
          bsts_integer_from_int(0),
          fold_index_fn),
      "12",
      "foldl_with_index_Array uses visible slice indices");

  BValue mapped =
      bsts_glob_Bosatsu_l_Array_l_map__with__index__Array(
          sliced,
          map_index_fn);
  const int mapped_expected[] = { 2, 4, 6 };
  assert_int_array_equals(mapped, mapped_expected, 3, "map_with_index_Array uses visible indices");

  const BValue right_ints[] = {
    bsts_integer_from_int(10),
    bsts_integer_from_int(11),
    bsts_integer_from_int(12),
  };
  BValue right_prefix = test_array_from_values(3, right_ints);
  BValue zipped =
      bsts_glob_Bosatsu_l_Array_l_zip__map__Array(
          base_ints,
          right_prefix,
          zip_add_fn);
  const int zipped_expected[] = { 10, 12, 14 };
  assert_int_array_equals(zipped, zipped_expected, 3, "zip_map_Array truncates to the shorter input");

  assert_int_string(
      bsts_glob_Bosatsu_l_Array_l_zip__foldl__Array(
          base_ints,
          right_prefix,
          bsts_integer_from_int(0),
          zip_accum_add_fn),
      "36",
      "zip_foldl_Array truncates to the shorter input");
  assert_int_string(
      bsts_glob_Bosatsu_l_Array_l_zip__foldl__Array(
          test_array_from_values(0, NULL),
          base_ints,
          bsts_integer_from_int(99),
          zip_accum_add_fn),
      "99",
      "zip_foldl_Array keeps the initial accumulator on empty prefixes");

  const BValue neg_zero_items[] = { bsts_float64_from_double(-0.0) };
  BValue neg_zero_array = test_array_from_values(1, neg_zero_items);
  assert_u64_equals(
      bsts_float64_to_bits(
          test_array_sumf(neg_zero_array)),
      UINT64_C(0x8000000000000000),
      "zip_sumf_Array preserves negative zero");
  assert(
      bsts_float64_to_double(
          test_array_sumf(test_array_from_values(0, NULL))) == 0.0,
      "zip_sumf_Array returns 0.0 on empty arrays");

  const BValue left_float_items[] = { bsts_float64_from_double(INFINITY) };
  const BValue right_float_items[] = {
    bsts_float64_from_double(1.0),
    bsts_float64_from_double(NAN),
  };
  BValue left_float_array = test_array_from_values(1, left_float_items);
  BValue right_float_array = test_array_from_values(2, right_float_items);

  assert(
      isinf(bsts_float64_to_double(
          bsts_glob_Bosatsu_l_Array_l_zip__sumf__Array(
              left_float_array,
              right_float_array,
              float_mul_fn))),
      "zip_sumf_Array truncates before reading past the shorter input");
}

void test_prog_assoc(void) {
#if !defined(_WIN32)
  assert_child_aborts(call_alloc_closure_zero, "zero-capture closures must use alloc_boxed_pure_fn");
  assert_child_aborts(call_alloc_closure_too_large, "closure allocation must check the slot count");
#endif

  // The tree stays as written, so every runner pushes the same frames.
  BValue pure_fn = alloc_boxed_pure_fn1(prog_assoc_pure_fn);
  BValue raise_fn = alloc_boxed_pure_fn1(prog_assoc_raise_fn);

  BValue flat_base = bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(1));
  BValue flat_inner = bsts_glob_Bosatsu_l_Prog_l_flat__map(flat_base, pure_fn);
  BValue flat_outer = bsts_glob_Bosatsu_l_Prog_l_flat__map(flat_inner, pure_fn);
  assert(get_variant(flat_outer) == 2, "flat_map builds a flat_map node");
  assert(get_enum_index(flat_outer, 0) == flat_inner, "flat_map keeps a nested program as written");
  assert(get_enum_index(flat_outer, 1) == pure_fn, "flat_map keeps its continuation");

  BValue recover_base = bsts_glob_Bosatsu_l_Prog_l_raise__error(
      bsts_string_from_utf8_bytes_static(4, "boom"));
  BValue recover_inner = bsts_glob_Bosatsu_l_Prog_l_recover(recover_base, raise_fn);
  BValue recover_outer = bsts_glob_Bosatsu_l_Prog_l_recover(recover_inner, raise_fn);
  assert(get_variant(recover_outer) == 3, "recover builds a recover node");
  assert(get_enum_index(recover_outer, 0) == recover_inner, "recover keeps a nested program as written");
  assert(get_enum_index(recover_outer, 1) == raise_fn, "recover keeps its handler");
}

static void assert_prog_success_int(BSTS_Prog_Test_Result result, const char* expected, const char* message) {
  if (result.is_error) {
    printf("%s\nexpected successful Prog result\n", message);
    exit(1);
  }
  assert_int_string(result.value, expected, message);
}

static void assert_prog_error_string(BSTS_Prog_Test_Result result, const char* expected, const char* message) {
  if (!result.is_error) {
    printf("%s\nexpected Prog error result\n", message);
    exit(1);
  }
  assert_string_equals(result.value, expected, message);
}

static void assert_prog_error_variant(BSTS_Prog_Test_Result result, unsigned char expected, const char* message) {
  if (!result.is_error) {
    printf("%s\nexpected Prog error result\n", message);
    exit(1);
  }
  if (get_variant(result.value) != expected) {
    printf("%s\nexpected Prog error variant: %u\ngot: %u\n", message, expected, get_variant(result.value));
    exit(1);
  }
}

static BValue assert_prog_success(BSTS_Prog_Test_Result result, const char* message) {
  if (result.is_error) {
    printf("%s\nexpected successful Prog result\n", message);
    exit(1);
  }
  return result.value;
}

static void assert_prog_success_option_string(BSTS_Prog_Test_Result result, const char* expected, const char* message) {
  BValue opt = assert_prog_success(result, message);
  if (!bsts_option_is_some(opt)) {
    printf("%s\nexpected: Some(%s)\n", message, expected);
    exit(1);
  }
  assert_string_equals(bsts_option_get(opt), expected, message);
}

static void assert_prog_success_option_none(BSTS_Prog_Test_Result result, const char* message) {
  BValue opt = assert_prog_success(result, message);
  if (bsts_option_is_some(opt)) {
    printf("%s\nexpected: None\n", message);
    exit(1);
  }
}

static void assert_uv_ok(int result, const char* message) {
  if (result != 0) {
    printf("%s: %s\n", message, uv_strerror(result));
    exit(1);
  }
}

#if !defined(_WIN32)
static uv_timer_t io_cancel_timer;
static int io_cancel_read_fd = -1;
static int io_cancel_attempts;
static int io_cancel_input_fd;

static void io_cancel_tick(uv_timer_t *timer) {
  assert(++io_cancel_attempts < 5000, "native wait must become withdrawable");
  if (io_cancel_read_fd >= 0) {
    int pending = -1;
    assert(ioctl(io_cancel_read_fd, FIONREAD, &pending) == 0, "inspect unread fixture bytes");
    if (pending != 0)
      return;
  }
  if (bsts_Bosatsu_Prog_cancel_root_wait(timer->loop))
    uv_close((uv_handle_t *)timer, NULL);
}

static int io_cancel_start(BSTS_Prog_Suspended *suspended) {
  assert(uv_timer_init(bsts_Bosatsu_Prog_suspended_loop(suspended), &io_cancel_timer) == 0,
      "initialize native wait test timer");
  io_cancel_attempts = 0;
  assert(uv_timer_start(&io_cancel_timer, io_cancel_tick, 0, 1) == 0,
      "start native wait test timer");
  bsts_Bosatsu_Prog_suspended_success(suspended, bsts_unit_value());
  return 0;
}

static BValue io_cancel_effect(BValue arg) {
  return bsts_Bosatsu_Prog_suspend(arg, io_cancel_start);
}

static BValue io_core_run_target(BValue *slots, BValue arg) {
  (void)arg;
  return slots[0];
}

static BValue io_cancel_next(BValue target) {
  BValue slots[] = {target};
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      alloc_enum2(5, bsts_unit_value(), alloc_boxed_pure_fn1(io_cancel_effect)),
      alloc_closure1(1, slots, io_core_run_target));
}

static BValue io_cancel_full_stdout(BValue arg) {
  (void)arg;
  return io_cancel_next(bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout(), bsts_string_from_utf8_bytes_static(1, "x")));
}

static uv_check_t io_cancel_after_poll;
static uv_timer_t io_cancel_progress_deadline;
static int io_cancel_progress_read_fd;
static int io_cancel_progress_prefix;

static void io_cancel_progress_timeout(uv_timer_t *timer) {
  (void)timer;
  fputs("write resumed its unsent suffix after cancellation\n", stderr);
  exit(1);
}

static void io_cancel_progress_check(uv_check_t *check) {
  int available = 0;
  assert(ioctl(io_cancel_progress_read_fd, FIONREAD, &available) == 0, "inspect accepted write prefix");
  if (available > 0) {
    io_cancel_progress_prefix = available;
    assert(bsts_Bosatsu_Prog_cancel_root_wait(check->loop), "withdraw between progress and watcher close");
    uv_close((uv_handle_t *)check, NULL);
  }
}

static int io_cancel_progress_start(BSTS_Prog_Suspended *suspended) {
  uv_loop_t *loop = bsts_Bosatsu_Prog_suspended_loop(suspended);
  assert(uv_timer_init(loop, &io_cancel_progress_deadline) == 0, "initialize progress test deadline");
  assert(uv_timer_start(&io_cancel_progress_deadline, io_cancel_progress_timeout, 5000, 0) == 0,
      "start progress test deadline");
  assert(uv_check_init(loop, &io_cancel_after_poll) == 0 &&
      uv_check_start(&io_cancel_after_poll, io_cancel_progress_check) == 0, "watch after poll and before close");
  bsts_Bosatsu_Prog_suspended_success(suspended, bsts_unit_value());
  return 0;
}

static BValue io_cancel_progress_effect(BValue arg) {
  return bsts_Bosatsu_Prog_suspend(arg, io_cancel_progress_start);
}

static BValue io_cancel_progress_recover(BValue err) {
  assert(get_variant(err) == 15, "a partially completed write should report Interrupted");
  uv_close((uv_handle_t *)&io_cancel_progress_deadline, NULL);
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue io_cancel_partial_stdout(BValue arg) {
  (void)arg;
  char payload[128 * 1024];
  memset(payload, 'w', sizeof(payload));
  BValue target = bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout(), bsts_string_from_utf8_bytes_copy(sizeof(payload), payload));
  BValue slots[] = {target};
  return bsts_glob_Bosatsu_l_Prog_l_recover(bsts_glob_Bosatsu_l_Prog_l_flat__map(
      alloc_enum2(5, bsts_unit_value(), alloc_boxed_pure_fn1(io_cancel_progress_effect)),
      alloc_closure1(1, slots, io_core_run_target)),
      alloc_boxed_pure_fn1(io_cancel_progress_recover));
}

static BValue io_cancel_resume_utf8(BValue *slots, BValue err) {
  assert(get_variant(err) == 15, "a withdrawn stream read should report Interrupted");
  assert(write(io_cancel_input_fd, "\202\254", 2) == 2, "supply the rest of the UTF-8 scalar");
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(slots[0], bsts_integer_from_int(2));
}

static BValue io_cancel_partial_utf8(BValue arg) {
  (void)arg;
  BValue h = bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin();
  BValue slots[] = {h};
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      io_cancel_next(bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(h, bsts_integer_from_int(2))),
      alloc_closure1(1, slots, io_cancel_resume_utf8));
}

static BValue io_cancel_wait_killed(BValue *slots, BValue stopped) {
  assert(bsts_tag_of(stopped) == 0, "cancellation must leave the child alive for an explicit kill");
  return bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]);
}

static BValue io_cancel_wait_recover(BValue *slots, BValue err) {
  assert(get_variant(err) == 15, "withdrawing a timed wait should report Interrupted");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_kill(slots[0]),
      alloc_closure1(1, slots, io_cancel_wait_killed));
}

static BValue io_cancel_wait_child(BValue result) {
  BValue process = get_struct_index(result, 0);
  BValue slots[] = {process};
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      io_cancel_next(bsts_glob_Bosatsu_l_IO_l_Process_l_wait__timeout(process, bsts_integer_from_int64(10000000000LL))),
      alloc_closure1(1, slots, io_cancel_wait_recover));
}

static BValue io_cancel_wait_test(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(bsts_string_from_utf8_bytes_static(10, "/bin/sleep"),
          bsts_list_cons(bsts_string_from_utf8_bytes_static(2, "30"), bsts_list_empty()),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(io_cancel_wait_child));
}

static BValue io_borrow_after_exit(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Handle_l_close(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout());
}

static BValue io_borrow_wait(BValue *slots, BValue stopped) {
  assert(bsts_tag_of(stopped) == 0, "borrow test should stop a live child");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Process_l_wait(slots[0]),
      alloc_boxed_pure_fn1(io_borrow_after_exit));
}

static BValue io_borrow_close_failed(BValue *slots, BValue err) {
  assert(get_variant(err) == 16, "a close through a standard-stream alias should report WouldBlock");
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(bsts_glob_Bosatsu_l_IO_l_Process_l_kill(slots[0]),
      alloc_closure1(1, slots, io_borrow_wait));
}

static BValue io_borrow_test_child(BValue result) {
  BValue slots[] = {get_struct_index(result, 0)};
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout()),
      alloc_closure1(1, slots, io_borrow_close_failed));
}

static BValue io_borrow_test(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(bsts_string_from_utf8_bytes_static(10, "/bin/sleep"),
          bsts_list_cons(bsts_string_from_utf8_bytes_static(2, "30"), bsts_list_empty()),
          alloc_struct3(alloc_enum0(2), io_core_stdio_use_handle(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout()),
              alloc_enum0(2))),
      alloc_boxed_pure_fn1(io_borrow_test_child));
}

static BValue io_borrow_failed_spawn_recover(BValue error) {
  assert(get_variant(error) == 0, "missing borrowed-handle child should fail to launch");
  return io_borrow_after_exit(bsts_unit_value());
}

static BValue io_borrow_failed_spawn_test(BValue arg) {
  (void)arg;
  const char *missing = "/dev/bosatsu-missing-executable";
  return bsts_glob_Bosatsu_l_Prog_l_recover(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(strlen(missing), missing), bsts_list_empty(),
          alloc_struct3(alloc_enum0(2), io_core_stdio_use_handle(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout()),
              alloc_enum0(2))),
      alloc_boxed_pure_fn1(io_borrow_failed_spawn_recover));
}

static void test_io_native_wait_withdrawal(void) {
  int fds[2];
  assert(pipe(fds) == 0, "create full stream fixture");
  int flags = fcntl(fds[1], F_GETFL);
  assert(flags >= 0 && fcntl(fds[1], F_SETFL, flags | O_NONBLOCK) == 0, "set fixture nonblocking");
  char fill[4096] = {0};
  while (write(fds[1], fill, sizeof(fill)) > 0) {
  }
  while (write(fds[1], fill, 1) > 0) {
  }
  assert(errno == EAGAIN || errno == EWOULDBLOCK, "fixture pipe should be full");
  assert(fcntl(fds[1], F_SETFL, flags) == 0, "restore fixture flags");
  fflush(stdout);
  int previous = dup(STDOUT_FILENO);
  assert(previous >= 0 && dup2(fds[1], STDOUT_FILENO) == STDOUT_FILENO, "redirect test stdout");
  BSTS_Prog_Test_Result write_result = bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_cancel_full_stdout));
  assert(dup2(previous, STDOUT_FILENO) == STDOUT_FILENO, "restore test stdout");
  close(previous);
  int final_flags = fcntl(fds[1], F_GETFL);
  assert(final_flags >= 0 && (final_flags & O_NONBLOCK) == (flags & O_NONBLOCK),
      "stdout aliases must retain their blocking mode");
  close(fds[0]);
  close(fds[1]);
  assert_prog_error_variant(write_result, 15, "a full pipe write can be withdrawn without a reader");

  assert(pipe(fds) == 0, "create partially accepted write fixture");
  io_cancel_progress_read_fd = fds[0];
  previous = dup(STDOUT_FILENO);
  assert(previous >= 0 && dup2(fds[1], STDOUT_FILENO) == STDOUT_FILENO, "redirect partial write stdout");
  BSTS_Prog_Test_Result partial = bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_cancel_partial_stdout));
  assert(dup2(previous, STDOUT_FILENO) == STDOUT_FILENO, "restore partial write stdout");
  close(previous);
  int available;
  assert(ioctl(fds[0], FIONREAD, &available) == 0 && available == io_cancel_progress_prefix,
      "withdrawal must keep exactly the accepted prefix");
  close(fds[0]);
  close(fds[1]);
  (void)assert_prog_success(partial, "withdraw a write after progress and before the close callback");

  assert(pipe(fds) == 0 && write(fds[1], "\342", 1) == 1, "create a split UTF-8 stream fixture");
  io_cancel_read_fd = fds[0];
  io_cancel_input_fd = fds[1];
  previous = dup(STDIN_FILENO);
  assert(previous >= 0 && dup2(fds[0], STDIN_FILENO) == STDIN_FILENO, "redirect test stdin");
  BSTS_Prog_Test_Result read_result = bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_cancel_partial_utf8));
  assert(dup2(previous, STDIN_FILENO) == STDIN_FILENO, "restore test stdin");
  close(previous);
  close(fds[0]);
  close(fds[1]);
  io_cancel_read_fd = -1;
  BValue text = assert_prog_success(read_result, "read can resume after cancellation");
  assert(bsts_option_is_some(text), "read should return buffered UTF-8");
  assert_string_equals(bsts_option_get(text), "\342\202\254", "withdrawal must preserve the UTF-8 prefix");

  assert_prog_success_int(bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_cancel_wait_test)),
      "137", "canceling a timed wait must leave the child available for a later wait");
  (void)assert_prog_success(bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_borrow_test)),
      "a borrowed handle can be closed after child exit");
  (void)assert_prog_success(bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_borrow_failed_spawn_test)),
      "failed spawn must release its borrowed handle");
}
#endif

static BSTS_Prog_Test_Result prog_runner_run_target(BValue prog);

static void test_file_mtime(void) {
  struct stat before, after, link;
  assert(stat(io_core_dir_stat_file_path, &before) == 0, "read original access time");
  BValue open = bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
      io_core_path_value(io_core_dir_stat_file_path), alloc_enum0(0));
  BValue time = bsts_integer_from_int(-1250000000);
  BValue info = assert_prog_success(prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_flat__map(open, alloc_closure1(1, &time, set_and_stat_mtime))),
      "set and read back a pre-epoch mtime");
  assert(bsts_integer_cmp(get_struct_index(info, 2), time) == 0, "negative fractional timestamp");
  BValue huge = bsts_integer_shift_left(bsts_integer_from_int(1), bsts_integer_from_int(120));
  assert_prog_error_variant(prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_flat__map(open, alloc_closure1(1, &huge, set_and_stat_mtime))),
      12, "unrepresentable seconds give InvalidArgument");
  BValue dir = bsts_glob_Bosatsu_l_IO_l_File_l_native__open__dir(io_core_path_value(io_core_dir_root_path));
  (void)assert_prog_success(prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_flat__map(dir, alloc_boxed_pure_fn1(set_link_mtime))),
      "set the symlink's own time");
  assert(lstat(io_core_dir_stat_symlink_path, &link) == 0 && link.st_mtime == 2, "link mtime changed");
  assert(stat(io_core_dir_stat_file_path, &after) == 0 && after.st_mtime == -2, "target mtime unchanged");
  assert(after.st_atime == before.st_atime, "set_mtime preserves access time");
}

void test_io_core_libuv_effects(void) {
  BValue wall_test = alloc_boxed_pure_fn1(io_core_now_wall_test_fn);
  BValue wall = assert_prog_success(
      bsts_Bosatsu_Prog_run_test(wall_test),
      "IO/Core now_wall runs through C Prog runner");
  assert(
      bsts_integer_cmp(wall, bsts_integer_from_int(0)) > 0,
      "IO/Core now_wall should return positive epoch nanoseconds");

  BValue mono_test = alloc_boxed_pure_fn1(io_core_now_mono_test_fn);
  BValue mono = assert_prog_success(
      bsts_Bosatsu_Prog_run_test(mono_test),
      "IO/Core now_mono runs through C Prog runner");
  assert(
      bsts_integer_cmp(mono, bsts_integer_from_int(0)) >= 0,
      "IO/Core now_mono should return non-negative nanoseconds");

  assert_uv_ok(
      uv_os_setenv("BOSATSU_C_RUNTIME_TEST_ENV", "bosatsu-libuv-env"),
      "uv_os_setenv present env failed");
  assert_prog_success_option_string(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_get_env_present_test_fn)),
      "bosatsu-libuv-env",
      "IO/Core get_env should read a present environment value");

  assert_uv_ok(
      uv_os_setenv("BOSATSU_C_RUNTIME_TEST_ENV_EMPTY", ""),
      "uv_os_setenv empty env failed");
  assert_prog_success_option_string(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_get_env_empty_test_fn)),
      "",
      "IO/Core get_env should preserve present empty environment values");

  char long_env_value[301];
  for (size_t idx = 0; idx < sizeof(long_env_value) - 1U; idx++) {
    long_env_value[idx] = (char)('a' + (idx % 26U));
  }
  long_env_value[sizeof(long_env_value) - 1U] = '\0';

  assert_uv_ok(
      uv_os_setenv("BOSATSU_C_RUNTIME_TEST_ENV_LONG", long_env_value),
      "uv_os_setenv long env failed");
  assert_prog_success_option_string(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_get_env_long_test_fn)),
      long_env_value,
      "IO/Core get_env should read environment values that do not fit the stack buffer");

  (void)uv_os_unsetenv("BOSATSU_C_RUNTIME_TEST_ENV_ABSENT");
  assert_prog_success_option_none(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_get_env_absent_test_fn)),
      "IO/Core get_env should return None for an absent environment value");

  (void)uv_os_unsetenv("BOSATSU_C_RUNTIME_TEST_ENV");
  (void)uv_os_unsetenv("BOSATSU_C_RUNTIME_TEST_ENV_EMPTY");
  (void)uv_os_unsetenv("BOSATSU_C_RUNTIME_TEST_ENV_LONG");

  const ENUM_TAG pure_tag = get_variant(bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value()));
  assert(
      get_variant(bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(bsts_integer_from_int(0))) == pure_tag,
      "IO/Time zero sleep should be pure at construction");
  assert(
      get_variant(bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(bsts_integer_from_int(-1))) == pure_tag,
      "IO/Time negative sleep should be pure at construction");

  int sleep_calls_before_zero = io_core_sleep_continuations;
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_sleep_zero_test_fn)),
      "17",
      "IO/Core zero sleep should resume and run flat_map continuation");
  assert(
      io_core_sleep_continuations == sleep_calls_before_zero + 1,
      "IO/Core zero sleep should run the post-sleep continuation exactly once");

  int sleep_calls_before_positive = io_core_sleep_continuations;
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_sleep_positive_test_fn)),
      "23",
      "IO/Core positive sleep should resume and run flat_map continuation");
  assert(
      io_core_sleep_continuations == sleep_calls_before_positive + 1,
      "IO/Core positive sleep should run the post-sleep continuation exactly once");

  int sleep_calls_before_repeat = io_core_sleep_continuations;
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_sleep_repeat_test_fn)),
      "31",
      "IO/Core repeated sleeps should all resume in program order");
  assert(
      io_core_sleep_continuations == sleep_calls_before_repeat + 3,
      "IO/Core repeated sleeps should run each continuation exactly once");

#if !defined(_WIN32)
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_zero_test_fn)),
      "0",
      "IO/Core spawn/wait should preserve a zero child exit code");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_nonzero_test_fn)),
      "7",
      "IO/Core spawn/wait should preserve a non-zero child exit code");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_repeated_zero_test_fn)),
      "0",
      "IO/Core repeated wait should preserve a zero child exit code");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_repeated_nonzero_test_fn)),
      "7",
      "IO/Core repeated wait should preserve a non-zero child exit code");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_poll_test_fn)),
      "3",
      "IO/Core poll should report None before exit and Some after wait records status");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_timeout_test_fn)),
      "4",
      "IO/Core wait_timeout should time out without consuming the child status");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_timeout_zero_test_fn)),
      "IO/Core zero and non-positive wait_timeout should act as immediate polls");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_terminate_test_fn)),
      "IO/Core terminate should stop a long-running child before wait");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_kill_test_fn)),
      "IO/Core kill should stop a long-running child before wait");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_already_exited_stop_test_fn)),
      "0",
      "IO/Core terminate and kill should return AlreadyExited after status is recorded");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_drop_process_test_fn)),
      "0",
      "IO/Core spawn should keep process state rooted until run exit stops a child whose Process value is dropped");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_after_gc_test_fn)),
      "5",
      "IO/Core wait should keep process state reachable after a forced collection");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_missing_test_fn)),
      0,
      "IO/Core spawn should map a missing command to NotFound");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_127_test_fn)),
      "127",
      "IO/Core spawn should distinguish a child exit of 127 from an exec error");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_missing_recover_after_gc_test_fn)),
      "0",
      "IO/Core should recover from a failed launch and spawn again after collection");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_pipe_stdout_test_fn)),
      "0",
      "IO/Core spawn should support piped stdout");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_pipe_stderr_test_fn)),
      "0",
      "IO/Core spawn should support piped stderr");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_pipe_stdin_test_fn)),
      "0",
      "IO/Core spawn should support piped stdin");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_low_level_pipe_owner_test_fn)),
      "0",
      "IO/Core low-level process operations should leave returned stdio pipes caller-owned");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_low_level_pipe_owner_kill_test_fn)),
      "0",
      "IO/Core kill should leave returned stdio pipes caller-owned");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_existing_handle_invalid_test_fn)),
      14,
      "IO/Core spawn should reject incompatible existing stdio handles");
#endif
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_wait_invalid_process_test_fn)),
      14,
      "IO/Core wait should reject non-process values as BadFileDescriptor");

  long pid = (long)uv_os_getpid();
  snprintf(
      io_core_file_missing_path,
      sizeof(io_core_file_missing_path),
      "/tmp/bosatsu-c-runtime-missing-%ld.txt",
      pid);
  snprintf(
      io_core_file_existing_path,
      sizeof(io_core_file_existing_path),
      "/tmp/bosatsu-c-runtime-existing-%ld.txt",
      pid);
  snprintf(
      io_core_file_close_path,
      sizeof(io_core_file_close_path),
      "/tmp/bosatsu-c-runtime-close-%ld.txt",
      pid);
  snprintf(
      io_core_file_closed_read_path,
      sizeof(io_core_file_closed_read_path),
      "/tmp/bosatsu-c-runtime-closed-read-%ld.txt",
      pid);
  snprintf(
      io_core_file_utf8_path,
      sizeof(io_core_file_utf8_path),
      "/tmp/bosatsu-c-runtime-utf8-%ld.txt",
      pid);
  snprintf(
      io_core_file_utf8_link_path,
      sizeof(io_core_file_utf8_link_path),
      "/tmp/bosatsu-c-runtime-utf8-link-%ld.txt",
      pid);
  snprintf(
      io_core_file_made_path,
      sizeof(io_core_file_made_path),
      "/tmp/bosatsu-c-runtime-made-%ld.txt",
      pid);
  snprintf(
      io_core_file_made_link_path,
      sizeof(io_core_file_made_link_path),
      "/tmp/bosatsu-c-runtime-made-link-%ld.txt",
      pid);
  snprintf(
      io_core_file_bytes_path,
      sizeof(io_core_file_bytes_path),
      "/tmp/bosatsu-c-runtime-bytes-%ld.bin",
      pid);
  snprintf(
      io_core_file_empty_path,
      sizeof(io_core_file_empty_path),
      "/tmp/bosatsu-c-runtime-empty-%ld.bin",
      pid);
  snprintf(
      io_core_file_copy_src_path,
      sizeof(io_core_file_copy_src_path),
      "/tmp/bosatsu-c-runtime-copy-src-%ld.bin",
      pid);
  snprintf(
      io_core_file_copy_dst_path,
      sizeof(io_core_file_copy_dst_path),
      "/tmp/bosatsu-c-runtime-copy-dst-%ld.bin",
      pid);
  snprintf(
      io_core_file_copy_limit_dst_path,
      sizeof(io_core_file_copy_limit_dst_path),
      "/tmp/bosatsu-c-runtime-copy-limit-dst-%ld.bin",
      pid);
  snprintf(
      io_core_file_invalid_utf8_path,
      sizeof(io_core_file_invalid_utf8_path),
      "/tmp/bosatsu-c-runtime-invalid-utf8-%ld.bin",
      pid);
  snprintf(
      io_core_file_utf8_split_path,
      sizeof(io_core_file_utf8_split_path),
      "/tmp/bosatsu-c-runtime-utf8-split-%ld.bin",
      pid);
  snprintf(
      io_core_file_write_only_path,
      sizeof(io_core_file_write_only_path),
      "/tmp/bosatsu-c-runtime-write-only-%ld.bin",
      pid);
  snprintf(
      io_core_file_read_only_path,
      sizeof(io_core_file_read_only_path),
      "/tmp/bosatsu-c-runtime-read-only-%ld.bin",
      pid);
  snprintf(
      io_core_dir_root_path,
      sizeof(io_core_dir_root_path),
      "/tmp/bosatsu-c-runtime-dir-root-%ld",
      pid);
  snprintf(
      io_core_dir_missing_path,
      sizeof(io_core_dir_missing_path),
      "%s/missing",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_mkdir_path,
      sizeof(io_core_dir_mkdir_path),
      "%s/mkdir-leaf",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_mkdir_nested_path,
      sizeof(io_core_dir_mkdir_nested_path),
      "%s/mkdir-parent/mkdir-child",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_mode_path,
      sizeof(io_core_dir_mode_path),
      "%s/mode-leaf",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_list_path,
      sizeof(io_core_dir_list_path),
      "%s/list-dir",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_list_a_path,
      sizeof(io_core_dir_list_a_path),
      "%s/a.txt",
      io_core_dir_list_path);
  snprintf(
      io_core_dir_list_b_path,
      sizeof(io_core_dir_list_b_path),
      "%s/b.txt",
      io_core_dir_list_path);
  snprintf(
      io_core_dir_stat_file_path,
      sizeof(io_core_dir_stat_file_path),
      "%s/stat-file.txt",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_stat_symlink_path,
      sizeof(io_core_dir_stat_symlink_path),
      "%s/stat-link",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_remove_file_path,
      sizeof(io_core_dir_remove_file_path),
      "%s/remove-file.txt",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_remove_nonempty_path,
      sizeof(io_core_dir_remove_nonempty_path),
      "%s/remove-nonempty",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_remove_nonempty_child_path,
      sizeof(io_core_dir_remove_nonempty_child_path),
      "%s/child.txt",
      io_core_dir_remove_nonempty_path);
  snprintf(
      io_core_dir_remove_tree_path,
      sizeof(io_core_dir_remove_tree_path),
      "%s/remove-tree",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_remove_tree_child_path,
      sizeof(io_core_dir_remove_tree_child_path),
      "%s/child",
      io_core_dir_remove_tree_path);
  snprintf(
      io_core_dir_remove_tree_file_path,
      sizeof(io_core_dir_remove_tree_file_path),
      "%s/payload.txt",
      io_core_dir_remove_tree_child_path);
  snprintf(
      io_core_dir_rename_from_path,
      sizeof(io_core_dir_rename_from_path),
      "%s/rename-from.txt",
      io_core_dir_root_path);
  snprintf(
      io_core_dir_rename_to_path,
      sizeof(io_core_dir_rename_to_path),
      "%s/rename-to.txt",
      io_core_dir_root_path);
  io_core_file_temp_created_path[0] = '\0';
  io_core_dir_temp_created_path[0] = '\0';

  io_core_test_unlink(io_core_file_missing_path);
  io_core_test_unlink(io_core_file_existing_path);
  io_core_test_unlink(io_core_file_close_path);
  io_core_test_unlink(io_core_file_closed_read_path);
  io_core_test_unlink(io_core_file_utf8_path);
  io_core_test_unlink(io_core_file_utf8_link_path);
  io_core_test_unlink(io_core_file_made_path);
  io_core_test_unlink(io_core_file_made_link_path);
  io_core_test_unlink(io_core_file_bytes_path);
  io_core_test_unlink(io_core_file_empty_path);
  io_core_test_unlink(io_core_file_copy_src_path);
  io_core_test_unlink(io_core_file_copy_dst_path);
  io_core_test_unlink(io_core_file_copy_limit_dst_path);
  io_core_test_unlink(io_core_file_invalid_utf8_path);
  io_core_test_unlink(io_core_file_utf8_split_path);
  io_core_test_unlink(io_core_file_write_only_path);
  io_core_test_unlink(io_core_file_read_only_path);
  io_core_test_unlink(io_core_dir_stat_symlink_path);
  io_core_test_unlink(io_core_dir_rename_to_path);
  io_core_test_unlink(io_core_dir_rename_from_path);
  io_core_test_unlink(io_core_dir_remove_tree_file_path);
  io_core_test_rmdir(io_core_dir_remove_tree_child_path);
  io_core_test_rmdir(io_core_dir_remove_tree_path);
  io_core_test_unlink(io_core_dir_remove_nonempty_child_path);
  io_core_test_rmdir(io_core_dir_remove_nonempty_path);
  io_core_test_unlink(io_core_dir_remove_file_path);
  io_core_test_unlink(io_core_dir_stat_file_path);
  io_core_test_unlink(io_core_dir_list_a_path);
  io_core_test_unlink(io_core_dir_list_b_path);
  io_core_test_rmdir(io_core_dir_list_path);
  io_core_test_rmdir(io_core_dir_mode_path);
  io_core_test_rmdir(io_core_dir_mkdir_nested_path);
  char io_core_dir_mkdir_parent_path[PATH_MAX];
  snprintf(
      io_core_dir_mkdir_parent_path,
      sizeof(io_core_dir_mkdir_parent_path),
      "%s/mkdir-parent",
      io_core_dir_root_path);
  io_core_test_rmdir(io_core_dir_mkdir_parent_path);
  io_core_test_rmdir(io_core_dir_mkdir_path);
  io_core_test_rmdir(io_core_dir_root_path);

  FILE* existing = fopen(io_core_file_existing_path, "wb");
  assert(existing != NULL, "creating existing file fixture should succeed");
  assert(fclose(existing) == 0, "closing existing file fixture should succeed");
  static const uint8_t bytes_payload[] = {0, 1, 2, 253, 254, 255};
  static const uint8_t copy_payload[] = {'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i'};
  static const uint8_t invalid_utf8_payload[] = {0xff, 0x61};
  io_core_write_fixture(io_core_file_empty_path, NULL, 0);
  io_core_write_fixture(io_core_file_copy_src_path, copy_payload, sizeof(copy_payload));
  io_core_write_fixture(io_core_file_invalid_utf8_path, invalid_utf8_payload, sizeof(invalid_utf8_payload));
  io_core_write_fixture(io_core_file_read_only_path, bytes_payload, sizeof(bytes_payload));
  io_core_test_mkdir(io_core_dir_root_path);
  io_core_test_mkdir(io_core_dir_list_path);
  io_core_write_fixture(io_core_dir_list_b_path, bytes_payload, sizeof(bytes_payload));
  io_core_write_fixture(io_core_dir_list_a_path, bytes_payload, sizeof(bytes_payload));
  io_core_write_fixture(io_core_dir_stat_file_path, bytes_payload, sizeof(bytes_payload));
  io_core_write_fixture(io_core_dir_remove_file_path, bytes_payload, sizeof(bytes_payload));
  io_core_test_mkdir(io_core_dir_remove_nonempty_path);
  io_core_write_fixture(io_core_dir_remove_nonempty_child_path, bytes_payload, sizeof(bytes_payload));
  io_core_test_mkdir(io_core_dir_remove_tree_path);
  io_core_test_mkdir(io_core_dir_remove_tree_child_path);
  io_core_write_fixture(io_core_dir_remove_tree_file_path, bytes_payload, sizeof(bytes_payload));
  io_core_write_fixture(io_core_dir_rename_from_path, bytes_payload, sizeof(bytes_payload));
  assert(symlink(io_core_dir_stat_file_path, io_core_dir_stat_symlink_path) == 0, "creating IO/Core symlink fixture should succeed");
  test_file_mtime();

  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_open_missing_read_test_fn)),
      0,
      "IO/Core open_file Read should map a missing path to NotFound");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_create_new_existing_test_fn)),
      2,
      "IO/Core open_file CreateNew should map an existing path to AlreadyExists");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_close_twice_test_fn)),
      "IO/Core close should be idempotent for runtime-owned handles");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_read_closed_handle_test_fn)),
      14,
      "IO/Core read on a closed runtime-owned handle should raise BadFileDescriptor");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_write_utf8_test_fn)),
      "IO/Core write_utf8 and flush should succeed on a writable runtime-owned handle");
  uint8_t utf8_readback[8];
  io_core_read_fixture(
      io_core_file_utf8_path,
      utf8_readback,
      sizeof(utf8_readback),
      "IO/Core write_utf8 should persist exact UTF-8 bytes");
  assert(memcmp(utf8_readback, "hello-\xc2\xb5", sizeof(utf8_readback)) == 0, "IO/Core write_utf8 persisted bytes should match");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_read_utf8_file_test_fn)),
      "IO/Core read_utf8 should read text then return EOF");
  assert(symlink(io_core_file_utf8_path, io_core_file_utf8_link_path) == 0, "creating IO/File symlink fixture should succeed");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_open_follow_link_test_fn)),
      "IO/File open_file_follow should read through a final symlink");
  // ELOOP has no IOError variant of its own, so it is Other (20).
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_open_link_test_fn)),
      20,
      "IO/File open_file should reject a final symlink");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_create_new_follow_link_test_fn)),
      2,
      "IO/File open_file_follow CreateNew should fail on an existing link");
  assert(symlink(io_core_file_made_path, io_core_file_made_link_path) == 0, "creating a dangling IO/File symlink fixture should succeed");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_append_or_create_follow_test_fn)),
      "IO/File open_file_follow AppendOrCreate should open through a dangling link");
  assert(io_core_test_path_exists(io_core_file_made_path), "IO/File open_file_follow AppendOrCreate should create the link target");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_write_bytes_test_fn)),
      "IO/Core write_bytes and flush should succeed on a writable runtime-owned handle");
  uint8_t bytes_readback[sizeof(bytes_payload)];
  io_core_read_fixture(
      io_core_file_bytes_path,
      bytes_readback,
      sizeof(bytes_readback),
      "IO/Core write_bytes should persist exact bytes");
  assert(memcmp(bytes_readback, bytes_payload, sizeof(bytes_payload)) == 0, "IO/Core write_bytes persisted bytes should match");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_read_bytes_file_test_fn)),
      "IO/Core read_bytes should read bounded chunks then return EOF");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_read_all_bytes_file_test_fn)),
      "IO/Core read_all_bytes should read all bytes across chunks");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_read_all_empty_file_test_fn)),
      "IO/Core read_all_bytes should return empty bytes for an empty file");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_copy_bytes_test_fn)),
      "IO/Core copy_bytes should copy all bytes without a limit");
  uint8_t copy_readback[sizeof(copy_payload)];
  io_core_read_fixture(
      io_core_file_copy_dst_path,
      copy_readback,
      sizeof(copy_readback),
      "IO/Core copy_bytes should write all source bytes");
  assert(memcmp(copy_readback, copy_payload, sizeof(copy_payload)) == 0, "IO/Core copy_bytes destination should match source");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_copy_bytes_limit_test_fn)),
      "IO/Core copy_bytes should respect a finite max_total");
  uint8_t copy_limit_readback[5];
  io_core_read_fixture(
      io_core_file_copy_limit_dst_path,
      copy_limit_readback,
      sizeof(copy_limit_readback),
      "IO/Core copy_bytes with max_total should write only the prefix");
  assert(memcmp(copy_limit_readback, copy_payload, sizeof(copy_limit_readback)) == 0, "IO/Core limited copy destination should match source prefix");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_invalid_utf8_file_test_fn)),
      13,
      "IO/Core read_utf8 should map invalid bytes to InvalidUtf8");
  // "a" then the surrogate U+D800, which has the shape of a 3-byte code point
  static const uint8_t surrogate_utf8_payload[] = {0x61, 0xed, 0xa0, 0x80};
  io_core_write_fixture(io_core_file_invalid_utf8_path, surrogate_utf8_payload, sizeof(surrogate_utf8_payload));
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_invalid_utf8_file_test_fn)),
      13,
      "IO/Core read_utf8 should map an encoded surrogate to InvalidUtf8");
  // "a", U+00E9, U+4E2D and U+1F642 three times, then "z". File reads end at
  // multiples of max_chars bytes, so as max_chars runs over 1..8, some read
  // ends after each byte but the last of each width of code point.
  static const char utf8_split_text[] =
      "a\xc3\xa9\xe4\xb8\xad\xf0\x9f\x99\x82"
      "a\xc3\xa9\xe4\xb8\xad\xf0\x9f\x99\x82"
      "a\xc3\xa9\xe4\xb8\xad\xf0\x9f\x99\x82"
      "z";
  size_t utf8_split_text_len = sizeof(utf8_split_text) - 1;
  io_core_write_fixture(io_core_file_utf8_split_path, (const uint8_t*)utf8_split_text, utf8_split_text_len);
  for (int max_chars = 1; max_chars <= 8; max_chars++) {
    io_core_utf8_split_max = max_chars;
    (void)assert_prog_success(
        bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_read_utf8_split_test_fn)),
        "IO/Core read_utf8 should read code points split across reads");
    if (io_core_utf8_split_len != utf8_split_text_len ||
        memcmp(io_core_utf8_split_text, utf8_split_text, utf8_split_text_len) != 0) {
      printf("read_utf8 with max_chars %d\n", max_chars);
      assert(0, "IO/Core read_utf8 chunks should concatenate to the file's text");
    }
  }
  // "a", then the first 2 bytes of U+4E2D. With max_chars 1 or 2 the input
  // ends while read_utf8 reads again to finish the code point, and with 3 or
  // 4 it ends on the read after the one that held the bytes back.
  static const uint8_t utf8_truncated_payload[] = {0x61, 0xe4, 0xb8};
  io_core_write_fixture(io_core_file_utf8_split_path, utf8_truncated_payload, sizeof(utf8_truncated_payload));
  for (int max_chars = 1; max_chars <= 4; max_chars++) {
    io_core_utf8_split_max = max_chars;
    (void)assert_prog_success(
        bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_read_utf8_truncated_test_fn)),
        "IO/Core read_utf8 should return None after the InvalidUtf8 for a truncated code point");
    assert(
        io_core_utf8_split_saw_invalid,
        "IO/Core read_utf8 should raise InvalidUtf8 when the input ends inside a code point");
    assert(
        io_core_utf8_split_len == 1 && io_core_utf8_split_text[0] == 'a',
        "IO/Core read_utf8 should return the code points before a truncated one");
  }
  static const uint8_t utf8_then_bytes_payload[] = {0x61, 0xe4, 0xb8, 0xad};
  io_core_write_fixture(io_core_file_utf8_split_path, utf8_then_bytes_payload, sizeof(utf8_then_bytes_payload));
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_utf8_then_bytes_test_fn)),
      "IO/Core byte reads after read_utf8 should return the bytes it held back");
  // Point fd 0 at the same file for the stdin test, then put it back.
  FILE* stdin_fixture = fopen(io_core_file_utf8_split_path, "rb");
  assert(stdin_fixture != NULL, "opening the stdin fixture should succeed");
  int saved_stdin = dup(0);
  assert(saved_stdin >= 0, "saving fd 0 should succeed");
  assert(dup2(fileno(stdin_fixture), 0) == 0, "pointing fd 0 at the stdin fixture should succeed");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_stdin_utf8_test_fn)),
      "IO/Core read_utf8 on stdin should keep held back bytes across stdin handles");
  assert(dup2(saved_stdin, 0) == 0, "restoring fd 0 should succeed");
  assert(close(saved_stdin) == 0, "closing the saved fd 0 should succeed");
  assert(fclose(stdin_fixture) == 0, "closing the stdin fixture should succeed");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_read_from_write_only_test_fn)),
      14,
      "IO/Core read_bytes on a write-only handle should raise BadFileDescriptor");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_write_to_read_only_test_fn)),
      14,
      "IO/Core write_bytes on a read-only handle should raise BadFileDescriptor");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_create_temp_file_test_fn)),
      "IO/Core create_temp_file should return a writable uv_file-backed handle");
  if (io_core_file_temp_created_path[0] != '\0') {
    uint8_t temp_readback[4];
    io_core_read_fixture(
        io_core_file_temp_created_path,
        temp_readback,
        sizeof(temp_readback),
        "IO/Core temp file handle should write through to the created file");
    assert(memcmp(temp_readback, "temp", sizeof(temp_readback)) == 0, "IO/Core temp file contents should match written data");
  }
  assert_prog_success_option_none(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_stat_missing_test_fn)),
      "IO/Core stat should return None for a missing path");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_list_missing_test_fn)),
      0,
      "IO/Core list_dir should map a missing path to NotFound");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_create_temp_dir_test_fn)),
      "IO/Core create_temp_dir should return a created directory path");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_create_temp_dir_invalid_prefix_test_fn)),
      12,
      "IO/Core create_temp_dir should reject invalid prefixes");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_mkdir_test_fn)),
      "IO/Core mkdir should create a leaf directory");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_mkdir_existing_test_fn)),
      2,
      "IO/Core mkdir should map an existing path to AlreadyExists");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_mkdir_recursive_test_fn)),
      0, "create_dir requires an existing parent");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_mkdir_with_mode_test_fn)),
      "IO/Core mkdir_with_mode should create a directory with requested mode bits");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_stat_mode_test_fn)),
      "IO/Core stat should expose mkdir_with_mode mode bits");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_list_dir_test_fn)),
      "IO/Core list_dir should return sorted joined child paths");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_stat_file_test_fn)),
      "IO/Core stat should classify files");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_stat_dir_test_fn)),
      "IO/Core stat should classify directories");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_stat_symlink_test_fn)),
      "IO/Core stat should classify symlinks");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_remove_file_test_fn)),
      "IO/Core remove should unlink files");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_remove_nonempty_test_fn)),
      5,
      "IO/Core non-recursive remove should reject non-empty directories");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_remove_recursive_test_fn)),
      5, "remove_dir does not recurse");
  io_core_test_unlink(io_core_dir_remove_tree_file_path);
  io_core_test_rmdir(io_core_dir_remove_tree_child_path);
  io_core_test_rmdir(io_core_dir_remove_tree_path);
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_rename_test_fn)),
      "IO/Core rename should move a path");
  assert(
      !io_core_test_path_exists(io_core_dir_rename_from_path) &&
          io_core_test_path_exists(io_core_dir_rename_to_path),
      "IO/Core rename should move the source to the destination");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_rename_missing_test_fn)),
      0,
      "IO/Core rename should map a missing source to NotFound");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_remove_missing_test_fn)),
      0,
      "IO/Core remove should map a missing path to NotFound");

  io_core_test_unlink(io_core_file_existing_path);
  io_core_test_unlink(io_core_file_close_path);
  io_core_test_unlink(io_core_file_closed_read_path);
  io_core_test_unlink(io_core_file_utf8_path);
  io_core_test_unlink(io_core_file_utf8_link_path);
  io_core_test_unlink(io_core_file_made_path);
  io_core_test_unlink(io_core_file_made_link_path);
  io_core_test_unlink(io_core_file_bytes_path);
  io_core_test_unlink(io_core_file_empty_path);
  io_core_test_unlink(io_core_file_copy_src_path);
  io_core_test_unlink(io_core_file_copy_dst_path);
  io_core_test_unlink(io_core_file_copy_limit_dst_path);
  io_core_test_unlink(io_core_file_invalid_utf8_path);
  io_core_test_unlink(io_core_file_utf8_split_path);
  io_core_test_unlink(io_core_file_write_only_path);
  io_core_test_unlink(io_core_file_read_only_path);
  if (io_core_file_temp_created_path[0] != '\0') {
    io_core_test_unlink(io_core_file_temp_created_path);
  }
  if (io_core_dir_temp_created_path[0] != '\0') {
    io_core_test_rmdir(io_core_dir_temp_created_path);
  }
  io_core_test_unlink(io_core_dir_stat_symlink_path);
  io_core_test_unlink(io_core_dir_rename_to_path);
  io_core_test_unlink(io_core_dir_remove_nonempty_child_path);
  io_core_test_rmdir(io_core_dir_remove_nonempty_path);
  io_core_test_unlink(io_core_dir_stat_file_path);
  io_core_test_unlink(io_core_dir_list_a_path);
  io_core_test_unlink(io_core_dir_list_b_path);
  io_core_test_rmdir(io_core_dir_list_path);
  io_core_test_rmdir(io_core_dir_mode_path);
  io_core_test_rmdir(io_core_dir_mkdir_nested_path);
  io_core_test_rmdir(io_core_dir_mkdir_parent_path);
  io_core_test_rmdir(io_core_dir_mkdir_path);
  io_core_test_rmdir(io_core_dir_root_path);
}

static uv_timer_t prog_runner_turn_timer;
static _Bool prog_runner_timer_fired;
static _Bool prog_runner_inline_continued;

static void prog_runner_turn_timer_cb(uv_timer_t *timer) {
  prog_runner_timer_fired = 1;
  uv_close((uv_handle_t *)timer, NULL);
}

static int prog_runner_inline_start(BSTS_Prog_Suspended *suspended) {
  uv_loop_t *loop = bsts_Bosatsu_Prog_suspended_loop(suspended);
  assert(uv_timer_init(loop, &prog_runner_turn_timer) == 0, "initialize turn timer");
  bsts_Bosatsu_Prog_suspended_success(suspended, bsts_unit_value());
  assert(!prog_runner_inline_continued, "inline completion must return before running its continuation");
  return 0;
}

static BValue prog_runner_inline_effect(BValue arg) {
  return bsts_Bosatsu_Prog_suspend(arg, prog_runner_inline_start);
}

static BValue prog_runner_inline_recover(BValue arg) {
  (void)arg;
  assert(prog_runner_timer_fired, "a timer should run while unwinding a deep stack");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(7));
}

static BValue prog_runner_inline_after_start(BValue arg) {
  prog_runner_inline_continued = 1;
  assert(uv_timer_start(&prog_runner_turn_timer, prog_runner_turn_timer_cb, 0, 0) == 0,
      "schedule turn timer from the continuation");
  BValue prog = bsts_glob_Bosatsu_l_Prog_l_raise__error(arg);
  BValue skipped = alloc_boxed_pure_fn1(prog_runner_fm_success_fn);
  for (int i = 0; i < 4096; i++) {
    prog = alloc_enum2(2, prog, skipped);
  }
  return bsts_glob_Bosatsu_l_Prog_l_recover(prog, alloc_boxed_pure_fn1(prog_runner_inline_recover));
}

static BValue prog_runner_inline_test_fn(BValue arg) {
  BValue effect = alloc_enum2(5, arg, alloc_boxed_pure_fn1(prog_runner_inline_effect));
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(effect, alloc_boxed_pure_fn1(prog_runner_inline_after_start));
}

#if !defined(_WIN32)
static int prog_runner_worker_pipe[2];
static uv_timer_t prog_runner_worker_timer;
static atomic_bool prog_runner_worker_waiting;

static void prog_runner_worker_timer_cb(uv_timer_t *timer) {
  if (atomic_load(&prog_runner_worker_waiting)) {
    GC_gcollect();
    assert(write(prog_runner_worker_pipe[1], "w", 1) == 1, "unblock IO worker from the loop");
    uv_close((uv_handle_t *)timer, NULL);
  }
}

static void *prog_runner_worker_read(void *unused) {
  (void)unused;
  atomic_store(&prog_runner_worker_waiting, 1);
  char byte;
  assert(read(prog_runner_worker_pipe[0], &byte, 1) == 1 && byte == 'w',
      "IO worker should receive the timer's byte");
  return NULL;
}

static BValue prog_runner_worker_work(BValue arg) {
  // This wait creates no managed values. The collector can still trace
  // arg through the suspended request while the worker has an inactive stack.
  GC_do_blocking(prog_runner_worker_read, NULL);
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static BValue prog_runner_worker_error(int status) {
  return bsts_integer_from_int(status);
}

static void prog_runner_worker_complete(BSTS_Prog_Suspended *suspended, BValue result) {
  assert(get_variant(result) == 0, "worker submission and delivery should succeed");
  bsts_Bosatsu_Prog_suspended_success(suspended, get_enum_index(result, 0));
}

static int prog_runner_worker_start(BSTS_Prog_Suspended *suspended) {
  uv_loop_t *loop = bsts_Bosatsu_Prog_suspended_loop(suspended);
  assert(uv_timer_init(loop, &prog_runner_worker_timer) == 0, "initialize IO worker timer");
  assert(uv_timer_start(&prog_runner_worker_timer, prog_runner_worker_timer_cb, 0, 1) == 0,
      "start IO worker timer");
  int status = bsts_Bosatsu_Prog_suspended_submit_io(
      suspended, prog_runner_worker_work, prog_runner_worker_error, prog_runner_worker_complete);
  if (status == 0) {
    assert(bsts_Bosatsu_Prog_suspended_submit_io(
        suspended, prog_runner_worker_work, prog_runner_worker_error, prog_runner_worker_complete) == UV_EBUSY,
        "an overlapping IO submission must not replace the accepted request");
  }
  return status;
}

static BValue prog_runner_worker_effect(BValue arg) {
  (void)arg;
  return bsts_Bosatsu_Prog_suspend(
      bsts_string_from_utf8_bytes_copy(13, "worker result"), prog_runner_worker_start);
}

static BValue prog_runner_worker_test_fn(BValue arg) {
  return alloc_enum2(5, arg, alloc_boxed_pure_fn1(prog_runner_worker_effect));
}

static struct rlimit prog_runner_original_nofile;
static unsigned char prog_runner_descriptor_error;

static BValue prog_runner_worker_no_files_effect(BValue prog) {
  assert(getrlimit(RLIMIT_NOFILE, &prog_runner_original_nofile) == 0, "read descriptor limit");
  struct rlimit limit = prog_runner_original_nofile;
  limit.rlim_cur = 0;
  assert(setrlimit(RLIMIT_NOFILE, &limit) == 0, "inject socketpair descriptor exhaustion");
  uv_os_sock_t sockets[2];
  int status = uv_socketpair(SOCK_STREAM, 0, sockets, UV_NONBLOCK_PIPE, 0);
  // The kernel returns EMFILE. Memcheck can reject the same allocation
  // with EBADF when a returned descriptor is outside its usable range.
  assert(status == UV_EMFILE || status == UV_ENFILE || status == UV_EBADF,
      "descriptor exhaustion should reject the socketpair");
  prog_runner_descriptor_error = status == UV_EBADF ? 14 : 6;
  return prog;
}

static BSTS_Prog_Test_Result prog_runner_run_target(BValue prog) {
  BValue slots[] = {prog};
  return bsts_Bosatsu_Prog_run_test(alloc_closure1(1, slots, io_core_run_target));
}

static void assert_prog_worker_dispatch(BValue prog, const char *message) {
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      alloc_enum2(5, prog, alloc_boxed_pure_fn1(prog_runner_worker_no_files_effect)));
  assert(setrlimit(RLIMIT_NOFILE, &prog_runner_original_nofile) == 0, "restore descriptor limit");
  assert_prog_error_variant(result, prog_runner_descriptor_error, message);
}

static void test_file_worker_dispatch(void) {
  // "." is an existing directory. An inline syscall would report EEXIST
  // or EINVAL without changing the directory or allocating a descriptor.
  BValue dot = io_core_path_value(".");
  // The relative operations need a handle in a run that cannot start its
  // worker. Opening a directory takes the worker, and a run closes what it
  // opened when it ends, so no directory handle reaches such a run. A
  // standard stream is never owned by a run. The dispatch fails before the
  // operation looks at the handle, where an inline call would report that
  // the stream is not a directory.
  BValue dir = bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout();
  BValue time = bsts_integer_from_int(0);
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_canonicalize(dot),
      "canonicalize should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_set__mtime(dir, time),
      "set_mtime should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__set__mtime__at(dir, dot, time),
      "set_mtime_at should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__create__hard__link(dot, dot),
      "create_hard_link should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__create__hard__link__at(dir, dot, dir, dot),
      "create_hard_link_at should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__rename__at(dir, dot, dir, dot, bsts_tag_value(1)),
      "rename_at should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__create__symlink(dot, dot),
      "create_symlink should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__read__link(dot),
      "read_link should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__create__symlink__at(dir, dot, dot),
      "create_symlink_at should report IO worker startup failure");
  assert_prog_worker_dispatch(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__read__link__at(dir, dot),
      "read_link_at should report IO worker startup failure");
}

static atomic_int prog_runner_compute_calls;

static BValue prog_runner_compute_thunk(BValue unit) {
  (void)unit;
  atomic_fetch_add(&prog_runner_compute_calls, 1);
  return bsts_integer_from_int(17);
}

static void test_compute_worker_startup(void) {
  BValue compute = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_compute(
      alloc_boxed_pure_fn1(prog_runner_compute_thunk));
  assert_prog_success_int(prog_runner_run_target(compute), "17",
      "compute should return the thunk's value from a worker");
  assert(atomic_load(&prog_runner_compute_calls) == 1, "compute should evaluate the thunk once");

  // No compute worker can start in a pool that has no descriptors for the
  // channel its workers report on.
  // Evaluating the thunk on the loop instead would hide the fault and
  // could stall every timer and cancellation, so the run must fail.
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      alloc_enum2(5, compute, alloc_boxed_pure_fn1(prog_runner_worker_no_files_effect)));
  assert(setrlimit(RLIMIT_NOFILE, &prog_runner_original_nofile) == 0, "restore descriptor limit");
  assert(result.is_error, "a run whose compute pool cannot start must fail");
  assert(atomic_load(&prog_runner_compute_calls) == 1,
      "a rejected compute submission must not evaluate the thunk");
}

// The pieces of Bosatsu/Prog/Concurrent that the fault tests need, built
// on the externals as the library builds them.
static BValue prog_runner_const_fn(BValue *slots, BValue arg) {
  (void)arg;
  return slots[0];
}

static BValue prog_runner_const(BValue value) {
  BValue slots[] = {value};
  return alloc_closure1(1, slots, prog_runner_const_fn);
}

static BValue prog_runner_sleep_ms(int ms) {
  return bsts_glob_Bosatsu_l_IO_l_Time_l_sleep(bsts_integer_from_int64((int64_t)ms * 1000000));
}

static BValue prog_runner_stop(BValue owned) {
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_request__cancel(owned),
      prog_runner_const(bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_wait__fiber(owned, bsts_tag_value(0))));
}

static BValue prog_runner_keep_body(BValue body, BValue settled) {
  (void)settled;
  return body;
}

extern void (*bsts_core_test_random_started)(void);
static atomic_bool random_started;
static atomic_bool random_timer_fired;

static void hold_random_draw(void) {
  atomic_store(&random_started, 1);
  for (int i = 0; i < 10000 && !atomic_load(&random_timer_fired); ++i)
    usleep(1000);
  assert(atomic_load(&random_timer_fired), "the timer must run while the draw is in flight");
}

static BValue random_timer(BValue unit) {
  if (atomic_load(&random_started)) {
    atomic_store(&random_timer_fired, 1);
    return bsts_glob_Bosatsu_l_Prog_l_pure(unit);
  }
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      prog_runner_sleep_ms(1), alloc_boxed_pure_fn1(random_timer));
}

static void test_random_worker(void) {
  assert_prog_worker_dispatch(bsts_glob_Bosatsu_l_IO_l_Random_l_random__bytes(bsts_integer_from_int(0)),
      "even an empty random draw should dispatch to the IO worker");
  assert_prog_worker_dispatch(bsts_glob_Bosatsu_l_IO_l_Random_l_random__bytes(bsts_integer_from_int(32)),
      "random_bytes should report IO worker startup failure");

  atomic_store(&random_started, 0);
  atomic_store(&random_timer_fired, 0);
  bsts_core_test_random_started = hold_random_draw;
  int count = 1024 * 1024;
  BValue draw = bsts_glob_Bosatsu_l_IO_l_Random_l_random__bytes(bsts_integer_from_int(count));
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(random_timer(bsts_unit_value())),
      prog_runner_const(draw),
      alloc_boxed_pure_fn1(prog_runner_stop),
      alloc_boxed_pure_fn2(prog_runner_keep_body)));
  bsts_core_test_random_started = NULL;
  BValue bytes = assert_prog_success(result, "random draw with concurrent timer");
  assert(atomic_load(&random_timer_fired), "the IO worker should have waited for the timer");
  assert(bytes_len(bytes) == count, "the draw must be complete");
}

static int prog_runner_releases;

static BValue prog_runner_release_effect(BValue arg) {
  prog_runner_releases += 1;
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static BValue prog_runner_release(BValue resource) {
  return alloc_enum2(5, resource, alloc_boxed_pure_fn1(prog_runner_release_effect));
}

// A stand-in for an open resource: a release owed around a long sleep.
static BValue prog_runner_guarded_sleep(void) {
  return bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value()),
      prog_runner_const(prog_runner_sleep_ms(60000)),
      alloc_boxed_pure_fn1(prog_runner_release),
      alloc_boxed_pure_fn2(prog_runner_keep_body));
}

// A wait that cannot start, as compute reports when no worker can run.
static int prog_runner_fault_start(BSTS_Prog_Suspended *suspended) {
  (void)suspended;
  return UV_EMFILE;
}

static BValue prog_runner_fault_effect(BValue arg) {
  return bsts_Bosatsu_Prog_suspend(arg, prog_runner_fault_start);
}

static BValue prog_runner_fault(void) {
  return alloc_enum2(5, bsts_unit_value(), alloc_boxed_pure_fn1(prog_runner_fault_effect));
}

static BValue prog_runner_fault_after_nap(BValue owned) {
  (void)owned;
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      prog_runner_sleep_ms(20), prog_runner_const(prog_runner_fault()));
}

static BValue prog_runner_nap(BValue owned) {
  (void)owned;
  return prog_runner_sleep_ms(20);
}

static int prog_runner_interrupt_sleep(BSTS_Prog_Suspended *suspended) {
  assert(!bsts_Bosatsu_Prog_cancel_root_wait(bsts_Bosatsu_Prog_suspended_loop(suspended)),
      "an infallible sleep must not be interrupted with a typed error");
  bsts_Bosatsu_Prog_suspended_success(suspended, bsts_unit_value());
  return 0;
}

static BValue prog_runner_interrupt_effect(BValue arg) {
  return bsts_Bosatsu_Prog_suspend(arg, prog_runner_interrupt_sleep);
}

static void test_root_sleep(void) {
  // FIFO: the root parks in nap before the child gets its first turn.
  BValue interrupt = alloc_enum2(5, bsts_unit_value(), alloc_boxed_pure_fn1(prog_runner_interrupt_effect));
  uint64_t start = uv_hrtime();
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(interrupt),
          alloc_boxed_pure_fn1(prog_runner_nap),
          alloc_boxed_pure_fn1(prog_runner_stop),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  (void)assert_prog_success(result, "a root sleep should complete successfully");
  assert(uv_hrtime() - start >= UINT64_C(20000000), "a sleep must not complete early");
}

static BValue prog_runner_fault_then_stop(BValue owned) {
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      prog_runner_fault(), prog_runner_const(prog_runner_stop(owned)));
}

static void test_runner_fault_unwinds(void) {
  // The body loses a wait while its child sleeps for a minute holding a
  // resource. The run must fail without waiting for the sleep, and the
  // child's release must still run.
  prog_runner_releases = 0;
  uint64_t start = uv_hrtime();
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(prog_runner_guarded_sleep()),
          alloc_boxed_pure_fn1(prog_runner_fault_after_nap),
          alloc_boxed_pure_fn1(prog_runner_stop),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  assert(result.is_error, "a run that lost a wait must fail");
  assert(prog_runner_releases == 1, "a runner fault must still run a sibling's release");
  assert(uv_hrtime() - start < UINT64_C(30000000000), "a runner fault must stop the parked sibling");

  // The same fault inside the release that would have stopped the child.
  // That release cannot continue, so the runner stops and joins the child.
  prog_runner_releases = 0;
  start = uv_hrtime();
  result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(prog_runner_guarded_sleep()),
          alloc_boxed_pure_fn1(prog_runner_nap),
          alloc_boxed_pure_fn1(prog_runner_fault_then_stop),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  assert(result.is_error, "a run that lost a wait inside a release must fail");
  assert(prog_runner_releases == 1, "a fault inside a release must still release the scope's child");
  assert(uv_hrtime() - start < UINT64_C(30000000000), "a fault inside a release must stop the scope's child");
}

// A wait whose operation is already running when cancellation arrives.
// The hook can only note the request, and the operation then fails for a
// reason of its own.
static uv_timer_t prog_runner_late_timer;
static BSTS_Prog_Suspended *prog_runner_late_suspended;
static int prog_runner_late_cancels;
static _Bool prog_runner_late_interrupted;

static void prog_runner_late_closed(uv_handle_t *handle) {
  (void)handle;
  BValue error = bsts_integer_from_int(28);
  if (prog_runner_late_interrupted) {
    bsts_Bosatsu_Prog_suspended_interrupted(prog_runner_late_suspended, error);
  }
  else {
    bsts_Bosatsu_Prog_suspended_error(prog_runner_late_suspended, error);
  }
}

static void prog_runner_late_fire(uv_timer_t *timer) {
  uv_close((uv_handle_t *)timer, prog_runner_late_closed);
}

static void prog_runner_late_cancel(BSTS_Prog_Suspended *suspended) {
  (void)suspended;
  prog_runner_late_cancels += 1;
}

static int prog_runner_late_start(BSTS_Prog_Suspended *suspended) {
  prog_runner_late_suspended = suspended;
  uv_loop_t *loop = bsts_Bosatsu_Prog_suspended_loop(suspended);
  assert(uv_timer_init(loop, &prog_runner_late_timer) == 0, "initialize the late failure timer");
  assert(uv_timer_start(&prog_runner_late_timer, prog_runner_late_fire, 40, 0) == 0, "start the late failure timer");
  bsts_Bosatsu_Prog_suspended_on_cancel(suspended, prog_runner_late_cancel);
  return 0;
}

static BValue prog_runner_late_effect(BValue arg) {
  return bsts_Bosatsu_Prog_suspend(arg, prog_runner_late_start);
}

static BValue prog_runner_outcome_variant(BValue outcome) {
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int((int)get_variant(outcome)));
}

static BValue prog_runner_cancel_after_nap(BValue owned) {
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      prog_runner_sleep_ms(5),
      prog_runner_const(bsts_glob_Bosatsu_l_Prog_l_flat__map(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_wait__fiber(owned, bsts_tag_value(1)),
          alloc_boxed_pure_fn1(prog_runner_outcome_variant))));
}

static BSTS_Prog_Test_Result prog_runner_cancel_late_wait(_Bool interrupted) {
  prog_runner_late_cancels = 0;
  prog_runner_late_interrupted = interrupted;
  BValue child = alloc_enum2(5, bsts_unit_value(), alloc_boxed_pure_fn1(prog_runner_late_effect));
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(child),
          alloc_boxed_pure_fn1(prog_runner_cancel_after_nap),
          alloc_boxed_pure_fn1(prog_runner_stop),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  assert(prog_runner_late_cancels == 1, "cancellation should reach the wait's hook once");
  return result;
}

static void test_withdrawn_wait_keeps_failure(void) {
  // Outcome variants: Canceled is 0 and Errored is 1.
  assert_prog_success_int(prog_runner_cancel_late_wait(0), "1",
      "a withdrawn wait that fails on its own must keep its failure");
  assert_prog_success_int(prog_runner_cancel_late_wait(1), "0",
      "a withdrawn wait that reports the interruption ends canceled");
}

static void test_child_fault_stops_root(void) {
  // A child loses its wait while the root holds a resource around a long
  // sleep. The root is not waiting for that child, so only the runner's
  // own request can stop it.
  prog_runner_releases = 0;
  uint64_t start = uv_hrtime();
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(prog_runner_fault_after_nap(bsts_unit_value())),
          prog_runner_const(prog_runner_guarded_sleep()),
          alloc_boxed_pure_fn1(prog_runner_stop),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  assert(result.is_error, "a run whose child lost a wait must fail");
  assert(prog_runner_releases == 1, "the root's release must run after a child's fault");
  assert(uv_hrtime() - start < UINT64_C(30000000000), "a child's fault must stop the root's sleep");
}

static atomic_int prog_runner_slow_calls;

static BValue prog_runner_slow_thunk(BValue unit) {
  (void)unit;
  atomic_fetch_add(&prog_runner_slow_calls, 1);
  usleep(300000);
  return bsts_integer_from_int(1);
}

static void test_canceled_compute_is_withdrawn(void) {
  // Sixteen scopes each own a compute job, more than the pool has
  // workers. The innermost body ends while the first jobs still run.
  // Each release then stops its job: one still waiting for a worker is
  // withdrawn and never runs, and one already running is waited for.
  // The pool defaults to one worker per CPU, so fix its size here.
  enum { jobs = 16, max_workers = 4 };
  assert(setenv("BOSATSU_WORKER_THREADS", "4", 1) == 0, "set the compute pool size");
  BValue compute = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_compute(
      alloc_boxed_pure_fn1(prog_runner_slow_thunk));
  BValue prog = prog_runner_sleep_ms(20);
  for (int i = 0; i < jobs; i++) {
    prog = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
        bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(compute),
        prog_runner_const(prog),
        alloc_boxed_pure_fn1(prog_runner_stop),
        alloc_boxed_pure_fn2(prog_runner_keep_body));
  }
  atomic_store(&prog_runner_slow_calls, 0);
  BSTS_Prog_Test_Result result = prog_runner_run_target(prog);
  assert(unsetenv("BOSATSU_WORKER_THREADS") == 0, "clear the compute pool size");
  assert(!result.is_error, "stopping compute jobs must not fail the run");
  int calls = atomic_load(&prog_runner_slow_calls);
  assert(calls >= 1, "the first compute jobs should have started");
  assert(calls <= max_workers, "a canceled compute job that was still waiting must not run");
}

static void test_compute_worker_limit(void) {
  // Unset, or anything but a positive decimal integer, means one worker
  // per available CPU.
  const char *ignored[] = {NULL, "", "0", "000", "-2", "+2", " 2", "2 ", "2x", "x2", "1.5", "0x10", "two"};
  for (size_t i = 0; i < sizeof(ignored) / sizeof(ignored[0]); i++) {
    assert(bsts_Bosatsu_Prog_compute_worker_limit(ignored[i], 6) == 6,
        "an unusable BOSATSU_WORKER_THREADS should leave one worker per CPU");
  }
  assert(bsts_Bosatsu_Prog_compute_worker_limit(NULL, 0) == 1, "a run needs one compute worker even if no CPU is reported");
  assert(bsts_Bosatsu_Prog_compute_worker_limit(NULL, 64) == 64, "the default is the CPU count");
  assert(bsts_Bosatsu_Prog_compute_worker_limit(NULL, 100000) == 256, "the CPU count is bounded");

  assert(bsts_Bosatsu_Prog_compute_worker_limit("1", 6) == 1, "a request can be below the CPU count");
  assert(bsts_Bosatsu_Prog_compute_worker_limit("12", 6) == 12, "a request can exceed the CPU count");
  assert(bsts_Bosatsu_Prog_compute_worker_limit("008", 6) == 8, "leading zeros are decimal");
  assert(bsts_Bosatsu_Prog_compute_worker_limit("256", 6) == 256, "the bound itself is accepted");
  assert(bsts_Bosatsu_Prog_compute_worker_limit("257", 6) == 256, "a request past the bound is the bound");
  assert(bsts_Bosatsu_Prog_compute_worker_limit("99999999999999999999999999999999", 6) == 256,
      "a request too long for an int is the bound");
}

static atomic_int prog_runner_wide_jobs;
static atomic_int prog_runner_wide_running;
static atomic_int prog_runner_wide_peak;
static atomic_int prog_runner_wide_open;

// Hold a worker until every job of the test is on a worker at once, or
// for ten seconds if that never happens. The job that completes the set
// counts the descriptors this process has open at that moment.
static BValue prog_runner_wide_thunk(BValue unit) {
  (void)unit;
  int jobs = atomic_load(&prog_runner_wide_jobs);
  int running = atomic_fetch_add(&prog_runner_wide_running, 1) + 1;
  int peak = atomic_load(&prog_runner_wide_peak);
  while (running > peak && !atomic_compare_exchange_weak(&prog_runner_wide_peak, &peak, running)) {
  }
  if (running == jobs) {
    int open = 0;
    for (int fd = 0; fd < 1024; fd++) {
      open += fcntl(fd, F_GETFD) != -1;
    }
    atomic_store(&prog_runner_wide_open, open);
  }
  for (int waited = 0; waited < 10000 && atomic_load(&prog_runner_wide_open) == 0; waited++) {
    usleep(1000);
  }
  atomic_fetch_sub(&prog_runner_wide_running, 1);
  return bsts_integer_from_int(1);
}

// Run `jobs` compute jobs at once on a pool of that size. The result is
// how many descriptors were open while every worker held a job.
static int prog_runner_wide_run(int jobs) {
  char size[16];
  snprintf(size, sizeof(size), "%d", jobs);
  assert(setenv("BOSATSU_WORKER_THREADS", size, 1) == 0, "set the compute pool size");
  BValue compute = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_compute(
      alloc_boxed_pure_fn1(prog_runner_wide_thunk));
  // The body outlasts the children's first turns, where each one posts
  // its job. A posted job is waited for when its scope stops it.
  BValue prog = prog_runner_sleep_ms(200);
  for (int i = 0; i < jobs; i++) {
    prog = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
        bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(compute),
        prog_runner_const(prog),
        alloc_boxed_pure_fn1(prog_runner_stop),
        alloc_boxed_pure_fn2(prog_runner_keep_body));
  }
  atomic_store(&prog_runner_wide_jobs, jobs);
  atomic_store(&prog_runner_wide_running, 0);
  atomic_store(&prog_runner_wide_peak, 0);
  atomic_store(&prog_runner_wide_open, 0);
  BSTS_Prog_Test_Result result = prog_runner_run_target(prog);
  assert(unsetenv("BOSATSU_WORKER_THREADS") == 0, "clear the compute pool size");
  assert(!result.is_error, "compute jobs on a worker each should succeed");
  assert(atomic_load(&prog_runner_wide_peak) == jobs,
      "BOSATSU_WORKER_THREADS should set how many compute jobs run at once");
  assert(atomic_load(&prog_runner_wide_running) == 0, "every compute job should have returned");
  return atomic_load(&prog_runner_wide_open);
}

static void test_compute_pool_size_from_env(void) {
  // Six jobs run at once on six workers, whatever the CPU count: threads
  // that sleep need no CPU each. No job leaves its worker before all six
  // are running, so a smaller pool would reach a lower peak.
  int one = prog_runner_wide_run(1);
  int six = prog_runner_wide_run(6);
  // The pool owns one channel however many workers it starts.
  assert(one > 0 && six == one, "a compute worker should hold no descriptor of its own");
}

extern uint64_t bsts_prog_test_watchdog_ms;

static void test_compute_notification_delivers(void) {
  // Six workers finish together. With the watchdogs twenty seconds away,
  // the loop collects each result in time only if the byte its worker
  // sent on the pool's channel arrives and names that worker's slot.
  // Darwin drops a byte sent while another thread is sending on the same
  // socket, unless the workers take turns, so repeat the collision.
  uint64_t usual = bsts_prog_test_watchdog_ms;
  bsts_prog_test_watchdog_ms = 20000;
  _Bool prompt = 1;
  for (int round = 0; round < 10 && prompt; round++) {
    uint64_t start = uv_hrtime();
    prog_runner_wide_run(6);
    prompt = uv_hrtime() - start < UINT64_C(10000000000);
  }
  bsts_prog_test_watchdog_ms = usual;
  assert(prompt, "a worker's notification should deliver its result without the watchdog");
}

static atomic_int prog_runner_relay_calls;
// The waits that failed since a job last ran.
static atomic_int prog_runner_wait_streak;

// Wait for an owned child without asking it to stop.
static BValue prog_runner_await(BValue owned) {
  return bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_wait__fiber(owned, bsts_tag_value(0));
}

static BValue prog_runner_relay_thunk(BValue unit) {
  (void)unit;
  atomic_store(&prog_runner_wait_streak, 0);
  return bsts_integer_from_int(atomic_fetch_add(&prog_runner_relay_calls, 1));
}

static void test_compute_handoff_repeats(void) {
  // Each job of a chain is posted when the one before it is delivered,
  // which can be before or after its worker has gone back to sleep. Three
  // chains over two workers also take a job posted to a worker that is
  // still reporting the last one. Every post must wake its worker.
  enum { chains = 3, links = 2000 };
  assert(setenv("BOSATSU_WORKER_THREADS", "2", 1) == 0, "set the compute pool size");
  BValue compute = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_compute(
      alloc_boxed_pure_fn1(prog_runner_relay_thunk));
  BValue chain = bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
  for (int i = 0; i < links; i++) {
    chain = bsts_glob_Bosatsu_l_Prog_l_flat__map(compute, prog_runner_const(chain));
  }
  BValue prog = chain;
  for (int i = 1; i < chains; i++) {
    prog = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
        bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(chain),
        prog_runner_const(prog),
        alloc_boxed_pure_fn1(prog_runner_await),
        alloc_boxed_pure_fn2(prog_runner_keep_body));
  }
  atomic_store(&prog_runner_relay_calls, 0);
  BSTS_Prog_Test_Result result = prog_runner_run_target(prog);
  assert(unsetenv("BOSATSU_WORKER_THREADS") == 0, "clear the compute pool size");
  assert(!result.is_error, "chains of compute jobs should succeed");
  assert(atomic_load(&prog_runner_relay_calls) == chains * links, "every job of every chain should run once");
}

extern int (*bsts_prog_test_wait)(pthread_cond_t *, pthread_mutex_t *);
static atomic_int prog_runner_wait_calls;

// Before each real wait, return twice with no signal and three times with
// an error. The lock stays held, as it is after any return.
static int prog_runner_flaky_wait(pthread_cond_t *wake, pthread_mutex_t *lock) {
  int call = atomic_fetch_add(&prog_runner_wait_calls, 1) % 6;
  return call < 2 ? 0 : call < 5 ? EINVAL : pthread_cond_wait(wake, lock);
}

static int prog_runner_broken_wait(pthread_cond_t *wake, pthread_mutex_t *lock) {
  (void)wake;
  (void)lock;
  atomic_fetch_add(&prog_runner_wait_streak, 1);
  return EINVAL;
}

// Hold the loop until the worker has used up its failing waits, or for
// ten seconds if it never does. The worker keeps its lock from the last
// of them until it gives up, so a job posted after this cannot reach it.
static BValue prog_runner_broken_gate_effect(BValue arg) {
  for (int waited = 0; waited < 10000 && atomic_load(&prog_runner_wait_streak) < BSTS_PROG_WAIT_RETRIES; waited++) {
    usleep(1000);
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

// A chain of compute jobs on one worker. With `gated`, the loop reaches
// each next job only after the worker has failed every wait it retries.
static BSTS_Prog_Test_Result prog_runner_relay_run(
    int links, int (*wait)(pthread_cond_t *, pthread_mutex_t *), _Bool gated) {
  // One worker, so the returns it sees come in the hook's order.
  assert(setenv("BOSATSU_WORKER_THREADS", "1", 1) == 0, "set the compute pool size");
  BValue compute = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_compute(
      alloc_boxed_pure_fn1(prog_runner_relay_thunk));
  BValue gate = alloc_enum2(5, bsts_unit_value(), alloc_boxed_pure_fn1(prog_runner_broken_gate_effect));
  BValue chain = bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
  for (int i = 0; i < links; i++) {
    BValue rest = gated ? bsts_glob_Bosatsu_l_Prog_l_flat__map(gate, prog_runner_const(chain)) : chain;
    chain = bsts_glob_Bosatsu_l_Prog_l_flat__map(compute, prog_runner_const(rest));
  }
  atomic_store(&prog_runner_relay_calls, 0);
  atomic_store(&prog_runner_wait_calls, 0);
  atomic_store(&prog_runner_wait_streak, 0);
  bsts_prog_test_wait = wait;
  BSTS_Prog_Test_Result result = prog_runner_run_target(chain);
  bsts_prog_test_wait = NULL;
  assert(unsetenv("BOSATSU_WORKER_THREADS") == 0, "clear the compute pool size");
  return result;
}

static void test_compute_wait_returns(void) {
  // A wait may return with no signal, and Darwin can return an error from
  // one although nothing is wrong. Neither may run a job twice, skip one
  // or cost the pool its worker.
  enum { links = 100 };
  BSTS_Prog_Test_Result flaky = prog_runner_relay_run(links, prog_runner_flaky_wait, 0);
  assert(!flaky.is_error, "waits that return early or with an error should not fail the run");
  assert(atomic_load(&prog_runner_relay_calls) == links, "every job should run once despite early returns");
  assert(atomic_load(&prog_runner_wait_calls) >= 6, "the worker should have waited through the hook");

  // A wait that always fails must not spin. The worker gives up after
  // BSTS_PROG_WAIT_RETRIES failures in a row, and a compute job that then
  // has no worker fails the run. The first job runs if it is posted
  // before the worker gives up. The second is not reached until the
  // worker has.
  BSTS_Prog_Test_Result broken = prog_runner_relay_run(3, prog_runner_broken_wait, 1);
  assert(broken.is_error, "a compute pool whose worker cannot wait must fail the run");
  assert(atomic_load(&prog_runner_relay_calls) <= 1, "no job should run after the worker is lost");
  assert(atomic_load(&prog_runner_wait_streak) == BSTS_PROG_WAIT_RETRIES,
      "a failing wait should be retried a fixed number of times and no more");
}

static void test_canceled_stream_wait(void) {
  // A fiber parked on an empty pipe is canceled. Stopping its readiness
  // watcher is the cancellation, not a failed read.
  int fds[2];
  assert(pipe(fds) == 0, "create the silent pipe");
  int previous = dup(STDIN_FILENO);
  assert(previous >= 0 && dup2(fds[0], STDIN_FILENO) == STDIN_FILENO, "redirect test stdin");
  BValue reader = bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin(), bsts_integer_from_int(16));
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(reader),
          alloc_boxed_pure_fn1(prog_runner_cancel_after_nap),
          alloc_boxed_pure_fn1(prog_runner_stop),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  assert(dup2(previous, STDIN_FILENO) == STDIN_FILENO, "restore test stdin");
  close(previous);
  close(fds[0]);
  close(fds[1]);
  assert_prog_success_int(result, "0", "a canceled pipe read must end canceled, not as an IO error");
}

// Counts the iterations the loop makes between two steps of a program.
static uv_prepare_t stream_turn_watch;
static int stream_turns;

static void stream_turn_tick(uv_prepare_t *watch) {
  (void)watch;
  stream_turns++;
}

static int stream_turn_count_start(BSTS_Prog_Suspended *suspended) {
  assert(uv_prepare_init(bsts_Bosatsu_Prog_suspended_loop(suspended), &stream_turn_watch) == 0 &&
      uv_prepare_start(&stream_turn_watch, stream_turn_tick) == 0, "count the loop's iterations");
  stream_turns = 0;
  bsts_Bosatsu_Prog_suspended_success(suspended, bsts_unit_value());
  return 0;
}

static int stream_turn_count_stop(BSTS_Prog_Suspended *suspended) {
  uv_close((uv_handle_t *)&stream_turn_watch, NULL);
  bsts_Bosatsu_Prog_suspended_success(suspended, bsts_integer_from_int(stream_turns));
  return 0;
}

static BValue stream_turn_count_start_effect(BValue arg) {
  return bsts_Bosatsu_Prog_suspend(arg, stream_turn_count_start);
}

static BValue stream_turn_count_stop_effect(BValue arg) {
  return bsts_Bosatsu_Prog_suspend(arg, stream_turn_count_stop);
}

static BValue stream_ready_text;

static BValue stream_ready_after_read(BValue text) {
  stream_ready_text = text;
  // No flush goes to a worker. stdin is not writable, so its flush does
  // nothing. stdout's writes the byte the test left in stdio's buffer, from
  // this thread.
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_flush(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin()),
      prog_runner_const(bsts_glob_Bosatsu_l_Prog_l_flat__map(
          bsts_glob_Bosatsu_l_IO_l_Handle_l_flush(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout()),
          prog_runner_const(alloc_enum2(5, bsts_unit_value(), alloc_boxed_pure_fn1(stream_turn_count_stop_effect))))));
}

static void test_ready_stream_skips_the_loop(void) {
  // A stream that is ready is read, written or flushed inside the turn that
  // asks: no watcher and no iteration of the loop. The first use of stdin
  // and stdout finds out on a worker what each descriptor is. A program
  // makes a new handle each time it names one of them, and those learn it
  // from the run.
  int in[2];
  int out[2];
  assert(pipe(in) == 0 && pipe(out) == 0 && write(in[1], "xyz", 3) == 3, "create ready pipes");
  fflush(stdout);
  int saved_in = dup(STDIN_FILENO);
  int saved_out = dup(STDOUT_FILENO);
  assert(saved_in >= 0 && saved_out >= 0 && dup2(in[0], STDIN_FILENO) == STDIN_FILENO &&
      dup2(out[1], STDOUT_FILENO) == STDOUT_FILENO, "redirect the standard streams");
  // What trace or the test runner prints waits in stdio's buffer. The
  // program's own writes go past it, so this byte arrives after them, when
  // the program flushes.
  assert(fputc('!', stdout) == '!', "leave a byte in the buffer of stdout");

  BValue counted = bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(
          bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout(), bsts_string_from_utf8_bytes_static(5, "ready")),
      prog_runner_const(bsts_glob_Bosatsu_l_Prog_l_flat__map(
          bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(
              bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin(), bsts_integer_from_int(8)),
          alloc_boxed_pure_fn1(stream_ready_after_read))));
  BValue program = bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(
          bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout(), bsts_string_from_utf8_bytes_static(1, "a")),
      prog_runner_const(bsts_glob_Bosatsu_l_Prog_l_flat__map(
          bsts_glob_Bosatsu_l_IO_l_Handle_l_read__utf8(
              bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin(), bsts_integer_from_int(1)),
          prog_runner_const(bsts_glob_Bosatsu_l_Prog_l_flat__map(
              alloc_enum2(5, bsts_unit_value(), alloc_boxed_pure_fn1(stream_turn_count_start_effect)),
              prog_runner_const(counted))))));
  stream_ready_text = bsts_option_none();
  BSTS_Prog_Test_Result result = prog_runner_run_target(program);

  assert(dup2(saved_in, STDIN_FILENO) == STDIN_FILENO && dup2(saved_out, STDOUT_FILENO) == STDOUT_FILENO,
      "restore the standard streams");
  close(saved_in);
  close(saved_out);
  char written[16];
  assert(read(out[0], written, sizeof(written)) == 7 && memcmp(written, "aready!", 7) == 0,
      "both writes should reach the pipe in order, and then the flushed byte");
  assert((fcntl(out[1], F_GETFL) & O_NONBLOCK) == 0 && (fcntl(in[0], F_GETFL) & O_NONBLOCK) == 0,
      "asking a stream must leave its blocking mode as it was");
  close(in[0]);
  close(in[1]);
  close(out[0]);
  close(out[1]);
  assert_option_string_equals(stream_ready_text, "yz", "a read should take the bytes that were waiting");
  assert_prog_success_int(result, "0", "ready streams should be read, written and flushed without the loop turning");
}

typedef struct {
  int fd;
  size_t total;
  _Bool in_order;
} Stream_Drain;

static char stream_pattern(size_t index) {
  return (char)('a' + index % 26);
}

static void *stream_drain(void *arg) {
  Stream_Drain *drain = arg;
  char chunk[8192];
  ssize_t count;
  while ((count = read(drain->fd, chunk, sizeof(chunk))) > 0) {
    for (ssize_t i = 0; i < count; i++) {
      if (chunk[i] != stream_pattern(drain->total + (size_t)i)) drain->in_order = 0;
    }
    drain->total += (size_t)count;
  }
  return NULL;
}

static void test_stream_write_beyond_capacity(void) {
  // A write larger than the pipe holds has a prefix taken at once and the
  // rest sent as the reader makes room. Every byte must arrive once and in
  // order across the two paths.
  enum { payload_bytes = 1024 * 1024 };
  char *payload = malloc(payload_bytes);
  assert(payload != NULL, "allocate the stream payload");
  for (size_t i = 0; i < payload_bytes; i++) payload[i] = stream_pattern(i);
  int fds[2];
  assert(pipe(fds) == 0, "create the draining pipe");
  Stream_Drain drain = {fds[0], 0, 1};
  pthread_t reader;
  assert(pthread_create(&reader, NULL, stream_drain, &drain) == 0, "start the pipe reader");
  fflush(stdout);
  int saved = dup(STDOUT_FILENO);
  assert(saved >= 0 && dup2(fds[1], STDOUT_FILENO) == STDOUT_FILENO, "redirect test stdout");
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_IO_l_Handle_l_write__utf8(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_stdout(), bsts_string_from_utf8_bytes_copy(payload_bytes, payload)));
  assert(dup2(saved, STDOUT_FILENO) == STDOUT_FILENO, "restore test stdout");
  close(saved);
  close(fds[1]);
  assert(pthread_join(reader, NULL) == 0, "join the pipe reader");
  close(fds[0]);
  free(payload);
  (void)assert_prog_success(result, "a write beyond the pipe's capacity should finish");
  assert(drain.total == payload_bytes && drain.in_order, "every byte should arrive once and in order");
}

static BValue prog_runner_keep_settled(BValue body, BValue settled) {
  (void)body;
  return settled;
}

static BValue prog_runner_observe(BValue owned) {
  return bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_wait__fiber(owned, bsts_tag_value(0));
}

// A scope whose only child loses its wait. The child ends canceled and
// the scope reports that outcome as its own, as both does for a child
// that stopped without a value.
static BValue prog_runner_faulted_scope(BValue resource) {
  (void)resource;
  return bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(prog_runner_fault()),
      alloc_boxed_pure_fn1(prog_runner_observe),
      alloc_boxed_pure_fn1(prog_runner_stop),
      alloc_boxed_pure_fn2(prog_runner_keep_settled));
}

static BValue prog_runner_pure_unit(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue prog_runner_always_errored(BValue body, BValue settled) {
  (void)body;
  (void)settled;
  return alloc_enum1(1, bsts_integer_from_int(7));
}

static BValue prog_runner_always_succeeded(BValue body, BValue settled) {
  (void)body;
  (void)settled;
  return alloc_enum1(2, bsts_integer_from_int(7));
}

static BValue prog_runner_bump_compute_bump(BValue resource) {
  BValue bump = prog_runner_release(resource);
  BValue compute = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_compute(
      alloc_boxed_pure_fn1(prog_runner_compute_thunk));
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(bump,
      prog_runner_const(bsts_glob_Bosatsu_l_Prog_l_flat__map(compute, prog_runner_const(bump))));
}

static void test_runner_fault_in_release(void) {
  // A scope inside a release ends canceled because its child lost a wait.
  // The unwind must pass that release and still run the one outside it.
  prog_runner_releases = 0;
  BValue inner = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value()),
      alloc_boxed_pure_fn1(prog_runner_pure_unit),
      alloc_boxed_pure_fn1(prog_runner_faulted_scope),
      alloc_boxed_pure_fn2(prog_runner_keep_body));
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value()),
          prog_runner_const(inner),
          alloc_boxed_pure_fn1(prog_runner_release),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  assert(result.is_error, "a run that lost a wait under a release must fail");
  assert(prog_runner_releases == 1, "a canceled scope inside a release must not stop the outer release");

  // A release that stops its child is cut short, and an outer scope then
  // turns the outcome into an error. The fiber must still stop and join
  // the child before it finishes with that error.
  prog_runner_releases = 0;
  uint64_t start = uv_hrtime();
  BValue cut_short = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(prog_runner_guarded_sleep()),
      alloc_boxed_pure_fn1(prog_runner_nap),
      alloc_boxed_pure_fn1(prog_runner_fault_then_stop),
      alloc_boxed_pure_fn2(prog_runner_keep_body));
  result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value()),
          prog_runner_const(cut_short),
          alloc_boxed_pure_fn1(prog_runner_pure_unit),
          alloc_boxed_pure_fn2(prog_runner_always_errored)));
  assert(result.is_error, "a run that lost a wait must fail whatever its root raises");
  assert(prog_runner_releases == 1, "a fiber that ends with an error must still release its child");
  assert(uv_hrtime() - start < UINT64_C(30000000000), "a fiber must not finish before the child it owns");

  // The same in a child whose outer scope offers a value instead. The
  // unwind has begun, so the value is not delivered, and the child still
  // stops and joins the fiber it owns before the root sees its outcome.
  prog_runner_releases = 0;
  start = uv_hrtime();
  BValue with_value = bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value()),
      prog_runner_const(cut_short),
      alloc_boxed_pure_fn1(prog_runner_pure_unit),
      alloc_boxed_pure_fn2(prog_runner_always_succeeded));
  result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(with_value),
          alloc_boxed_pure_fn1(prog_runner_observe),
          alloc_boxed_pure_fn1(prog_runner_stop),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  assert(result.is_error, "a run whose child lost a wait in a release must fail");
  assert(prog_runner_releases == 1, "a child cut short in a release must still release its own child");
  assert(uv_hrtime() - start < UINT64_C(30000000000), "a child must not finish before the fiber it owns");

  // The pools stay in service for the releases of a failed run.
  prog_runner_releases = 0;
  int calls = atomic_load(&prog_runner_compute_calls);
  result = prog_runner_run_target(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value()),
          alloc_boxed_pure_fn1(prog_runner_fault_after_nap),
          alloc_boxed_pure_fn1(prog_runner_bump_compute_bump),
          alloc_boxed_pure_fn2(prog_runner_keep_body)));
  assert(result.is_error, "a run that lost a wait must fail after its release computes");
  assert(atomic_load(&prog_runner_compute_calls) == calls + 1, "a release may still compute after a fault");
  assert(prog_runner_releases == 2, "a release that computes after a fault must run to its end");
}
#endif

#if !defined(_WIN32)
// What a run owns (see "What a run owns" in the Prog concurrency design).
// These programs leak handles and children and check what the run does
// with them when it ends. The hook reports each signal, collection and
// close of a teardown in order. The descriptor table and waitpid then
// confirm that the reported action happened.
extern void (*bsts_core_test_teardown_event)(int event, long number);

enum { TEARDOWN_KILL, TEARDOWN_COLLECT, TEARDOWN_CLOSE };
enum { TEARDOWN_MAX_EVENTS = 16, TEARDOWN_FD_SCAN = 1024 };

typedef struct {
  int event;
  long number;
} Teardown_Event;

static Teardown_Event teardown_events[TEARDOWN_MAX_EVENTS];
static int teardown_event_count;

static void teardown_record(int event, long number) {
  assert(teardown_event_count < TEARDOWN_MAX_EVENTS, "teardown reported more events than any test expects");
  teardown_events[teardown_event_count].event = event;
  teardown_events[teardown_event_count].number = number;
  teardown_event_count++;
}

static void assert_teardown_events(const int *expected, int count, const char *message) {
  _Bool same = teardown_event_count == count;
  for (int i = 0; same && i < count; i++) {
    same = teardown_events[i].event == expected[i];
  }
  if (!same) {
    printf("%s\nteardown events (0 kill, 1 collect, 2 close):", message);
    for (int i = 0; i < teardown_event_count; i++) {
      printf(" %d(%ld)", teardown_events[i].event, teardown_events[i].number);
    }
    printf("\nexpected:");
    for (int i = 0; i < count; i++) {
      printf(" %d", expected[i]);
    }
    printf("\n");
    exit(1);
  }
}

static char teardown_dir[PATH_MAX];
static char teardown_path_a[PATH_MAX];
static char teardown_path_b[PATH_MAX];
static char teardown_gate_path[PATH_MAX];
static int teardown_fd_a;
static int teardown_fd_b;
static long teardown_pids[2];
static unsigned char teardown_open_before[TEARDOWN_FD_SCAN];
static int teardown_new_fd;
static _Bool teardown_received;

// The lowest descriptor of this process that is open on the file, or -1.
static int teardown_fd_on(const char *path) {
  struct stat want, got;
  if (stat(path, &want) != 0) {
    return -1;
  }
  for (int fd = 0; fd < TEARDOWN_FD_SCAN; fd++) {
    if (fstat(fd, &got) == 0 && got.st_dev == want.st_dev && got.st_ino == want.st_ino) {
      return fd;
    }
  }
  return -1;
}

static int teardown_open_count(void) {
  int count = 0;
  for (int fd = 0; fd < TEARDOWN_FD_SCAN; fd++) {
    count += fcntl(fd, F_GETFD) != -1;
  }
  return count;
}

// The child's status has been collected: it is no longer ours to wait for.
// A live child would answer 0 here and an uncollected one its pid.
static void assert_child_reaped(long pid, const char *message) {
  assert(pid > 0 && waitpid((pid_t)pid, NULL, WNOHANG) == -1 && errno == ECHILD, message);
}

static void teardown_reset(void) {
  io_core_test_unlink(teardown_path_a);
  io_core_test_unlink(teardown_path_b);
  teardown_event_count = 0;
  teardown_fd_a = -1;
  teardown_fd_b = -1;
  teardown_pids[0] = 0;
  teardown_pids[1] = 0;
  teardown_new_fd = -1;
  teardown_received = 0;
}

static BValue teardown_effect(BValue (*fn)(BValue), int arg) {
  return alloc_enum2(5, bsts_integer_from_int(arg), alloc_boxed_pure_fn1(fn));
}

static BValue teardown_then(BValue first, BValue second) {
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(first, prog_runner_const(second));
}

static BValue teardown_unit(void) {
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

// CreateNew with the default permissions: the file exists once the open ran.
static BValue teardown_open(const char *path) {
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
      io_core_path_value(path), alloc_enum1(5, alloc_enum0(0)));
}

static BValue teardown_note_fds(BValue arg) {
  teardown_fd_a = teardown_fd_on(teardown_path_a);
  teardown_fd_b = teardown_fd_on(teardown_path_b);
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static BValue teardown_snapshot(BValue arg) {
  for (int fd = 0; fd < TEARDOWN_FD_SCAN; fd++) {
    teardown_open_before[fd] = fcntl(fd, F_GETFD) != -1;
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

// The one descriptor opened since the snapshot.
static BValue teardown_note_new_fd(BValue arg) {
  for (int fd = 0; fd < TEARDOWN_FD_SCAN; fd++) {
    if (!teardown_open_before[fd] && fcntl(fd, F_GETFD) != -1) {
      assert(teardown_new_fd == -1, "the step should have opened a single descriptor");
      teardown_new_fd = fd;
    }
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

// A child that writes its pid to the gate and then sleeps for 30 seconds.
// A fifo blocks the child until the test reads the pid, so the pid is known
// while the child is certainly alive. The sleep is short enough that a run
// that waited for it instead of stopping it still ends, and fails the test.
static BValue teardown_spawn_sleeper(BValue stdio) {
  char script[PATH_MAX + 64];
  snprintf(script, sizeof(script), "echo $$ > '%s'; exec sleep 30", teardown_gate_path);
  return spawn_inherited(
      bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
      io_core_list_cons(bsts_string_from_utf8_bytes_static(2, "-c"),
          io_core_list_cons(bsts_string_from_utf8_bytes_copy(strlen(script), script), bsts_list_empty())),
      stdio);
}

static BValue teardown_read_pid(BValue index) {
  int gate = open(teardown_gate_path, O_RDONLY | O_NONBLOCK);
  assert(gate >= 0, "open the pid gate");
  char text[32];
  size_t used = 0;
  uint64_t deadline = uv_hrtime() + UINT64_C(10000000000);
  // The fifo reads as empty until the child opens it, and ends with the
  // newline of the pid.
  while (used == 0 || text[used - 1] != '\n') {
    assert(uv_hrtime() < deadline && used < sizeof(text) - 1, "the child should announce its pid");
    ssize_t got = read(gate, text + used, sizeof(text) - 1 - used);
    if (got > 0) {
      used += (size_t)got;
    }
    else {
      usleep(1000);
    }
  }
  close(gate);
  text[used] = '\0';
  teardown_pids[bsts_integer_to_int32(index)] = strtol(text, NULL, 10);
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue teardown_sleeper(int index, BValue stdio) {
  return teardown_then(teardown_spawn_sleeper(stdio), teardown_effect(teardown_read_pid, index));
}

static void test_teardown_closes_leaked_handle(void) {
  teardown_reset();
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      teardown_then(teardown_open(teardown_path_a), teardown_effect(teardown_note_fds, 0)));
  (void)assert_prog_success(result, "a run that leaks a handle still succeeds");
  assert(teardown_fd_a >= 0, "the handle should be open while the program runs");
  const int expected[] = {TEARDOWN_CLOSE};
  assert_teardown_events(expected, 1, "teardown should close the one leaked handle");
  assert(teardown_events[0].number == teardown_fd_a, "teardown should close the handle's own descriptor");
  assert(teardown_fd_on(teardown_path_a) == -1, "a leaked handle must be closed when the run returns");
}

static BValue teardown_take_number(BValue arg) {
  assert(teardown_fd_on(teardown_path_a) == -1, "close should release the descriptor at once");
  int other = open(teardown_path_b, O_WRONLY | O_CREAT, 0600);
  assert(other >= 0, "open the file that takes over the descriptor number");
  if (other != teardown_fd_a) {
    assert(dup2(other, teardown_fd_a) == teardown_fd_a, "take over the descriptor number");
    close(other);
  }
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static BValue teardown_close_then_reuse(BValue handle) {
  return teardown_then(teardown_effect(teardown_note_fds, 0),
      teardown_then(bsts_glob_Bosatsu_l_IO_l_Handle_l_close(handle), teardown_effect(teardown_take_number, 0)));
}

static void test_teardown_skips_closed_handle(void) {
  // The program closes its handle and the test then puts another file on
  // the same descriptor number. A second close at teardown would hit it.
  teardown_reset();
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_flat__map(
      teardown_open(teardown_path_a), alloc_boxed_pure_fn1(teardown_close_then_reuse)));
  (void)assert_prog_success(result, "a run that closed its handle succeeds");
  assert_teardown_events(NULL, 0, "teardown must not close a handle the program closed");
  assert(teardown_fd_a >= 0 && teardown_fd_on(teardown_path_b) == teardown_fd_a,
      "the reused descriptor number must still be open after the run");
  close(teardown_fd_a);
}

static void test_teardown_stops_leaked_child(void) {
  teardown_reset();
  uint64_t start = uv_hrtime();
  BSTS_Prog_Test_Result result = prog_runner_run_target(teardown_sleeper(0, io_core_null_stdio_config()));
  uint64_t elapsed = uv_hrtime() - start;
  (void)assert_prog_success(result, "a run that leaves a child running still succeeds");
  assert(elapsed < UINT64_C(10000000000), "a run must not wait for a child nobody waited for");
  const int expected[] = {TEARDOWN_KILL, TEARDOWN_COLLECT};
  assert_teardown_events(expected, 2, "teardown should kill and collect the leaked child");
  assert(teardown_events[0].number == teardown_pids[0] && teardown_events[1].number == teardown_pids[0],
      "teardown should signal and collect the child the program spawned");
  assert_child_reaped(teardown_pids[0], "a leaked child must be dead and reaped when the run returns");
}

static void test_teardown_ignores_collected_child(void) {
  teardown_reset();
  BSTS_Prog_Test_Result result = bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_spawn_wait_nonzero_test_fn));
  assert_prog_success_int(result, "7", "the program should collect its child's status itself");
  assert_teardown_events(NULL, 0, "teardown must not signal or collect a child the program waited for");
}

static BValue teardown_let_child_exit(BValue arg) {
  // A line on the gate lets the child run to its exit. The write end stays
  // open until then: a reader still blocked in its open of a fifo goes
  // back to sleep if the only writer has already left. Hold the loop
  // until the child is waitable without collecting it: the watcher cannot
  // tick meanwhile, so teardown finds a child that exited and nobody
  // collected.
  int gate = open(teardown_gate_path, O_WRONLY);
  assert(gate >= 0 && write(gate, "\n", 1) == 1, "release the child");
  siginfo_t info;
  uint64_t deadline = uv_hrtime() + UINT64_C(10000000000);
  for (;;) {
    info.si_pid = 0;
    int rc = waitid(P_ALL, 0, &info, WEXITED | WNOWAIT | WNOHANG);
    assert(rc == 0 || errno == EINTR, "look for the exited child");
    if (rc == 0 && info.si_pid != 0) {
      break;
    }
    assert(uv_hrtime() < deadline, "the child should exit once released");
    usleep(1000);
  }
  close(gate);
  teardown_pids[0] = (long)info.si_pid;
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static void test_teardown_collects_exited_child(void) {
  teardown_reset();
  char script[PATH_MAX + 32];
  snprintf(script, sizeof(script), "read line < '%s'", teardown_gate_path);
  BSTS_Prog_Test_Result result = prog_runner_run_target(teardown_then(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(7, "/bin/sh"),
          io_core_list_cons(bsts_string_from_utf8_bytes_static(2, "-c"),
              io_core_list_cons(bsts_string_from_utf8_bytes_copy(strlen(script), script), bsts_list_empty())),
          io_core_null_stdio_config()),
      teardown_effect(teardown_let_child_exit, 0)));
  (void)assert_prog_success(result, "a run whose child exited by itself succeeds");
  const int expected[] = {TEARDOWN_COLLECT};
  assert_teardown_events(expected, 1, "a child that has exited is only collected, never signaled");
  assert(teardown_events[0].number == teardown_pids[0], "teardown should collect the exited child");
  assert_child_reaped(teardown_pids[0], "an exited child must be reaped when the run returns");
}

static BValue teardown_receive(BValue handle) {
  (void)handle;
  teardown_received = 1;
  return teardown_unit();
}

static BValue teardown_cancel_after_cede(BValue owned) {
  // One cede lets the child submit its open. The cancel request then lands
  // in the same pass of the ready queue, before the loop can accept the
  // worker's result.
  return teardown_then(bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_cede(),
      bsts_glob_Bosatsu_l_Prog_l_flat__map(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_wait__fiber(owned, bsts_tag_value(1)),
          alloc_boxed_pure_fn1(prog_runner_outcome_variant)));
}

static BValue teardown_note_after_cancel(BValue variant) {
  teardown_fd_a = teardown_fd_on(teardown_path_a);
  return bsts_glob_Bosatsu_l_Prog_l_pure(variant);
}

static void test_teardown_owns_handle_of_canceled_fiber(void) {
  // The fiber is canceled while its open is with the IO worker. The open
  // still succeeds, nobody receives the handle, and the run owns it.
  teardown_reset();
  BValue child = bsts_glob_Bosatsu_l_Prog_l_flat__map(
      teardown_open(teardown_path_a), alloc_boxed_pure_fn1(teardown_receive));
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
          bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(child),
          alloc_boxed_pure_fn1(teardown_cancel_after_cede),
          alloc_boxed_pure_fn1(prog_runner_stop),
          alloc_boxed_pure_fn2(prog_runner_keep_body)),
      alloc_boxed_pure_fn1(teardown_note_after_cancel)));
  assert_prog_success_int(result, "0", "the fiber should end canceled");
  assert(!teardown_received, "a canceled fiber must not receive the handle");
  assert(io_core_test_path_exists(teardown_path_a), "the open should have run to completion");
  assert(teardown_fd_a >= 0, "the descriptor should outlive the fiber that asked for it");
  const int expected[] = {TEARDOWN_CLOSE};
  assert_teardown_events(expected, 1, "teardown should close the handle nobody received");
  assert(teardown_events[0].number == teardown_fd_a, "teardown should close the canceled fiber's descriptor");
  assert(teardown_fd_on(teardown_path_a) == -1, "a handle opened for a canceled fiber must be closed at run exit");
}

static void test_teardown_owns_child_of_canceled_fiber(void) {
  // The same for a launch: the child starts although the fiber that asked
  // for it is canceled, nobody receives the Process, and the run stops it.
  teardown_reset();
  BValue child = bsts_glob_Bosatsu_l_Prog_l_flat__map(
      spawn_inherited(
          bsts_string_from_utf8_bytes_static(10, "/bin/sleep"),
          bsts_list_cons(bsts_string_from_utf8_bytes_static(2, "30"), bsts_list_empty()),
          io_core_null_stdio_config()),
      alloc_boxed_pure_fn1(teardown_receive));
  uint64_t start = uv_hrtime();
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(child),
      alloc_boxed_pure_fn1(teardown_cancel_after_cede),
      alloc_boxed_pure_fn1(prog_runner_stop),
      alloc_boxed_pure_fn2(prog_runner_keep_body)));
  uint64_t elapsed = uv_hrtime() - start;
  assert_prog_success_int(result, "0", "the fiber should end canceled");
  assert(!teardown_received, "a canceled fiber must not receive the Process");
  assert(elapsed < UINT64_C(10000000000), "a run must not wait for a child launched for a canceled fiber");
  const int expected[] = {TEARDOWN_KILL, TEARDOWN_COLLECT};
  assert_teardown_events(expected, 2, "teardown should stop the child nobody received");
  assert(teardown_events[0].number == teardown_events[1].number, "the child is killed and collected");
  assert_child_reaped(teardown_events[0].number, "a child launched for a canceled fiber must be reaped at run exit");
}

static BValue teardown_break_newest(BValue arg) {
  teardown_fd_a = teardown_fd_on(teardown_path_a);
  teardown_fd_b = teardown_fd_on(teardown_path_b);
  assert(teardown_fd_b >= 0 && close(teardown_fd_b) == 0, "close the newest handle's descriptor behind the runtime");
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static void test_teardown_failure_fails_run(void) {
  // The newest handle's descriptor is already gone when teardown closes
  // it. That close fails first, and the older handle must still be closed.
  teardown_reset();
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      teardown_then(teardown_open(teardown_path_a),
          teardown_then(teardown_sleeper(0, io_core_null_stdio_config()),
              teardown_then(teardown_open(teardown_path_b), teardown_effect(teardown_break_newest, 0)))));
  assert(result.is_error, "a failed teardown close must fail a run whose root succeeded");
  const int expected[] = {TEARDOWN_KILL, TEARDOWN_COLLECT, TEARDOWN_CLOSE, TEARDOWN_CLOSE};
  assert_teardown_events(expected, 4, "a failed close must not skip the rest of the teardown");
  assert(teardown_events[2].number == teardown_fd_b && teardown_events[3].number == teardown_fd_a,
      "teardown should close the newest handle first");
  assert(teardown_fd_on(teardown_path_a) == -1, "the older handle must be closed after a newer close failed");
  assert_child_reaped(teardown_pids[0], "the child must be reaped in a teardown whose close fails");
}

static BValue teardown_steal_status(BValue arg) {
  pid_t pid = (pid_t)teardown_pids[0];
  assert(kill(pid, SIGKILL) == 0 && waitpid(pid, NULL, 0) == pid, "collect the child behind the runtime");
  return bsts_glob_Bosatsu_l_Prog_l_pure(arg);
}

static void test_teardown_wait_failure_fails_run(void) {
  // Something else collected the child, so the runtime's wait for it
  // fails. The leaked handle must still be closed.
  teardown_reset();
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      teardown_then(teardown_open(teardown_path_a),
          teardown_then(teardown_sleeper(0, io_core_null_stdio_config()),
              teardown_then(teardown_effect(teardown_note_fds, 0), teardown_effect(teardown_steal_status, 0)))));
  assert(result.is_error, "a failed wait at teardown must fail a run whose root succeeded");
  const int expected[] = {TEARDOWN_COLLECT, TEARDOWN_CLOSE};
  assert_teardown_events(expected, 2, "a failed wait must not skip the handles");
  assert(teardown_events[1].number == teardown_fd_a && teardown_fd_on(teardown_path_a) == -1,
      "the handle must be closed after a failed wait");
}

static BValue teardown_lend_and_leak(BValue handle) {
  // stdin is a Pipe whose parent end the program never closes, and stdout
  // is the program's own file handle, lent for the life of the child.
  return teardown_then(teardown_effect(teardown_snapshot, 0),
      teardown_then(
          teardown_sleeper(0, alloc_struct3(io_core_stdio_pipe(), io_core_stdio_use_handle(handle), alloc_enum0(2))),
          teardown_then(teardown_effect(teardown_note_new_fd, 0), teardown_effect(teardown_note_fds, 0))));
}

static void test_teardown_closes_pipe_and_lent_handle(void) {
  teardown_reset();
  int open_before = teardown_open_count();
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_flat__map(
      teardown_open(teardown_path_a), alloc_boxed_pure_fn1(teardown_lend_and_leak)));
  (void)assert_prog_success(result, "a run that leaks a pipe end and a lent handle succeeds");
  struct stat pipe_stat;
  assert(teardown_new_fd >= 0 && teardown_fd_a >= 0 && teardown_new_fd != teardown_fd_a,
      "the spawn should leave the parent end of the pipe open");
  // The child is collected before either close, which also ends the
  // borrow. The pipe end is the newer handle, so it closes first.
  const int expected[] = {TEARDOWN_KILL, TEARDOWN_COLLECT, TEARDOWN_CLOSE, TEARDOWN_CLOSE};
  assert_teardown_events(expected, 4, "teardown should collect the child before it closes any handle");
  assert(teardown_events[0].number == teardown_pids[0] && teardown_events[1].number == teardown_pids[0],
      "teardown should stop the borrowing child");
  assert(teardown_events[2].number == teardown_new_fd && teardown_events[3].number == teardown_fd_a,
      "teardown should close the pipe end and then the lent handle");
  assert(fstat(teardown_new_fd, &pipe_stat) == -1 && errno == EBADF, "a leaked pipe end must be closed at run exit");
  assert(teardown_fd_on(teardown_path_a) == -1, "a lent handle must be closed at run exit");
  assert(teardown_open_count() == open_before, "the run must not leave a descriptor open");
  assert_child_reaped(teardown_pids[0], "the borrowing child must be reaped");
}

static void test_teardown_order(void) {
  // Two children and two handles, interleaved. Children are killed in
  // spawn order and all collected before the handles close, newest first.
  teardown_reset();
  BSTS_Prog_Test_Result result = prog_runner_run_target(
      teardown_then(teardown_sleeper(0, io_core_null_stdio_config()),
          teardown_then(teardown_open(teardown_path_a),
              teardown_then(teardown_sleeper(1, io_core_null_stdio_config()),
                  teardown_then(teardown_open(teardown_path_b), teardown_effect(teardown_note_fds, 0))))));
  (void)assert_prog_success(result, "a run that leaks children and handles succeeds");
  const int expected[] = {TEARDOWN_KILL, TEARDOWN_KILL, TEARDOWN_COLLECT, TEARDOWN_COLLECT,
      TEARDOWN_CLOSE, TEARDOWN_CLOSE};
  assert_teardown_events(expected, 6, "teardown should stop every child before it closes a handle");
  assert(teardown_pids[0] != teardown_pids[1], "the two children are distinct");
  assert(teardown_events[0].number == teardown_pids[0] && teardown_events[1].number == teardown_pids[1],
      "teardown should kill the children in spawn order");
  assert(teardown_events[2].number == teardown_pids[0] && teardown_events[3].number == teardown_pids[1],
      "teardown should collect the children in spawn order");
  assert(teardown_events[4].number == teardown_fd_b && teardown_events[5].number == teardown_fd_a,
      "teardown should close the handles newest first");
  assert_child_reaped(teardown_pids[0], "the first child must be reaped");
  assert_child_reaped(teardown_pids[1], "the second child must be reaped");
}

static BValue teardown_leak_every_open(BValue dir) {
  BValue temp_dir = bsts_option_some(io_core_path_value(teardown_dir));
  return teardown_then(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__at(dir, io_core_path_value("at"), alloc_enum1(5, alloc_enum0(0))),
      teardown_then(bsts_glob_Bosatsu_l_IO_l_File_l_native__open__dir__at(dir, io_core_path_value(".")),
          teardown_then(
              bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file__follow(
                  io_core_path_value(teardown_path_b), alloc_enum1(5, alloc_enum0(0))),
              teardown_then(
                  bsts_glob_Bosatsu_l_IO_l_File_l_create__temp__file(temp_dir,
                      bsts_string_from_utf8_bytes_static(4, "temp"), bsts_string_from_utf8_bytes_static(0, "")),
                  teardown_open(teardown_path_a)))));
}

static void teardown_empty_dir(void) {
  DIR *dir = opendir(teardown_dir);
  assert(dir != NULL, "list the teardown fixture directory");
  struct dirent *entry;
  while ((entry = readdir(dir)) != NULL) {
    if (strcmp(entry->d_name, ".") != 0 && strcmp(entry->d_name, "..") != 0 && strcmp(entry->d_name, "gate") != 0) {
      assert(unlinkat(dirfd(dir), entry->d_name, 0) == 0, "remove a teardown fixture");
    }
  }
  closedir(dir);
}

static void test_teardown_owns_every_open(void) {
  // One handle from each operation that opens one.
  teardown_reset();
  int open_before = teardown_open_count();
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__dir(io_core_path_value(teardown_dir)),
      alloc_boxed_pure_fn1(teardown_leak_every_open)));
  (void)assert_prog_success(result, "a run that leaks one handle of each kind succeeds");
  const int expected[] = {TEARDOWN_CLOSE, TEARDOWN_CLOSE, TEARDOWN_CLOSE, TEARDOWN_CLOSE,
      TEARDOWN_CLOSE, TEARDOWN_CLOSE};
  assert_teardown_events(expected, 6, "every operation that opens a handle should register it with the run");
  assert(teardown_open_count() == open_before, "a run must close every kind of handle it opened");
  teardown_empty_dir();
}

static BValue teardown_leak_then_fault(BValue arg) {
  (void)arg;
  return teardown_then(teardown_sleeper(0, io_core_null_stdio_config()),
      teardown_then(teardown_effect(teardown_note_fds, 0), prog_runner_fault()));
}

static void test_teardown_after_runner_fault(void) {
  // The root loses a wait and unwinds as canceled. The run fails, and it
  // still stops the child and closes the handle.
  teardown_reset();
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_flat__map(
      teardown_open(teardown_path_a), alloc_boxed_pure_fn1(teardown_leak_then_fault)));
  assert(result.is_error, "a run that lost a wait must fail");
  const int expected[] = {TEARDOWN_KILL, TEARDOWN_COLLECT, TEARDOWN_CLOSE};
  assert_teardown_events(expected, 3, "teardown should run when the run ends in a runner fault");
  assert(teardown_events[2].number == teardown_fd_a && teardown_fd_on(teardown_path_a) == -1,
      "a faulted run must close its handles");
  assert_child_reaped(teardown_pids[0], "a faulted run must reap its children");
}

static BValue teardown_halt_after_cede(BValue owned) {
  // start outside an acquisition is a protocol fault, which halts the run
  // while the child fiber's request is still with the IO worker.
  (void)owned;
  return teardown_then(bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_cede(),
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(teardown_unit()));
}

static BSTS_Prog_Test_Result teardown_halt_during(BValue child) {
  return prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(child),
      alloc_boxed_pure_fn1(teardown_halt_after_cede),
      alloc_boxed_pure_fn1(prog_runner_stop),
      alloc_boxed_pure_fn2(prog_runner_keep_body)));
}

static void test_teardown_of_halted_run(void) {
  // A halted run steps no fiber again, but the loop still accepts what
  // the worker was doing. A launch accepted then has nobody to wait for
  // it, so the run stops the child instead of outliving it.
  teardown_reset();
  uint64_t start = uv_hrtime();
  BSTS_Prog_Test_Result result = teardown_halt_during(spawn_inherited(
      bsts_string_from_utf8_bytes_static(10, "/bin/sleep"),
      bsts_list_cons(bsts_string_from_utf8_bytes_static(2, "30"), bsts_list_empty()),
      io_core_null_stdio_config()));
  uint64_t elapsed = uv_hrtime() - start;
  assert(result.is_error, "a halted run must fail");
  assert(elapsed < UINT64_C(10000000000), "a halted run must not wait for a child launched as it halted");
  const int killed[] = {TEARDOWN_KILL, TEARDOWN_COLLECT};
  assert_teardown_events(killed, 2, "a halted run should stop a child whose launch it accepts late");
  assert(teardown_events[0].number == teardown_events[1].number, "the late child is killed and collected");
  assert_child_reaped(teardown_events[0].number, "a halted run must reap a child launched as it halted");

  // The same for an open: the handle is accepted after the halt and
  // closed when the loop has finished.
  teardown_reset();
  result = teardown_halt_during(teardown_open(teardown_path_a));
  assert(result.is_error, "a halted run must fail");
  assert(io_core_test_path_exists(teardown_path_a), "the open should have run to completion");
  const int closed[] = {TEARDOWN_CLOSE};
  assert_teardown_events(closed, 1, "a halted run should close a handle it accepts late");
  assert(teardown_fd_on(teardown_path_a) == -1, "a halted run must close its handles");
}

static BValue teardown_halt_behind_two(BValue owned) {
  (void)owned;
  return bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(teardown_sleeper(0, io_core_null_stdio_config())),
      alloc_boxed_pure_fn1(teardown_halt_after_cede),
      alloc_boxed_pure_fn1(prog_runner_stop),
      alloc_boxed_pure_fn2(prog_runner_keep_body));
}

static void test_teardown_of_halted_run_with_queued_launch(void) {
  // The one IO worker is held by an open that blocks on the fifo while a
  // launch waits in the queue behind it. The run halts, so the launch is
  // never started: its armed watcher must not keep the loop alive. The
  // writer holds the fifo open for a while, since a reader goes back to
  // sleep if the only writer has left before it wakes.
  teardown_reset();
  char command[PATH_MAX + 64];
  snprintf(command, sizeof(command), "(sleep 1; sleep 2 > '%s') > /dev/null 2>&1 &", teardown_gate_path);
  assert(system(command) == 0, "start the writer that releases the blocked open");
  int open_before = teardown_open_count();
  uint64_t start = uv_hrtime();
  BSTS_Prog_Test_Result result = prog_runner_run_target(bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(
      bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(
          bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(io_core_path_value(teardown_gate_path), alloc_enum0(0))),
      alloc_boxed_pure_fn1(teardown_halt_behind_two),
      alloc_boxed_pure_fn1(prog_runner_stop),
      alloc_boxed_pure_fn2(prog_runner_keep_body)));
  uint64_t elapsed = uv_hrtime() - start;
  assert(result.is_error, "a halted run must fail");
  assert(elapsed >= UINT64_C(500000000), "the open should have held the worker until the writer came");
  assert(elapsed < UINT64_C(10000000000), "a halted run must end once its worker returns");
  const int closed[] = {TEARDOWN_CLOSE};
  assert_teardown_events(closed, 1, "a halted run closes the late handle and never starts the queued launch");
  assert(teardown_open_count() == open_before, "the halted run must not leave a descriptor open");
}

static void test_run_teardown(void) {
  snprintf(teardown_dir, sizeof(teardown_dir), "/tmp/bosatsu-c-runtime-teardown-XXXXXX");
  assert(mkdtemp(teardown_dir) != NULL, "create the teardown fixture directory");
  snprintf(teardown_path_a, sizeof(teardown_path_a), "%s/a", teardown_dir);
  snprintf(teardown_path_b, sizeof(teardown_path_b), "%s/b", teardown_dir);
  snprintf(teardown_gate_path, sizeof(teardown_gate_path), "%s/gate", teardown_dir);
  assert(mkfifo(teardown_gate_path, 0600) == 0, "create the pid gate");
  bsts_core_test_teardown_event = teardown_record;

  test_teardown_closes_leaked_handle();
  test_teardown_skips_closed_handle();
  test_teardown_stops_leaked_child();
  test_teardown_ignores_collected_child();
  test_teardown_collects_exited_child();
  test_teardown_owns_handle_of_canceled_fiber();
  test_teardown_owns_child_of_canceled_fiber();
  test_teardown_failure_fails_run();
  test_teardown_wait_failure_fails_run();
  test_teardown_closes_pipe_and_lent_handle();
  test_teardown_order();
  test_teardown_owns_every_open();
  test_teardown_after_runner_fault();
  test_teardown_of_halted_run();
  test_teardown_of_halted_run_with_queued_launch();

  bsts_core_test_teardown_event = NULL;
  teardown_empty_dir();
  io_core_test_unlink(teardown_gate_path);
  io_core_test_rmdir(teardown_dir);
}
#endif

void test_prog_runner_loop(void) {
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(prog_runner_inline_test_fn)),
      "7", "Inline completion should resume on the loop and bound subsequent turns");

#if !defined(_WIN32)
  assert(pipe(prog_runner_worker_pipe) == 0, "create blocked worker test pipe");
  BSTS_Prog_Test_Result worker =
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(prog_runner_worker_test_fn));
  assert_string_equals(assert_prog_success(worker, "worker should resume after timer"),
      "worker result", "worker should keep the suspended request alive across collection");
  close(prog_runner_worker_pipe[0]);
  close(prog_runner_worker_pipe[1]);
  test_random_worker();
  test_file_worker_dispatch();
  test_compute_worker_startup();
  test_root_sleep();
  test_runner_fault_unwinds();
  test_withdrawn_wait_keeps_failure();
  test_child_fault_stops_root();
  test_canceled_compute_is_withdrawn();
  test_compute_worker_limit();
  test_compute_pool_size_from_env();
  test_compute_notification_delivers();
  test_compute_handoff_repeats();
  test_compute_wait_returns();
  test_canceled_stream_wait();
  test_ready_stream_skips_the_loop();
  test_stream_write_beyond_capacity();
  test_runner_fault_in_release();
#endif

  BValue pure_test = alloc_boxed_pure_fn1(prog_runner_pure_test_fn);
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(pure_test),
      "7",
      "Prog test pure result runs through libuv loop");
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(pure_test),
      "7",
      "Repeated Prog test runs use independent libuv loops");

  BValue raise_test = alloc_boxed_pure_fn1(prog_runner_raise_test_fn);
  assert_prog_error_string(
      bsts_Bosatsu_Prog_run_test(raise_test),
      "boom",
      "Prog test uncaught raise runs through libuv loop");

  BValue test_args_empty = alloc_boxed_pure_fn1(prog_runner_test_args_empty_fn);
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(test_args_empty),
      "8",
      "Prog test runner passes an empty argv list through the libuv loop");

  BValue flatmap_pure = alloc_boxed_pure_fn1(prog_runner_flatmap_after_pure_test_fn);
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(flatmap_pure),
      "5",
      "FlatMap after Pure preserves synchronous behavior through libuv loop");

  BValue flatmap_raise = alloc_boxed_pure_fn1(prog_runner_flatmap_after_raise_test_fn);
  assert_prog_error_string(
      bsts_Bosatsu_Prog_run_test(flatmap_raise),
      "error",
      "FlatMap after Raise skips continuations through libuv loop");

  BValue recover_raise = alloc_boxed_pure_fn1(prog_runner_recover_after_raise_test_fn);
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(recover_raise),
      "11",
      "Recover after Raise handles errors through libuv loop");

  BValue recover_pure = alloc_boxed_pure_fn1(prog_runner_recover_after_pure_test_fn);
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(recover_pure),
      "13",
      "Recover after Pure skips handlers through libuv loop");

  BValue sync_effect_success = alloc_boxed_pure_fn1(prog_runner_sync_effect_success_test_fn);
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(sync_effect_success),
      "42",
      "Synchronous Effect success still returns through the stepper");

  BValue sync_effect_recover = alloc_boxed_pure_fn1(prog_runner_sync_effect_recover_test_fn);
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(sync_effect_recover),
      "11",
      "Synchronous Effect raise still routes through recover");

  BValue async_success = alloc_boxed_pure_fn1(prog_runner_async_success_test_fn);
  int calls_before_async_success = prog_runner_async_effect_calls;
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(async_success),
      "41",
      "Suspended Effect success resumes captured flat_map continuation");
  assert(
      prog_runner_async_effect_calls == calls_before_async_success + 1,
      "Suspended Effect success should run one request per Prog invocation");

  BValue async_error_recover = alloc_boxed_pure_fn1(prog_runner_async_error_recover_test_fn);
  int calls_before_async_error = prog_runner_async_effect_calls;
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(async_error_recover),
      "11",
      "Suspended Effect error resumes through captured recover handler");
  assert(
      prog_runner_async_effect_calls == calls_before_async_error + 1,
      "Suspended Effect error should run one request per Prog invocation");

  int calls_before_async_repeat = prog_runner_async_effect_calls;
  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(async_success),
      "41",
      "Repeated suspended Prog tests use independent pending state");
  assert(
      prog_runner_async_effect_calls == calls_before_async_repeat + 1,
      "Repeated suspended Prog test should not reuse pending state");

  BValue async_start_fail = alloc_boxed_pure_fn1(prog_runner_async_start_fail_test_fn);
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(async_start_fail),
      5,
      "Suspended Effect start failure reports the original Prog, not the private Suspend tag");

  assert_prog_success_int(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(prog_runner_async_double_complete_test_fn)),
      "1",
      "A duplicate completion should preserve the first result");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(prog_runner_async_never_complete_test_fn)),
      5,
      "An abandoned suspension should report a runner failure");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(prog_runner_async_unref_test_fn)),
      5,
      "An unreferenced suspension should report a runner failure");

#if !defined(_WIN32)
  struct sigaction saved_pipe, saved_size, current;
  struct sigaction action = { .sa_handler = prog_runner_custom_signal };
  sigemptyset(&action.sa_mask);
  assert(sigaction(SIGPIPE, &action, &saved_pipe) == 0, "set custom SIGPIPE handler");
  action.sa_handler = SIG_DFL;
  assert(sigaction(SIGXFSZ, &action, &saved_size) == 0, "set default SIGXFSZ handler");
  (void)assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(prog_runner_signal_test_fn)),
      "Prog should scope write signal handling to the running loop");
  assert(sigaction(SIGPIPE, &saved_pipe, &current) == 0 && current.sa_handler == prog_runner_custom_signal,
      "Prog should leave the custom SIGPIPE handler intact");
  assert(sigaction(SIGXFSZ, &saved_size, &current) == 0 && current.sa_handler == SIG_DFL,
      "Prog should restore the default SIGXFSZ handler");
#endif

  BValue main_success = alloc_boxed_pure_fn1(prog_runner_main_success_fn);
  assert(
      bsts_Bosatsu_Prog_run_main(main_success, 0, NULL) == 3,
      "Prog main success returns integer exit code through libuv loop");

  BValue main_args = alloc_boxed_pure_fn1(prog_runner_main_args_fn);
  char *argv[] = { "bosatsu", "uv" };
  assert(
      bsts_Bosatsu_Prog_run_main(main_args, 2, argv) == 9,
      "Prog main passes argc/argv through the libuv loop");

  assert(
      bsts_Bosatsu_Prog_run_main(raise_test, 0, NULL) == 1,
      "Prog main uncaught raise returns exit code 1 through libuv loop");
}

// The UTF-8 automaton of Unicode Table 3-7, written out to check the shift-DFA
// in bosatsu_utf8_internal.h. T37_SYNC is T37_ACCEPT, except that it steps to
// itself on a continuation byte.
enum {
  T37_ACCEPT,
  // this many continuation bytes still to read, each in 80..bf
  T37_CONT1,
  T37_CONT2,
  T37_CONT3,
  // the byte after this lead byte has a narrower range
  T37_AFTER_E0,
  T37_AFTER_ED,
  T37_AFTER_F0,
  T37_AFTER_F4,
  T37_ERROR,
  T37_SYNC,
  T37_STATES
};

static int t37_step(int state, unsigned char b) {
  _Bool cont = b >= 0x80 && b <= 0xbf;
  switch (state) {
    case T37_SYNC:
      return cont ? T37_SYNC : t37_step(T37_ACCEPT, b);
    case T37_ACCEPT:
      if (b <= 0x7f) return T37_ACCEPT;
      if (b >= 0xc2 && b <= 0xdf) return T37_CONT1;
      if (b == 0xe0) return T37_AFTER_E0;
      if (b == 0xed) return T37_AFTER_ED;
      if (b >= 0xe1 && b <= 0xef) return T37_CONT2;
      if (b == 0xf0) return T37_AFTER_F0;
      if (b >= 0xf1 && b <= 0xf3) return T37_CONT3;
      if (b == 0xf4) return T37_AFTER_F4;
      return T37_ERROR;
    case T37_CONT1:
      return cont ? T37_ACCEPT : T37_ERROR;
    case T37_CONT2:
      return cont ? T37_CONT1 : T37_ERROR;
    case T37_CONT3:
      return cont ? T37_CONT2 : T37_ERROR;
    case T37_AFTER_E0:
      return (b >= 0xa0 && b <= 0xbf) ? T37_CONT1 : T37_ERROR;
    case T37_AFTER_ED:
      return (b >= 0x80 && b <= 0x9f) ? T37_CONT1 : T37_ERROR;
    case T37_AFTER_F0:
      return (b >= 0x90 && b <= 0xbf) ? T37_CONT2 : T37_ERROR;
    case T37_AFTER_F4:
      return (b >= 0x80 && b <= 0x8f) ? T37_CONT2 : T37_ERROR;
    default:
      return T37_ERROR;
  }
}

static _Bool t37_valid(const unsigned char* bytes, size_t len) {
  int state = T37_ACCEPT;
  for (size_t i = 0; i < len; i++) {
    state = t37_step(state, bytes[i]);
  }
  return state == T37_ACCEPT;
}

// Walk every pair of a shift-DFA state and a Table 3-7 state that one byte
// string leads to, from (ACCEPT, T37_ACCEPT) and from (SYNC, T37_SYNC). Each
// pair must agree on whether it is ACCEPT, SYNC, or an error. Every byte
// string leads to some pair walked, so from those two starts the automata
// agree on every byte string. This covers all 256 bytes from every state the
// validator can reach, error states included.
static void test_utf8_dfa_matches_table_3_7(void) {
  _Bool seen[32][T37_STATES];
  memset(seen, 0, sizeof(seen));
  uint32_t todo_dfa[32 * T37_STATES];
  int todo_t37[32 * T37_STATES];
  int todo = 0;
  todo_dfa[todo] = BSTS_UTF8_DFA_ACCEPT;
  todo_t37[todo++] = T37_ACCEPT;
  seen[BSTS_UTF8_DFA_ACCEPT][T37_ACCEPT] = 1;
  todo_dfa[todo] = BSTS_UTF8_DFA_SYNC;
  todo_t37[todo++] = T37_SYNC;
  seen[BSTS_UTF8_DFA_SYNC][T37_SYNC] = 1;
  int pairs = 0;
  while (todo > 0) {
    todo--;
    uint32_t dfa = todo_dfa[todo];
    int t37 = todo_t37[todo];
    pairs++;
    assert((dfa == BSTS_UTF8_DFA_ACCEPT) == (t37 == T37_ACCEPT), "utf8 dfa: ACCEPT must be Table 3-7's accept state");
    assert((dfa == BSTS_UTF8_DFA_SYNC) == (t37 == T37_SYNC), "utf8 dfa: SYNC must skip exactly the continuation bytes");
    assert(bsts_utf8_dfa_is_error(dfa) == (t37 == T37_ERROR), "utf8 dfa: errors must be Table 3-7's errors");
    for (int b = 0; b < 256; b++) {
      uint32_t next_dfa = bsts_utf8_dfa_step(dfa, (unsigned char)b) & 31;
      int next_t37 = t37_step(t37, (unsigned char)b);
      if (!seen[next_dfa][next_t37]) {
        seen[next_dfa][next_t37] = 1;
        todo_dfa[todo] = next_dfa;
        todo_t37[todo++] = next_t37;
      }
    }
  }
  // the 12 live states and at least one error state
  assert(pairs >= 13, "utf8 dfa: the walk should reach every live state");
}

typedef struct {
  const char* bytes;
  size_t len;
  _Bool valid;
} Utf8Case;

static const Utf8Case utf8_cases[] = {
  {"", 0, 1},
  {"\x00", 1, 1},
  {"\x7f", 1, 1},
  {"\xc2\x80", 2, 1},             // U+0080
  {"\xdf\xbf", 2, 1},             // U+07FF
  {"\xe0\xa0\x80", 3, 1},         // U+0800
  {"\xe1\x80\x80", 3, 1},         // U+1000
  {"\xed\x9f\xbf", 3, 1},         // U+D7FF
  {"\xee\x80\x80", 3, 1},         // U+E000
  {"\xef\xbf\xbf", 3, 1},         // U+FFFF
  {"\xf0\x90\x80\x80", 4, 1},     // U+10000
  {"\xf1\x80\x80\x80", 4, 1},     // U+40000
  {"\xf4\x8f\xbf\xbf", 4, 1},     // U+10FFFF
  {"\x80", 1, 0},                 // continuation byte with no lead byte
  {"\xbf", 1, 0},
  {"\xc0\x80", 2, 0},             // overlong U+0000
  {"\xc1\xbf", 2, 0},             // overlong U+007F
  {"\xe0\x9f\xbf", 3, 0},         // overlong U+07FF
  {"\xed\xa0\x80", 3, 0},         // surrogate U+D800
  {"\xed\xbf\xbf", 3, 0},         // surrogate U+DFFF
  {"\xf0\x8f\xbf\xbf", 4, 0},     // overlong U+FFFF
  {"\xf4\x90\x80\x80", 4, 0},     // U+110000
  {"\xf5\x80\x80\x80", 4, 0},
  {"\xfe", 1, 0},
  {"\xff", 1, 0},
  {"\xc2", 1, 0},                 // cut off
  {"\xe1\x80", 2, 0},
  {"\xf1\x80\x80", 3, 0},
  {"\xc2\x41", 2, 0},             // ASCII where a continuation byte belongs
  {"\xe1\x41\x80", 3, 0},
  {"\xf1\x80\x41\x80", 4, 0},
  {"\xc2\x80\x80", 3, 0},         // one continuation byte too many
  {"\xf0\x90\x80\x80\x80", 5, 0},
};

// the code points "a", U+00E9, U+4E2D, and U+1F642: one of each width
static const char* const utf8_filler[] = {"a", "\xc3\xa9", "\xe4\xb8\xad", "\xf0\x9f\x99\x82"};

static size_t utf8_append_filler(unsigned char* out, size_t code_points, _Bool ascii_only) {
  size_t len = 0;
  for (size_t i = 0; i < code_points; i++) {
    const char* cp = utf8_filler[ascii_only ? 0 : i % 4];
    size_t cp_len = strlen(cp);
    memcpy(out + len, cp, cp_len);
    len += cp_len;
  }
  return len;
}

static uint64_t utf8_test_rng = 0x9e3779b97f4a7c15ULL;

static uint64_t utf8_test_next(void) {
  utf8_test_rng ^= utf8_test_rng << 13;
  utf8_test_rng ^= utf8_test_rng >> 7;
  utf8_test_rng ^= utf8_test_rng << 17;
  return utf8_test_rng;
}

// Writes code points of random widths, up to 303 bytes, into buf, then
// overwrites up to 2 random bytes. Returns the length.
static size_t utf8_random_case(unsigned char* buf) {
  size_t target = (size_t)(utf8_test_next() % 300);
  size_t len = 0;
  while (len < target) {
    uint64_t r = utf8_test_next();
    int width = 1 + (int)(r % 4);
    int cp;
    if (width == 1) cp = (int)((r >> 8) % 0x80);
    else if (width == 2) cp = 0x80 + (int)((r >> 8) % (0x800 - 0x80));
    else if (width == 3) {
      cp = 0x800 + (int)((r >> 8) % (0x10000 - 0x800 - 0x800));
      if (cp >= 0xd800) cp += 0x800;
    }
    else cp = 0x10000 + (int)((r >> 8) % (0x110000 - 0x10000));
    len += (size_t)bsts_string_code_point_to_utf8(cp, (char*)(buf + len));
  }
  int writes = (int)(utf8_test_next() % 3);
  for (int w = 0; w < writes && len > 0; w++) {
    uint64_t r = utf8_test_next();
    buf[r % len] = (unsigned char)(r >> 32);
  }
  return len;
}

static void test_utf8_is_valid(void) {
  test_utf8_dfa_matches_table_3_7();

  size_t case_count = sizeof(utf8_cases) / sizeof(utf8_cases[0]);
  for (size_t c = 0; c < case_count; c++) {
    const Utf8Case* uc = &utf8_cases[c];
    assert(t37_valid((const unsigned char*)uc->bytes, uc->len) == uc->valid, "utf8 case: Table 3-7 automaton");
    assert(bsts_utf8_is_valid(uc->bytes, uc->len) == uc->valid, "utf8 case: bsts_utf8_is_valid");
  }

  // Put each case after 0..71 code points and before 0 or 37, so that it
  // lands at every offset of a 32-byte block, and in the ASCII fast path, the
  // two runs, their overlap, and the tail. Filler of mixed widths starts the
  // case in every state a block can start in.
  unsigned char buf[512];
  for (size_t c = 0; c < case_count; c++) {
    const Utf8Case* uc = &utf8_cases[c];
    for (int ascii_only = 0; ascii_only <= 1; ascii_only++) {
      for (size_t prefix = 0; prefix < 72; prefix++) {
        for (size_t suffix = 0; suffix <= 37; suffix += 37) {
          size_t len = utf8_append_filler(buf, prefix, ascii_only);
          memcpy(buf + len, uc->bytes, uc->len);
          len += uc->len;
          len += utf8_append_filler(buf + len, suffix, ascii_only);
          if (bsts_utf8_is_valid((const char*)buf, len) != uc->valid) {
            printf("utf8 case %zu after %zu code points (ascii_only=%d), before %zu\n", c, prefix, ascii_only, suffix);
            assert(0, "utf8 case inside filler: bsts_utf8_is_valid");
          }
        }
      }
    }
  }

  // A lead byte, at least one whole block of ASCII, then the continuation
  // bytes the lead byte asks for. The ASCII is an error inside a code point,
  // so the fast path must not skip it there.
  static const char* const leads[] = {"\xc2", "\xe1\x80", "\xf1\x80\x80"};
  for (size_t l = 0; l < sizeof(leads) / sizeof(leads[0]); l++) {
    size_t lead_len = strlen(leads[l]);
    for (size_t at = 0; at < 64; at++) {
      memset(buf, 'a', sizeof(buf));
      memcpy(buf + at, leads[l], lead_len);
      size_t len = at + lead_len + 64;
      buf[len++] = 0x80;
      assert(!bsts_utf8_is_valid((const char*)buf, len + 5), "utf8: ASCII inside a code point is an error");
    }
  }

  // Random cases compared with the Table 3-7 automaton. The seed is fixed so
  // a failure reproduces.
  for (int iter = 0; iter < 20000; iter++) {
    size_t len = utf8_random_case(buf);
    if (bsts_utf8_is_valid((const char*)buf, len) != t37_valid(buf, len)) {
      printf("utf8 random case %d, len %zu\n", iter, len);
      assert(0, "utf8 random case: bsts_utf8_is_valid should match Table 3-7");
    }
  }
}

// Table 3-7's answer for bsts_utf8_is_valid_prefix: the bytes are a valid
// prefix when the automaton never reaches T37_ERROR, and the complete part
// ends where it was last in T37_ACCEPT.
static _Bool t37_valid_prefix(const unsigned char* bytes, size_t len, size_t* complete_len) {
  int state = T37_ACCEPT;
  size_t last_accept = 0;
  for (size_t i = 0; i < len; i++) {
    state = t37_step(state, bytes[i]);
    if (state == T37_ACCEPT) last_accept = i + 1;
  }
  *complete_len = last_accept;
  return state != T37_ERROR;
}

static void assert_utf8_valid_prefix_matches_t37(const unsigned char* bytes, size_t len, const char* message) {
  size_t got_len = 0;
  size_t expected_len = 0;
  _Bool got = bsts_utf8_is_valid_prefix((const char*)bytes, len, &got_len);
  _Bool expected = t37_valid_prefix(bytes, len, &expected_len);
  if (got != expected || (got && got_len != expected_len)) {
    printf("len %zu: got %d with complete_len %zu, expected %d with complete_len %zu\n",
        len, got, got_len, expected, expected_len);
    assert(0, message);
  }
}

static void test_utf8_is_valid_prefix(void) {
  // One byte from each class in bosatsu_utf8_internal.h. Bytes in a class
  // step the DFA alike, and are all continuation bytes or all not, so these
  // strings take every path bsts_utf8_is_valid_prefix has on strings of up to
  // 6 bytes, including every way the last 3 bytes can end one code point and
  // start the next.
  static const unsigned char class_bytes[] = {
      0x41, 0x80, 0x90, 0xa0, 0xc0, 0xc2, 0xe0, 0xe1, 0xed, 0xf0, 0xf1, 0xf4};
  size_t class_count = sizeof(class_bytes);
  unsigned char buf[512];
  size_t digits[6];
  for (size_t len = 0; len <= 6; len++) {
    memset(digits, 0, sizeof(digits));
    while (1) {
      for (size_t i = 0; i < len; i++) buf[i] = class_bytes[digits[i]];
      assert_utf8_valid_prefix_matches_t37(buf, len, "utf8 valid prefix: every short string should match Table 3-7");
      // the next string, counting in base class_count
      size_t i = 0;
      while (i < len && ++digits[i] == class_count) {
        digits[i] = 0;
        i++;
      }
      if (i == len) break;
    }
  }

  // Random cases, whole and cut at a random length, which often ends inside a
  // code point. This puts the incomplete code point at every offset of the
  // block loop in bsts_utf8_is_valid.
  for (int iter = 0; iter < 20000; iter++) {
    size_t len = utf8_random_case(buf);
    size_t cut = (size_t)(utf8_test_next() % (len + 1));
    assert_utf8_valid_prefix_matches_t37(buf, len, "utf8 valid prefix: random case should match Table 3-7");
    assert_utf8_valid_prefix_matches_t37(buf, cut, "utf8 valid prefix: cut random case should match Table 3-7");
  }
}

// Whether in[0..k) is a prefix of one well-formed code point, by Table 3-7.
// Sets *whole when it is the whole code point.
static _Bool t37_code_point_prefix(const unsigned char* in, size_t k, _Bool* whole) {
  int state = T37_ACCEPT;
  for (size_t j = 0; j < k; j++) {
    // back in ACCEPT before byte j: a code point ended, and byte j is past it
    if (j > 0 && state == T37_ACCEPT) return 0;
    state = t37_step(state, in[j]);
    if (state == T37_ERROR) return 0;
  }
  *whole = (state == T37_ACCEPT);
  return 1;
}

// U+FFFD substitution of maximal subparts, from Unicode's definition and the
// Table 3-7 automaton rather than the shift-DFA: at each offset take the
// longest prefix of a well-formed code point (at most 4 bytes). Copy it when
// it is a whole code point, else write U+FFFD for it, or for one byte when it
// is empty. Returns the output length; out needs 3 * len bytes.
static size_t t37_lossy(const unsigned char* in, size_t len, unsigned char* out) {
  size_t out_len = 0;
  size_t i = 0;
  while (i < len) {
    size_t k = (len - i < 4) ? len - i : 4;
    _Bool whole = 0;
    while (k > 0 && !t37_code_point_prefix(in + i, k, &whole)) k--;
    if (k > 0 && whole) {
      memcpy(out + out_len, in + i, k);
      out_len += k;
      i += k;
    }
    else {
      memcpy(out + out_len, "\xef\xbf\xbd", 3);
      out_len += 3;
      i += (k > 0) ? k : 1;
    }
  }
  return out_len;
}

static void assert_utf8_lossy_matches_t37(const unsigned char* in, size_t len, const char* message) {
  unsigned char expected[3 * 512];
  size_t expected_len = t37_lossy(in, len, expected);
  BValue got = bsts_string_from_utf8_lossy(len, (const char*)in);
  BSTS_String_View view = bsts_string_view_ref(&got);
  if (view.len != expected_len || memcmp(view.bytes, expected, expected_len) != 0) {
    printf("input len %zu: got %zu bytes, expected %zu\n", len, view.len, expected_len);
    assert(0, message);
  }
  // a lossy String must hold to the invariant every String does
  assert(bsts_utf8_is_valid(view.bytes, view.len), "utf8 lossy: the result should be valid UTF-8");
  if (t37_valid(in, len)) {
    assert(view.len == len && memcmp(view.bytes, in, len) == 0, "utf8 lossy: valid input should come back unchanged");
  }
}

#define FFFD "\xef\xbf\xbd"
#define UTF8_LOSSY_CASE(in, out) {in, sizeof(in) - 1, out, sizeof(out) - 1}

typedef struct {
  const char* in;
  size_t in_len;
  const char* out;
  size_t out_len;
} Utf8LossyCase;

static const Utf8LossyCase utf8_lossy_cases[] = {
  // The examples in Unicode chapter 3.9, Tables 3-8 to 3-12
  UTF8_LOSSY_CASE("\x61\xf1\x80\x80\xe1\x80\xc2\x62\x80\x63\x80\xbf\x64",
      "a" FFFD FFFD FFFD "b" FFFD "c" FFFD FFFD "d"),
  UTF8_LOSSY_CASE("\xc0\xaf\xe0\x80\xbf\xf0\x81\x82\x41",
      FFFD FFFD FFFD FFFD FFFD FFFD FFFD FFFD "A"),
  UTF8_LOSSY_CASE("\xed\xa0\x80\xed\xbf\xbf\xed\xaf\x41",
      FFFD FFFD FFFD FFFD FFFD FFFD FFFD FFFD "A"),
  UTF8_LOSSY_CASE("\xf4\x91\x92\x93\xff\x41\x80\xbf\x42",
      FFFD FFFD FFFD FFFD FFFD "A" FFFD FFFD "B"),
  UTF8_LOSSY_CASE("\xe1\x80\xe2\xf0\x91\x92\xf1\xbf\x41",
      FFFD FFFD FFFD FFFD "A"),
  UTF8_LOSSY_CASE("", ""),
  UTF8_LOSSY_CASE("\xff", FFFD),
  // cut off at the end
  UTF8_LOSSY_CASE("\x61\x62\xf0\x9f\x99", "ab" FFFD),
  // one code point of each width
  UTF8_LOSSY_CASE("\x61\xc3\xa9\xe4\xb8\xad\xf0\x9f\x99\x82", "a\xc3\xa9\xe4\xb8\xad\xf0\x9f\x99\x82"),
  // longer than the 16 bytes a String holds inline, before and after
  UTF8_LOSSY_CASE("0123456789abcdef0123\xff", "0123456789abcdef0123" FFFD),
  UTF8_LOSSY_CASE("\xff\xfe\xfd\xfc\xfb\xfa", FFFD FFFD FFFD FFFD FFFD FFFD),
};

static void test_utf8_lossy(void) {
  size_t case_count = sizeof(utf8_lossy_cases) / sizeof(utf8_lossy_cases[0]);
  for (size_t c = 0; c < case_count; c++) {
    const Utf8LossyCase* lc = &utf8_lossy_cases[c];
    BValue got = bsts_string_from_utf8_lossy(lc->in_len, lc->in);
    assert_string_bytes(got, lc->out, lc->out_len, "utf8 lossy: Unicode's examples and edge cases");
    assert_utf8_lossy_matches_t37((const unsigned char*)lc->in, lc->in_len, "utf8 lossy case: should match Table 3-7");
  }

  // Every string of up to 5 bytes drawn from one byte of each class in
  // bosatsu_utf8_internal.h. Bytes in a class step the DFA alike, so these
  // take every path through the decoder, with each maximal subpart (at most 3
  // bytes) followed by each way the next code point can start.
  static const unsigned char class_bytes[] = {
      0x41, 0x80, 0x90, 0xa0, 0xc0, 0xc2, 0xe0, 0xe1, 0xed, 0xf0, 0xf1, 0xf4};
  size_t class_count = sizeof(class_bytes);
  unsigned char buf[512];
  size_t digits[5];
  for (size_t len = 0; len <= 5; len++) {
    memset(digits, 0, sizeof(digits));
    while (1) {
      for (size_t i = 0; i < len; i++) buf[i] = class_bytes[digits[i]];
      assert_utf8_lossy_matches_t37(buf, len, "utf8 lossy: every short string should match Table 3-7");
      // the next string, counting in base class_count
      size_t i = 0;
      while (i < len && ++digits[i] == class_count) {
        digits[i] = 0;
        i++;
      }
      if (i == len) break;
    }
  }

  // Random cases, mostly valid with a few bytes overwritten. The seed is
  // fixed so a failure reproduces.
  for (int iter = 0; iter < 20000; iter++) {
    size_t len = utf8_random_case(buf);
    assert_utf8_lossy_matches_t37(buf, len, "utf8 lossy: random case should match Table 3-7");
  }
}

#undef UTF8_LOSSY_CASE

// Strings made from bytes the OS hands us. IOError variant 13 is InvalidUtf8.
static const char os_bytes_env_name[] = "BOSATSU_C_RUNTIME_TEST_ENV_NOT_UTF8";
static char os_bytes_dir_path[PATH_MAX];
// a 2-byte code point 600 times, after an optional "a"
static char os_bytes_long_prefix[1 + 2 * 600 + 1];

static void assert_prog_error_context(
    BSTS_Prog_Test_Result result,
    unsigned char variant,
    const char* expected_context,
    const char* message) {
  assert_prog_error_variant(result, variant, message);
  assert_string_equals(get_enum_index(result.value, 0), expected_context, message);
}

static BValue os_bytes_get_env_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_get__env(
      bsts_string_from_utf8_bytes_static(sizeof(os_bytes_env_name) - 1, os_bytes_env_name));
}

static BValue os_bytes_list_dir_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_list__dir(io_core_path_value(os_bytes_dir_path));
}

static BValue os_nul_name_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_get__env(
      bsts_string_from_utf8_bytes_static(6, "HOME\0x"));
}

static BValue os_nul_path_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_native__stat(
      io_core_bytes_value((const uint8_t*)"/tmp\0x", 6));
}

static BValue os_bytes_long_prefix_test_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_File_l_create__temp__dir(
      bsts_option_some(io_core_path_value("/tmp")),
      bsts_string_from_utf8_bytes_copy(strlen(os_bytes_long_prefix), os_bytes_long_prefix));
}

// main for argv {"prog", "a F1 80 80 E1 80 C2 b"}: one U+FFFD for each
// maximal subpart, as in Unicode Table 3-8
static BValue os_bytes_main_fn(BValue args) {
  assert_string_equals(bsts_list_head(args), "prog", "run_main should pass argv[0] first");
  static const char replaced_arg[] = "a" FFFD FFFD FFFD "b";
  assert_string_bytes(
      bsts_list_head(bsts_list_tail(args)),
      replaced_arg,
      sizeof(replaced_arg) - 1,
      "run_main should replace argv bytes that are not UTF-8 with U+FFFD");
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(7));
}

static void test_os_bytes_not_utf8(void) {
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(os_nul_name_test_fn)),
      12, "get_env must reject an embedded NUL without truncating the name");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(os_nul_path_test_fn)),
      12, "stat must reject an embedded NUL without truncating the path");

  // get_env, with the value in its 256-byte stack buffer and on the heap.
  // 0xff never appears in UTF-8.
  static const char env_context[] = "get_env(BOSATSU_C_RUNTIME_TEST_ENV_NOT_UTF8): value is not UTF-8";
  assert_uv_ok(uv_os_setenv(os_bytes_env_name, "a\xff" "b"), "uv_os_setenv for a value that is not UTF-8 failed");
  assert_prog_error_context(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(os_bytes_get_env_test_fn)),
      13,
      env_context,
      "IO/Core get_env should raise InvalidUtf8 for a value that is not UTF-8");
  char long_value[301];
  memset(long_value, 'a', sizeof(long_value) - 2U);
  long_value[sizeof(long_value) - 2U] = (char)0xff;
  long_value[sizeof(long_value) - 1U] = '\0';
  assert_uv_ok(uv_os_setenv(os_bytes_env_name, long_value), "uv_os_setenv for a long value that is not UTF-8 failed");
  assert_prog_error_context(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(os_bytes_get_env_test_fn)),
      13,
      env_context,
      "IO/Core get_env should raise InvalidUtf8 for a long value that is not UTF-8");
  (void)uv_os_unsetenv(os_bytes_env_name);

  // list_dir over a directory holding a file whose name is not UTF-8. Some
  // file systems, such as APFS on macOS, refuse such names with EILSEQ.
  long pid = (long)uv_os_getpid();
  snprintf(os_bytes_dir_path, sizeof(os_bytes_dir_path), "/tmp/bosatsu-c-runtime-not-utf8-%ld", pid);
  char child_path[PATH_MAX];
  snprintf(child_path, sizeof(child_path), "%s/a\xff" "b", os_bytes_dir_path);
  io_core_test_mkdir(os_bytes_dir_path);
  errno = 0;
  FILE* child = fopen(child_path, "wb");
  if (child == NULL) {
    assert(errno == EILSEQ, "creating a file whose name is not UTF-8 should succeed or fail with EILSEQ");
    printf("skipping list_dir over a name that is not UTF-8: this file system refuses such names\n");
  }
  else {
    assert(fclose(child) == 0, "closing the file whose name is not UTF-8 should succeed");
    BValue listed = assert_prog_success(
        bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(os_bytes_list_dir_test_fn)),
        "list_dir must preserve a non-UTF-8 entry");
    const char* expected[] = { child_path };
    assert_path_list_equals(listed, expected, 1, "list_dir changed a filename byte");
    io_core_test_unlink(child_path);

    // The default temp directory can itself contain non-UTF-8 bytes.
    io_core_test_mkdir(child_path);
    const char* old_tmpdir = getenv("TMPDIR");
    char* saved_tmpdir = old_tmpdir ? strdup(old_tmpdir) : NULL;
    assert(old_tmpdir == NULL || saved_tmpdir != NULL, "saving TMPDIR should succeed");
    assert_uv_ok(uv_os_setenv("TMPDIR", child_path), "setting TMPDIR failed");
    (void)assert_prog_success(
        bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_create_temp_file_test_fn)),
        "create_temp_file should accept a non-UTF-8 TMPDIR");
    (void)assert_prog_success(
        bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_core_create_temp_dir_test_fn)),
        "create_temp_dir should accept a non-UTF-8 TMPDIR");
    assert(strncmp(io_core_file_temp_created_path, child_path, strlen(child_path)) == 0,
           "create_temp_file changed TMPDIR bytes");
    assert(strncmp(io_core_dir_temp_created_path, child_path, strlen(child_path)) == 0,
           "create_temp_dir changed TMPDIR bytes");
    if (saved_tmpdir) {
      assert_uv_ok(uv_os_setenv("TMPDIR", saved_tmpdir), "restoring TMPDIR failed");
      free(saved_tmpdir);
    }
    else {
      (void)uv_os_unsetenv("TMPDIR");
    }
    io_core_test_unlink(io_core_file_temp_created_path);
    io_core_test_rmdir(io_core_dir_temp_created_path);
    io_core_test_rmdir(child_path);
  }
  io_core_test_rmdir(os_bytes_dir_path);

  // An IOError context longer than the buffer it is formatted into is cut
  // off, here inside a prefix of 2-byte code points too long for a file name.
  // With and without a leading "a", the cut lands between the two bytes of a
  // code point for exactly one of the two.
  _Bool cut_inside[2];
  for (int lead = 0; lead <= 1; lead++) {
    size_t n = 0;
    if (lead) os_bytes_long_prefix[n++] = 'a';
    for (int k = 0; k < 600; k++) {
      os_bytes_long_prefix[n++] = (char)0xc3;
      os_bytes_long_prefix[n++] = (char)0xa9;
    }
    os_bytes_long_prefix[n] = '\0';
    BSTS_Prog_Test_Result result =
        bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(os_bytes_long_prefix_test_fn));
    assert(result.is_error, "IO/Core create_temp_dir with a 1200-byte prefix should fail");
    BValue context = get_enum_index(result.value, 0);
    BSTS_String_View view = bsts_string_view_ref(&context);
    assert(bsts_utf8_is_valid(view.bytes, view.len), "IO/Core error contexts should be UTF-8 after they are cut off");
    cut_inside[lead] = view.len >= 3 && memcmp(view.bytes + view.len - 3, FFFD, 3) == 0;
  }
  assert(cut_inside[0] != cut_inside[1], "IO/Core error context: one prefix should be cut inside a code point");

  char prog_name[] = "prog";
  char bad_arg[] = "a\xf1\x80\x80\xe1\x80\xc2" "b";
  char* fake_argv[] = {prog_name, bad_arg};
  assert(
      bsts_Bosatsu_Prog_run_main(alloc_boxed_pure_fn1(os_bytes_main_fn), 2, fake_argv) == 7,
      "run_main should run main over argv that is not UTF-8");
}

#undef FFFD

#if !defined(_WIN32)
static BValue io_system_working_dir_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_working__dir();
}

static BValue io_system_home_dir_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_home__dir();
}

static BValue io_system_hostname_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_hostname();
}

static BValue io_system_process_id_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_process__id();
}

static BValue io_system_available_parallelism_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_available__parallelism();
}

static BValue io_system_native_platform_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_System_l_native__platform();
}

static void assert_path_equals(BValue path, const char* expected, const char* message) {
  BSTS_Bytes got = bsts_bytes_view(&path);
  size_t len = strlen(expected);
  if (got.len != len || memcmp(got.data, expected, len) != 0) {
    printf("%s\nexpected: %s\ngot: %.*s\n", message, expected, (int)got.len, (const char*)got.data);
    exit(1);
  }
}

// home_dir's answer: Some(expected), or None when expected is NULL.
static void assert_home_dir(const char* expected, const char* message) {
  BSTS_Prog_Test_Result result =
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_system_home_dir_fn));
  if (expected == NULL) {
    assert_prog_success_option_none(result, message);
    return;
  }
  BValue home = assert_prog_success(result, message);
  if (!bsts_option_is_some(home)) {
    printf("%s\nexpected: Some(%s)\n", message, expected);
    exit(1);
  }
  assert_path_equals(bsts_option_get(home), expected, message);
}

static void test_io_system(void) {
  // working_dir is what getcwd reports, here and after a move.
  char start[4096];
  assert(getcwd(start, sizeof(start)) != NULL, "read the starting directory");
  assert_path_equals(
      assert_prog_success(
          bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_system_working_dir_fn)),
          "IO/System working_dir should succeed"),
      start,
      "IO/System working_dir should be the directory the process is in");

  char tmp[2048];
  size_t tmp_size = sizeof(tmp);
  assert_uv_ok(uv_os_tmpdir(tmp, &tmp_size), "read the temporary directory");
  char moved[4096];
  snprintf(moved, sizeof(moved), "%s/bosatsu-c-runtime-system-XXXXXX", tmp);
  assert(mkdtemp(moved) != NULL, "create the working directory fixture");
  assert(chdir(moved) == 0, "enter the working directory fixture");
  // The temporary directory can be a symlink, and getcwd names the target.
  char physical[4096];
  assert(getcwd(physical, sizeof(physical)) != NULL, "read the fixture directory");
  assert_path_equals(
      assert_prog_success(
          bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_system_working_dir_fn)),
          "IO/System working_dir should succeed after chdir"),
      physical,
      "IO/System working_dir should follow chdir");

  // 0 is NotFound.
  assert(rmdir(physical) == 0, "remove the directory the process is in");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_system_working_dir_fn)),
      0, "IO/System working_dir should raise NotFound in a removed directory");
  assert(chdir(start) == 0, "return to the starting directory");

  // home_dir is $HOME when that is an absolute path.
  char saved_home[4096];
  size_t saved_size = sizeof(saved_home);
  int had_home = uv_os_getenv("HOME", saved_home, &saved_size);
  assert(had_home == 0 || had_home == UV_ENOENT, "read $HOME before changing it");

  assert_uv_ok(uv_os_setenv("HOME", "/bosatsu/home"), "set $HOME");
  assert_home_dir("/bosatsu/home", "IO/System home_dir should be an absolute $HOME");
  assert_uv_ok(uv_os_setenv("HOME", "bosatsu/home"), "set a relative $HOME");
  assert_home_dir(NULL, "IO/System home_dir should be None for a relative $HOME");

  // A value that does not fit the 1024-byte stack buffer.
  char long_home[1501];
  memset(long_home, 'h', sizeof(long_home) - 1U);
  long_home[0] = '/';
  long_home[sizeof(long_home) - 1U] = '\0';
  assert_uv_ok(uv_os_setenv("HOME", long_home), "set a long $HOME");
  assert_home_dir(long_home, "IO/System home_dir should read a $HOME longer than the stack buffer");

  // An empty $HOME counts as unset: both give the account's directory, or
  // None when the account has no entry or a directory that is not absolute.
  struct passwd* account = getpwuid(geteuid());
  const char* account_home =
      (account != NULL && account->pw_dir != NULL && account->pw_dir[0] == '/') ? account->pw_dir : NULL;
  assert_uv_ok(uv_os_setenv("HOME", ""), "set an empty $HOME");
  assert_home_dir(account_home, "IO/System home_dir should use the account database for an empty $HOME");
  assert_uv_ok(uv_os_unsetenv("HOME"), "unset $HOME");
  assert_home_dir(account_home, "IO/System home_dir should use the account database without $HOME");

  if (had_home == 0) {
    assert_uv_ok(uv_os_setenv("HOME", saved_home), "restore $HOME");
  }

  char host[UV_MAXHOSTNAMESIZE];
  assert(gethostname(host, sizeof(host)) == 0, "read the host name");
  host[sizeof(host) - 1U] = '\0';
  BSTS_Prog_Test_Result hostname =
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_system_hostname_fn));
  if (bsts_utf8_is_valid(host, strlen(host))) {
    assert_string_equals(
        assert_prog_success(hostname, "IO/System hostname should succeed"),
        host,
        "IO/System hostname should be the host's name");
  } else {
    // 13 is InvalidUtf8.
    assert_prog_error_variant(hostname, 13, "IO/System hostname should raise InvalidUtf8 for a name that is not text");
  }

  BValue pid = assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_system_process_id_fn)),
      "IO/System process_id should succeed");
  assert(
      bsts_integer_cmp(pid, bsts_integer_from_int64((int64_t)getpid())) == 0,
      "IO/System process_id should be this process's id");

  BValue cpus = assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_system_available_parallelism_fn)),
      "IO/System available_parallelism should succeed");
  assert(
      bsts_integer_cmp(cpus, bsts_integer_from_int(1)) >= 0,
      "IO/System available_parallelism should be at least 1");
  assert(
      bsts_integer_cmp(cpus, bsts_integer_from_uint64(bsts_Bosatsu_Prog_available_cpus())) == 0,
      "IO/System available_parallelism should be the CPU count the compute pool is sized from");

  struct utsname names;
  assert(uname(&names) == 0, "read the host's names");
  BValue platform = assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_system_native_platform_fn)),
      "IO/System native_platform should succeed");
  assert_string_equals(
      get_struct_index(platform, 0), names.sysname,
      "IO/System native_platform should give uname's system name first");
  assert_string_equals(
      get_struct_index(platform, 1), names.machine,
      "IO/System native_platform should give uname's machine second");
}
#endif

#if !defined(_WIN32)
// Bosatsu/IO/Terminal asks about the descriptor a handle already has. Each
// case puts a descriptor in the place of stdin, which these tests never
// read, and asks about the stdin handle.
static BValue io_terminal_is_terminal_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Terminal_l_is__terminal(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin());
}

static BValue io_terminal_size_fn(BValue arg) {
  (void)arg;
  return bsts_glob_Bosatsu_l_IO_l_Terminal_l_terminal__size(bsts_glob_Bosatsu_l_IO_l_Handle_l_stdin());
}

// Returns what stdin was, or -1 when it was not open.
static int io_terminal_replace_stdin(int fd) {
  int saved = dup(STDIN_FILENO);
  assert(dup2(fd, STDIN_FILENO) == STDIN_FILENO, "put a descriptor in the place of stdin");
  return saved;
}

static void io_terminal_restore_stdin(int saved) {
  if (saved < 0) {
    close(STDIN_FILENO);
    return;
  }
  assert(dup2(saved, STDIN_FILENO) == STDIN_FILENO, "restore stdin");
  close(saved);
}

static void assert_stdin_is_terminal(_Bool expected, const char* message) {
  BValue terminal = assert_prog_success(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_terminal_is_terminal_fn)), message);
  assert(bsts_bool_value(terminal) == expected, message);
}

// terminal_size's answer for stdin: Some(TerminalSize(columns, rows)), or
// None when columns is 0.
static void assert_stdin_size(int columns, int rows, const char* message) {
  BSTS_Prog_Test_Result result =
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_terminal_size_fn));
  if (columns == 0) {
    assert_prog_success_option_none(result, message);
    return;
  }
  BValue size = assert_prog_success(result, message);
  assert(bsts_option_is_some(size), message);
  BValue fields = bsts_option_get(size);
  assert(bsts_integer_cmp(get_struct_index(fields, 0), bsts_integer_from_int(columns)) == 0, message);
  assert(bsts_integer_cmp(get_struct_index(fields, 1), bsts_integer_from_int(rows)) == 0, message);
}

static char io_terminal_file_path[256];

static BValue io_terminal_ask_closed_fn(BValue* slots, BValue arg) {
  (void)arg;
  return !bsts_bool_value(slots[1])
      ? bsts_glob_Bosatsu_l_IO_l_Terminal_l_is__terminal(slots[0])
      : bsts_glob_Bosatsu_l_IO_l_Terminal_l_terminal__size(slots[0]);
}

static BValue io_terminal_close_then_ask_fn(BValue* slots, BValue handle) {
  BValue next[2] = { handle, slots[0] };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_Handle_l_close(handle),
      alloc_closure1(2, next, io_terminal_ask_closed_fn));
}

// Open the fixture file, close the handle, then ask is_terminal of it for
// False and terminal_size for True.
static BValue io_terminal_closed_is_terminal_fn(BValue arg) {
  (void)arg;
  BValue slots[1] = { bsts_bool(0) };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_terminal_file_path), alloc_enum0(0)),
      alloc_closure1(1, slots, io_terminal_close_then_ask_fn));
}

static BValue io_terminal_closed_size_fn(BValue arg) {
  (void)arg;
  BValue slots[1] = { bsts_bool(1) };
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_glob_Bosatsu_l_IO_l_File_l_native__open__file(
          io_core_path_value(io_terminal_file_path), alloc_enum0(0)),
      alloc_closure1(1, slots, io_terminal_close_then_ask_fn));
}

static void test_io_terminal(void) {
  char tmp[200];
  size_t tmp_size = sizeof(tmp);
  assert_uv_ok(uv_os_tmpdir(tmp, &tmp_size), "read the temporary directory");
  snprintf(io_terminal_file_path, sizeof(io_terminal_file_path), "%s/bosatsu-c-runtime-terminal-XXXXXX", tmp);
  int file = mkstemp(io_terminal_file_path);
  assert(file >= 0, "create the terminal fixture file");

  // A regular file is not a terminal and has no size.
  int saved = io_terminal_replace_stdin(file);
  assert_stdin_is_terminal(0, "IO/Terminal is_terminal should be False for a regular file");
  assert_stdin_size(0, 0, "IO/Terminal terminal_size should be None for a regular file");
  io_terminal_restore_stdin(saved);
  close(file);

  // Neither end of a pipe is one.
  int ends[2];
  assert(pipe(ends) == 0, "create the terminal fixture pipe");
  for (int end = 0; end < 2; end++) {
    saved = io_terminal_replace_stdin(ends[end]);
    assert_stdin_is_terminal(0, "IO/Terminal is_terminal should be False for a pipe");
    assert_stdin_size(0, 0, "IO/Terminal terminal_size should be None for a pipe");
    io_terminal_restore_stdin(saved);
    close(ends[end]);
  }

  // 14 is BadFileDescriptor.
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_terminal_closed_is_terminal_fn)),
      14, "IO/Terminal is_terminal should raise BadFileDescriptor for a closed handle");
  assert_prog_error_variant(
      bsts_Bosatsu_Prog_run_test(alloc_boxed_pure_fn1(io_terminal_closed_size_fn)),
      14, "IO/Terminal terminal_size should raise BadFileDescriptor for a closed handle");
  io_core_test_unlink(io_terminal_file_path);

  // A terminal needs a pseudo-terminal, which a sandbox can refuse.
  // O_NOCTTY keeps it from becoming this process's controlling terminal.
  int master = posix_openpt(O_RDWR | O_NOCTTY);
  const char* name = NULL;
  if (master >= 0 && grantpt(master) == 0 && unlockpt(master) == 0) {
    name = ptsname(master);
  }
  int terminal = name != NULL ? open(name, O_RDWR | O_NOCTTY) : -1;
  if (terminal < 0) {
    printf("IO/Terminal: no pseudo-terminal here, skipping the terminal cases\n");
    if (master >= 0) close(master);
    return;
  }

  saved = io_terminal_replace_stdin(terminal);
  assert_stdin_is_terminal(1, "IO/Terminal is_terminal should be True for a terminal");

  struct winsize window;
  memset(&window, 0, sizeof(window));
  window.ws_col = 132;
  window.ws_row = 43;
  assert(ioctl(terminal, TIOCSWINSZ, &window) == 0, "set the size of the pseudo-terminal");
  assert_stdin_size(132, 43, "IO/Terminal terminal_size should be the columns and rows of the terminal");

  // The answer is read each time.
  window.ws_col = 80;
  window.ws_row = 24;
  assert(ioctl(terminal, TIOCSWINSZ, &window) == 0, "resize the pseudo-terminal");
  assert_stdin_size(80, 24, "IO/Terminal terminal_size should follow a resize");

  // A terminal that reports zero for either has no size.
  window.ws_col = 0;
  assert(ioctl(terminal, TIOCSWINSZ, &window) == 0, "clear the columns of the pseudo-terminal");
  assert_stdin_size(0, 0, "IO/Terminal terminal_size should be None for a terminal with no columns");
  window.ws_col = 80;
  window.ws_row = 0;
  assert(ioctl(terminal, TIOCSWINSZ, &window) == 0, "clear the rows of the pseudo-terminal");
  assert_stdin_size(0, 0, "IO/Terminal terminal_size should be None for a terminal with no rows");
  assert_stdin_is_terminal(1, "IO/Terminal is_terminal should be True for a terminal with no size");

  io_terminal_restore_stdin(saved);
  close(terminal);
  close(master);
}
#endif

int main(int argc, char** argv) {

  BSTS_GC_INIT();
  // before anything else allocates a cell: see the test
  test_finalizer_allocates_cells();
  test_runtime_enum_struct();
  test_single_boxed_variant_holds_any_word();
  test_cells_keep_their_fields();
  test_array_cells();
  test_closure_cells_start_zero();
#if !defined(_WIN32)
  test_cells_on_threads();
#endif
  test_gc_marks_with_one_thread();
  test_runtime_strings();
  test_bytes_to_string_keeps_buffer_alive();
  test_slices_keep_their_storage_alive();
#if !defined(_WIN32)
  test_strings_past_int_max();
#endif
  test_utf8_is_valid();
  test_utf8_is_valid_prefix();
  test_utf8_lossy();
  test_integer();
  test_integer_inc_dec();
  test_float64();
  test_int64();
  test_array_int64();
  test_array_single_element_updates();
  test_bytes_immediate();
  test_bytes_fixed_width();
  test_bytes_int64();
#if !defined(_WIN32)
  test_oversized_results_abort();
#endif
  test_prog_assoc();
  test_prog_runner_loop();
  test_io_core_uv_chunk_sizes();
  test_io_core_libuv_effects();
#if !defined(_WIN32)
  test_io_native_wait_withdrawal();
  test_run_teardown();
  test_io_system();
  test_io_terminal();
#endif
  test_os_bytes_not_utf8();
  printf("success\n");
  return 0;
}
