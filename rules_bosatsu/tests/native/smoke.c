/* Checks that @bosatsu_toolchains//:runtime links and runs: BDWGC collects,
 * also while other threads allocate, a libuv loop runs a timer and the
 * runtime does arithmetic and compares strings. Starts the way a generated
 * Bosatsu main does. */
#include <pthread.h>
#include <stdio.h>

#include "bosatsu_runtime.h"
#include "gc.h"
#include "uv.h"

/* The runtime's worker threads allocate. gc.h must see GC_THREADS in every
 * file that includes it, the generated C too, which gets its definitions
 * from the runtime target as this file does. */
#ifndef GC_THREADS
#error "the runtime target must give its dependents GC_THREADS"
#endif

static int failures = 0;

static void expect(int ok, const char *what) {
  if (!ok) {
    fprintf(stderr, "FAIL: %s\n", what);
    failures++;
  }
}

/* Allocate as the main thread does below, from a thread that registers
 * itself the way the runtime's workers do. */
static void *allocate_on_thread(void *ok) {
  struct GC_stack_base stack_base;
  int registration = GC_get_stack_base(&stack_base);
  if (registration == GC_SUCCESS) {
    registration = GC_register_my_thread(&stack_base);
  }
  if (registration != GC_SUCCESS && registration != GC_DUPLICATE) {
    return NULL;
  }
  void **live = GC_malloc(16 * sizeof(void *));
  for (int i = 0; i < 100000; i++) {
    live[i % 16] = GC_malloc(1024);
  }
  void *result = GC_size(live[15]) >= 1024 ? ok : NULL;
  if (registration == GC_SUCCESS) {
    GC_unregister_my_thread();
  }
  return result;
}

static int timer_fired = 0;

static void on_timer(uv_timer_t *timer) {
  timer_fired++;
  uv_close((uv_handle_t *)timer, NULL);
}

int main(void) {
  /* GC_init and not the runtime's bsts_gc_init: this builds against the
   * catalog's runtime, and a release in the catalog may not have it. */
  GC_init();
  init_statics();

  /* Allocate about 100 MiB while only 16 KiB stay live. A collector that
   * frees nothing, say from a bad root or thread configuration, grows the
   * heap to hold all of it. */
  void **live = GC_malloc(16 * sizeof(void *));
  for (int i = 0; i < 100000; i++) {
    live[i % 16] = GC_malloc(1024);
  }
  GC_gcollect();
  expect(GC_get_heap_size() < 32 * 1024 * 1024, "BDWGC reclaimed garbage");
  expect(GC_size(live[15]) >= 1024, "a live object survived collection");

  /* Four threads allocate about 100 MiB each while this one collects. */
  enum { thread_count = 4 };
  pthread_t threads[thread_count];
  int started = 0;
  GC_allow_register_threads();
  for (int i = 0; i < thread_count; i++) {
    if (pthread_create(&threads[i], NULL, allocate_on_thread, &failures) == 0) {
      started++;
    }
  }
  expect(started == thread_count, "every allocating thread started");
  for (int i = 0; i < 50; i++) {
    live[i % 16] = GC_malloc(1024);
    GC_gcollect();
  }
  for (int i = 0; i < started; i++) {
    void *result = NULL;
    expect(pthread_join(threads[i], &result) == 0 && result == &failures,
           "a thread allocated while another collected");
  }
  expect(GC_get_heap_size() < 128 * 1024 * 1024, "BDWGC reclaimed the threads' garbage");

  uv_loop_t loop;
  uv_timer_t timer;
  expect(uv_loop_init(&loop) == 0, "uv_loop_init succeeded");
  uv_timer_init(&loop, &timer);
  uv_timer_start(&timer, on_timer, 0, 0);
  uv_run(&loop, UV_RUN_DEFAULT);
  expect(timer_fired == 1, "the libuv timer fired once");
  expect(uv_loop_close(&loop) == 0, "uv_loop_close succeeded");

  BValue sum = bsts_integer_add(bsts_integer_from_int(40), bsts_integer_from_int(2));
  expect(bsts_integer_to_int32(sum) == 42, "40 + 2 is 42");
  expect(bsts_string_equals(bsts_string_from_utf8_bytes_static(5, "hello"),
                            bsts_string_from_utf8_bytes_static(5, "hello")),
         "equal strings compare equal");

  if (failures == 0) {
    printf("native smoke test passed\n");
  }
  return failures == 0 ? 0 : 1;
}
