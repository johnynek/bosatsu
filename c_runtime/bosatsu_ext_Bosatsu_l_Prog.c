#include "bosatsu_ext_Bosatsu_l_Prog.h"
#include "bosatsu_ext_Bosatsu_l_Prog_internal.h"

// Register the IO thread explicitly so startup errors can be reported.
#define GC_NO_THREAD_REDIRECTS
#include <gc.h>
#if !defined(_WIN32)
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <sys/socket.h>
#include <unistd.h>
#endif
#include <stdio.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <string.h>
#include <uv.h>

/*
# Prog is an ADT with the following values:
# Pure(a) => (0, a)
# Raise(e) => (1, e)
# FlatMap(p, f) => (2, p, f)
# Recover(p, f) => (3, p, f)
# ApplyFix(a, f) => (4, a, f)
# Effect(arg: BValue, f: BValue => BValue) => (5, arg, f)
#
# The C runtime also reserves a private effect-result tag:
# Suspend(suspend_request, request) => (6, suspend_request, request)
# where suspend_request holds a private C callback that publishes
# exactly one completion for request. Generated Bosatsu code should not
# construct this tag directly.
*/

typedef struct {
  _Atomic BValue value;
} BSTS_Prog_Var;

typedef enum {
  BSTS_PROG_READY,
  BSTS_PROG_RUNNING,
  BSTS_PROG_WAITING,
  BSTS_PROG_FINISHED
} BSTS_Prog_Fiber_State;

typedef struct BSTS_Prog_Runtime BSTS_Prog_Runtime;

/*
 * The loop is the sole writer of a fiber's program, stack and wait token.
 * An effect can park the fiber with its stack intact, and a matching
 * completion makes it eligible for another turn. See ProgRoot.tla in
 * docs/design/prog-concurrency for Start, Direct, Check and Resume.
 * Its Continuation invariant checks token matching, ordered delivery,
 * and that even an inline completion cannot re-enter its starter.
 */
typedef struct {
  BValue prog;
  BValue stack;
  BSTS_Prog_Suspended *waiting; // roots the native request until publication
  BSTS_Prog_Fiber_State state;
} BSTS_Prog_Fiber;

struct BSTS_Prog_Suspended {
  BSTS_Prog_Runtime *runtime;
  BSTS_Prog_Fiber *fiber;
  BValue request;
  BSTS_Prog_Cancel_Wait cancel;
};

#if !defined(_WIN32)
typedef struct {
  BSTS_Prog_Suspended *suspended;
  BValue (*work)(BValue);
  BValue (*error)(int);
  void (*complete)(BSTS_Prog_Suspended *, BValue);
  BValue result;
  atomic_bool done; // publishes result before the worker gives up the request
} BSTS_Prog_IO_Request;

typedef struct {
  uv_poll_t poll;
  uv_timer_t watchdog;
  uv_os_sock_t sockets[2];
  pthread_t thread;
  _Atomic(BSTS_Prog_IO_Request *) request;
  atomic_int failure;
  int init_status;
  _Bool initialized;
} BSTS_Prog_IO;
#endif

typedef struct {
  BValue request;
  BSTS_Prog_Suspend_Start start;
} BSTS_Prog_Suspend_Request;

BValue ___bsts_g_Bosatsu_l_Prog_l_pure(BValue a)
{
  return alloc_enum1(0, a);
}

BValue ___bsts_g_Bosatsu_l_Prog_l_raise__error(BValue a)
{
  return alloc_enum1(1, a);
}

BValue ___bsts_g_Bosatsu_l_Prog_l_apply__fix(BValue a, BValue f)
{
  return alloc_enum2(4, a, f);
}

static BValue bsts_prog_flat_map_assoc_closure(BValue *slots, BValue a)
{
  return ___bsts_g_Bosatsu_l_Prog_l_flat__map(call_fn1(slots[0], a), slots[1]);
}

BValue ___bsts_g_Bosatsu_l_Prog_l_flat__map(BValue p, BValue f)
{
  if (get_variant(p) == 2)
  {
    BValue captures[2] = {get_enum_index(p, 1), f};
    BValue combined = alloc_closure1(2, captures, bsts_prog_flat_map_assoc_closure);
    return alloc_enum2(2, get_enum_index(p, 0), combined);
  }
  return alloc_enum2(2, p, f);
}

static BValue bsts_prog_recover_assoc_closure(BValue *slots, BValue a)
{
  return ___bsts_g_Bosatsu_l_Prog_l_recover(call_fn1(slots[0], a), slots[1]);
}

BValue ___bsts_g_Bosatsu_l_Prog_l_recover(BValue p, BValue f)
{
  if (get_variant(p) == 3)
  {
    BValue captures[2] = {get_enum_index(p, 1), f};
    BValue combined = alloc_closure1(2, captures, bsts_prog_recover_assoc_closure);
    return alloc_enum2(3, get_enum_index(p, 0), combined);
  }
  return alloc_enum2(3, p, f);
}

static BValue bsts_prog_effect1(BValue a, BValue (*fn)(BValue))
{
  return alloc_enum2(5, a, alloc_boxed_pure_fn1(fn));
}

static BValue bsts_prog_effect2(BValue a, BValue b, BValue (*fn)(BValue))
{
  return alloc_enum2(5, alloc_struct2(a, b), alloc_boxed_pure_fn1(fn));
}

BValue bsts_Bosatsu_Prog_suspend(BValue request, BSTS_Prog_Suspend_Start start)
{
  BSTS_Prog_Suspend_Request *suspend_request =
      (BSTS_Prog_Suspend_Request *)GC_malloc(sizeof(BSTS_Prog_Suspend_Request));
  if (suspend_request == NULL)
  {
    perror("GC_malloc failure in bsts_Bosatsu_Prog_suspend");
    abort();
  }

  suspend_request->request = request;
  suspend_request->start = start;
  return alloc_enum2(6, BSTS_VALUE_FROM_PTR(suspend_request), request);
}

static BSTS_Prog_Var *bsts_prog_unbox_var(BValue var_value)
{
  return BSTS_PTR(BSTS_Prog_Var, var_value);
}

static BValue bsts_prog_new_var_effect(BValue initial)
{
  BSTS_Prog_Var *cell = (BSTS_Prog_Var *)GC_malloc(sizeof(BSTS_Prog_Var));
  if (cell == NULL)
  {
    perror("GC_malloc failure in bsts_prog_new_var_effect");
    abort();
  }

  atomic_init(&cell->value, initial);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(BSTS_VALUE_FROM_PTR(cell));
}

static BValue bsts_prog_var_get_effect(BValue var_value)
{
  BSTS_Prog_Var *cell = bsts_prog_unbox_var(var_value);
  BValue current = atomic_load_explicit(&cell->value, memory_order_acquire);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(current);
}

static BValue bsts_prog_var_set_effect(BValue pair)
{
  BValue var_value = get_struct_index(pair, 0);
  BValue next_value = get_struct_index(pair, 1);
  BSTS_Prog_Var *cell = bsts_prog_unbox_var(var_value);
  atomic_store_explicit(&cell->value, next_value, memory_order_release);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_prog_var_swap_effect(BValue pair)
{
  BValue var_value = get_struct_index(pair, 0);
  BValue next_value = get_struct_index(pair, 1);
  BSTS_Prog_Var *cell = bsts_prog_unbox_var(var_value);
  BValue current = atomic_exchange_explicit(&cell->value, next_value, memory_order_acq_rel);
  return ___bsts_g_Bosatsu_l_Prog_l_pure(current);
}

static BValue bsts_prog_var_update_effect(BValue pair)
{
  BValue var_value = get_struct_index(pair, 0);
  BValue fn = get_struct_index(pair, 1);
  BSTS_Prog_Var *cell = bsts_prog_unbox_var(var_value);

  while (1)
  {
    BValue current = atomic_load_explicit(&cell->value, memory_order_acquire);
    BValue update_result = call_fn1(fn, current);
    BValue next_value = get_struct_index(update_result, 0);
    BValue result = get_struct_index(update_result, 1);
    BValue expected = current;
    // Weak CAS may retry even without contention, so fn may be re-run.
    if (atomic_compare_exchange_weak_explicit(
            &cell->value,
            &expected,
            next_value,
            memory_order_acq_rel,
            memory_order_acquire))
    {
      return ___bsts_g_Bosatsu_l_Prog_l_pure(result);
    }
  }
}

BValue ___bsts_g_Bosatsu_l_Prog_l_new__var(BValue a)
{
  return bsts_prog_effect1(a, bsts_prog_new_var_effect);
}

BValue ___bsts_g_Bosatsu_l_Prog_l_get(BValue a)
{
  return bsts_prog_effect1(a, bsts_prog_var_get_effect);
}

BValue ___bsts_g_Bosatsu_l_Prog_l_set(BValue a, BValue b)
{
  return bsts_prog_effect2(a, b, bsts_prog_var_set_effect);
}

BValue ___bsts_g_Bosatsu_l_Prog_l_swap(BValue a, BValue b)
{
  return bsts_prog_effect2(a, b, bsts_prog_var_swap_effect);
}

BValue ___bsts_g_Bosatsu_l_Prog_l_update(BValue a, BValue b)
{
  return bsts_prog_effect2(a, b, bsts_prog_var_update_effect);
}

static volatile BValue bsts_prog_observe_sink = (BValue)0;

static BValue bsts_prog_observe_effect(BValue arg)
{
  bsts_prog_observe_sink = arg;
  bsts_prog_observe_sink = bsts_unit_value();
  return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

BValue ___bsts_g_Bosatsu_l_Prog_l_observe(BValue a)
{
  return bsts_prog_effect1(a, bsts_prog_observe_effect);
}

BValue bsts_prog_step_fix_closure(BValue *slots, BValue a)
{
  return ___bsts_g_Bosatsu_l_Prog_l_apply__fix(a, slots[0]);
}

BValue bsts_prog_step_fix(BValue arg, BValue fixfn)
{
  /*
  # this is just apply_fix(a, fixfn)
  fixed = lambda a: (4, a, fixfn)
  return fixfn(fixed)(arg)
  */
  BValue captures[1] = {fixfn};
  BValue fixed = alloc_closure1(1, captures, bsts_prog_step_fix_closure);
  BValue ap1 = call_fn1(fixfn, fixed);
  return call_fn1(ap1, arg);
}

static BSTS_Prog_Test_Result bsts_prog_result(_Bool is_error, BValue value)
{
  BSTS_Prog_Test_Result result = { is_error, value };
  return result;
}

struct BSTS_Prog_Runtime {
  uv_loop_t loop;
  uv_idle_t ready;
  BSTS_Prog_Fiber root;
  BSTS_Prog_Test_Result result;
  int runtime_status;
  void *io_state; // roots run-local standard-handle state until the loop closes
#if !defined(_WIN32)
  BSTS_Prog_IO io;
#endif
};

static void bsts_prog_close_handle(uv_handle_t *handle, void *arg)
{
  (void)arg;
  if (!uv_is_closing(handle))
  {
    uv_close(handle, NULL);
  }
}

static int bsts_prog_close_loop(BSTS_Prog_Runtime *runtime)
{
  int close_result = uv_loop_close(&runtime->loop);
  while (close_result == UV_EBUSY)
  {
    uv_walk(&runtime->loop, bsts_prog_close_handle, NULL);
    int run_result = uv_run(&runtime->loop, UV_RUN_DEFAULT);
    if (run_result != 0)
    {
      fprintf(stderr, "bosatsu Prog execution fault: uv_run during loop close returned %d\n", run_result);
      return UV_EBUSY;
    }
    close_result = uv_loop_close(&runtime->loop);
  }

  if (close_result != 0)
  {
    fprintf(stderr, "bosatsu Prog execution fault: uv_loop_close failed: %s\n", uv_strerror(close_result));
  }
  return close_result;
}

static void bsts_prog_ready_cb(uv_idle_t *handle);

static void bsts_prog_ready(BSTS_Prog_Runtime *runtime)
{
  int status = uv_idle_start(&runtime->ready, bsts_prog_ready_cb);
  if (status < 0)
  {
    runtime->runtime_status = status;
  }
}

BValue bsts_Bosatsu_Prog_suspended_request(BSTS_Prog_Suspended *suspended)
{
  return suspended->request;
}

uv_loop_t *bsts_Bosatsu_Prog_suspended_loop(BSTS_Prog_Suspended *suspended)
{
  return &suspended->runtime->loop;
}

void **bsts_Bosatsu_Prog_io_state(BSTS_Prog_Suspended *suspended)
{
  return &suspended->runtime->io_state;
}

void bsts_Bosatsu_Prog_suspended_on_cancel(BSTS_Prog_Suspended *suspended, BSTS_Prog_Cancel_Wait cancel)
{
  suspended->cancel = cancel;
}

_Bool bsts_Bosatsu_Prog_cancel_root_wait(uv_loop_t *loop)
{
  BSTS_Prog_Runtime *runtime = loop->data;
  if (runtime == NULL)
    return 0;
  BSTS_Prog_Suspended *suspended = runtime->root.waiting;
  if (suspended == NULL || suspended->cancel == NULL)
  {
    return 0;
  }
  // Consume the hook before running backend code. Withdrawal owns only
  // this wait. The backend settles any native callback before publishing
  // through the ordinary token check, which still owns the stack.
  // See ProgNativeWait.tla: WritePrefix and IndependentWaits.
  BSTS_Prog_Cancel_Wait cancel = suspended->cancel;
  suspended->cancel = NULL;
  cancel(suspended);
  return 1;
}

void bsts_Bosatsu_Prog_suspended_result(BSTS_Prog_Suspended *suspended, BValue result)
{
  BSTS_Prog_Fiber *fiber = suspended->fiber;
  if (fiber->waiting != suspended)
  {
    return;
  }

  // Consume the token once. Running here would recurse into a starter
  // that publishes inline. Scheduling an idle turn lets that starter or
  // the final native callback unwind before the saved stack can run.
  fiber->waiting = NULL;
  fiber->prog = result;
  fiber->state = BSTS_PROG_READY;
  bsts_prog_ready(suspended->runtime);
}

void bsts_Bosatsu_Prog_suspended_success(BSTS_Prog_Suspended *suspended, BValue value)
{
  bsts_Bosatsu_Prog_suspended_result(suspended, ___bsts_g_Bosatsu_l_Prog_l_pure(value));
}

void bsts_Bosatsu_Prog_suspended_error(BSTS_Prog_Suspended *suspended, BValue error)
{
  bsts_Bosatsu_Prog_suspended_result(suspended, ___bsts_g_Bosatsu_l_Prog_l_raise__error(error));
}

#if !defined(_WIN32)
static int bsts_prog_io_notify(uv_os_sock_t socket)
{
  char byte = 0;
  ssize_t sent;
  do
  {
    sent = send(socket, &byte, 1, MSG_DONTWAIT | MSG_NOSIGNAL);
  } while (sent < 0 && errno == EINTR);
  return sent == 1 ? 0 : sent < 0 ? uv_translate_sys_error(errno) : UV_EIO;
}

typedef struct {
  uv_os_sock_t socket;
  int status;
} BSTS_Prog_IO_Command;

static void *bsts_prog_io_read_command(void *data)
{
  BSTS_Prog_IO_Command *command = data;
  char byte;
  ssize_t received;
  do
  {
    received = read(command->socket, &byte, 1);
  } while (received < 0 && errno == EINTR);
  command->status = received == 1 ? 0 : received < 0 ? uv_translate_sys_error(errno) : UV_EPIPE;
  return NULL;
}

static void *bsts_prog_io_worker(void *data)
{
  BSTS_Prog_IO *io = data;
  struct GC_stack_base stack_base;
  int registration = GC_get_stack_base(&stack_base);
  if (registration == GC_SUCCESS)
  {
    registration = GC_register_my_thread(&stack_base);
  }
  if (registration != GC_SUCCESS && registration != GC_DUPLICATE)
  {
    atomic_store(&io->failure, UV_EIO);
    return NULL;
  }

  // Each byte authorizes exactly one request. The loop keeps ownership of the
  // request root until it observes the worker's published result.
  BSTS_Prog_IO_Command command = { .socket = io->sockets[1] };
  for (;;)
  {
    // The command read touches only native values. Keep its syscall frames
    // out of Boehm's conservative stack scan while the worker sleeps.
    GC_do_blocking(bsts_prog_io_read_command, &command);
    if (command.status < 0)
    {
      atomic_store(&io->failure, command.status);
      break;
    }

    BSTS_Prog_IO_Request *request = atomic_load(&io->request);
    request->result = request->work(request->suspended->request);
    // ProgRoot WorkerPublish and WorkerNotify. The atomic store makes
    // result visible before either loop callback can consume it. From this
    // point the worker only touches the notification channel, so the loop
    // can release the old request root and post a new one before the send.
    atomic_store(&request->done, 1);
    (void)bsts_prog_io_notify(io->sockets[1]);
  }

  if (registration == GC_SUCCESS)
  {
    GC_unregister_my_thread();
  }
  return NULL;
}

static void bsts_prog_io_deliver(BSTS_Prog_IO *io)
{
  BSTS_Prog_IO_Request *request = atomic_load(&io->request);
  if (request == NULL)
  {
    return;
  }

  int failure = atomic_load(&io->failure);
  _Bool done = atomic_load(&request->done);
  if (done || failure < 0)
  {
    // ProgRoot Check claims the current slot once, whether called from
    // the poll watcher or the watchdog. Clear it before the completion
    // callback, which can submit the next IO on this same suspension.
    atomic_store(&io->request, NULL);
    uv_timer_stop(&io->watchdog);
    BValue result = done ? request->result : ___bsts_g_Bosatsu_l_Prog_l_raise__error(request->error(failure));
    request->complete(request->suspended, result);
  }
}

static void bsts_prog_io_poll(uv_poll_t *poll, int status, int events)
{
  BSTS_Prog_IO *io = poll->data;
  if (status >= 0 && (events & UV_READABLE))
  {
    char bytes[32];
    // A notification has no ticket. It only prompts a check of the current
    // request's done bit, so a late byte cannot complete a newer request.
    (void)recv(io->sockets[0], bytes, sizeof(bytes), MSG_DONTWAIT);
  }
  bsts_prog_io_deliver(io);
}

static void bsts_prog_io_watchdog(uv_timer_t *timer)
{
  bsts_prog_io_deliver(timer->data);
}

static int bsts_prog_io_init(BSTS_Prog_Runtime *runtime)
{
  BSTS_Prog_IO *io = &runtime->io;
  int status = uv_socketpair(SOCK_STREAM, 0, io->sockets, UV_NONBLOCK_PIPE, 0);
  if (status < 0)
  {
    return status;
  }
  atomic_init(&io->request, NULL);
  atomic_init(&io->failure, 0);
  status = uv_poll_init_socket(&runtime->loop, &io->poll, io->sockets[0]);
  if (status == 0)
  {
    io->poll.data = io;
    status = uv_poll_start(&io->poll, UV_READABLE, bsts_prog_io_poll);
    // The idle notification channel must not keep a completed run alive.
    uv_unref((uv_handle_t *)&io->poll);
  }
  if (status == 0)
  {
    status = uv_timer_init(&runtime->loop, &io->watchdog);
    io->watchdog.data = io;
  }
  if (status == 0)
  {
    GC_allow_register_threads();
    status = uv_translate_sys_error(pthread_create(&io->thread, NULL, bsts_prog_io_worker, io));
  }
  if (status < 0)
  {
    if (io->poll.data == io)
    {
      uv_poll_stop(&io->poll);
    }
    close(io->sockets[0]);
    close(io->sockets[1]);
  }
  return status;
}

static void bsts_prog_io_stop(BSTS_Prog_IO *io)
{
  if (io->initialized && io->init_status == 0)
  {
    uv_poll_stop(&io->poll);
    shutdown(io->sockets[0], SHUT_RDWR);
    // ProgRoot Shutdown and Ownership. The referenced watchdog kept
    // uv_run alive until the accepted request settled. Wake the sleeping
    // worker and join it before releasing either fd or the loop's stack
    // storage. The worker may still be sending its last notification.
    pthread_join(io->thread, NULL);
    close(io->sockets[0]);
    close(io->sockets[1]);
  }
}
#endif

int bsts_Bosatsu_Prog_suspended_submit_io(
    BSTS_Prog_Suspended *suspended,
    BValue (*work)(BValue),
    BValue (*error)(int),
    void (*complete)(BSTS_Prog_Suspended *, BValue))
{
#if defined(_WIN32)
  (void)suspended;
  (void)work;
  (void)error;
  (void)complete;
  return UV_ENOSYS;
#else
  BSTS_Prog_Runtime *runtime = suspended->runtime;
  if (suspended->fiber->waiting != suspended)
  {
    return UV_ECANCELED;
  }
  BSTS_Prog_IO *io = &runtime->io;
  if (!io->initialized)
  {
    io->initialized = 1;
    io->init_status = bsts_prog_io_init(runtime);
  }
  if (io->init_status < 0)
  {
    return io->init_status;
  }

  // The worker receives one command byte for each published request.
  // Replacing an occupied slot could hand it the wrong request.
  if (atomic_load(&io->request) != NULL)
  {
    return UV_EBUSY;
  }

  int failure = atomic_load(&io->failure);
  if (failure < 0)
  {
    return failure;
  }

  BSTS_Prog_IO_Request *request = GC_malloc(sizeof(*request));
  if (request == NULL)
  {
    perror("GC_malloc failure in bsts_Bosatsu_Prog_suspended_submit_io");
    abort();
  }
  request->suspended = suspended;
  request->work = work;
  request->error = error;
  request->complete = complete;
  atomic_init(&request->done, 0);

  // ProgRoot Completes depends on a returning native call and fair
  // loop turns. A referenced watchdog keeps the loop alive and delivers
  // even if the notification is lost or the worker fails during startup.
  uv_update_time(&runtime->loop);
  int status = uv_timer_start(&io->watchdog, bsts_prog_io_watchdog, 10, 10);
  if (status < 0)
  {
    return status;
  }

  atomic_store(&io->request, request);
  status = bsts_prog_io_notify(io->sockets[0]);
  if (status < 0)
  {
    // No command byte reached the worker. Remove the request and stop
    // the watchdog before returning the submission error.
    atomic_store(&io->request, NULL);
    uv_timer_stop(&io->watchdog);
  }
  return status;
#endif
}

static void bsts_prog_runtime_suspend(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber, BValue request)
{
  BSTS_Prog_Suspend_Request *suspend_request =
      BSTS_PTR(BSTS_Prog_Suspend_Request, get_enum_index(request, 0));
  BSTS_Prog_Suspended *suspended = GC_malloc(sizeof(*suspended));
  if (suspended == NULL)
  {
    perror("GC_malloc failure in bsts_prog_runtime_suspend");
    abort();
  }

  suspended->runtime = runtime;
  suspended->fiber = fiber;
  suspended->request = suspend_request->request;
  suspended->cancel = NULL;
  // Install the rooted token before invoking a starter that can complete
  // inline. Ownership in ProgRoot tracks the root until delivery, while
  // the continuation stack stays with the parked fiber.
  fiber->waiting = suspended;
  fiber->state = BSTS_PROG_WAITING;

  int status = suspend_request->start(suspended);
  if (status != 0 && fiber->waiting == suspended)
  {
    fiber->waiting = NULL;
    fiber->state = BSTS_PROG_FINISHED;
    runtime->runtime_status = status;
  }
}

static void bsts_prog_fiber_step(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber)
{
  // Bound each turn so timers and IO still get service while the root
  // stays ready. Count discarded recovery and flat_map frames too.
  // ProgLoop models fair turns. The C timer regression checks this budget.
  enum { BSTS_PROG_TURN_STEPS = 1024 };
  fiber->state = BSTS_PROG_RUNNING;
  for (int steps = 0; steps < BSTS_PROG_TURN_STEPS && fiber->state == BSTS_PROG_RUNNING; steps++)
  {
    unsigned int tag = get_variant(fiber->prog);
    switch (tag)
    {
    case 0: // Pure
    case 1: // Raise
    {
      unsigned int frame = get_variant(fiber->stack);
      if (frame == 0)
      {
        runtime->result = bsts_prog_result(tag == 1, get_enum_index(fiber->prog, 0));
        fiber->state = BSTS_PROG_FINISHED;
        break;
      }

      // Stack frames 1 and 2 handle a success and an error respectively.
      BValue fn = get_enum_index(fiber->stack, 0);
      fiber->stack = get_enum_index(fiber->stack, 1);
      if (frame == tag + 1)
      {
        fiber->prog = call_fn1(fn, get_enum_index(fiber->prog, 0));
      }
      break;
    }
    case 2: // FlatMap
    case 3: // Recover
      fiber->stack = alloc_enum2(tag - 1, get_enum_index(fiber->prog, 1), fiber->stack);
      fiber->prog = get_enum_index(fiber->prog, 0);
      break;
    case 4: // ApplyFix
      fiber->prog = bsts_prog_step_fix(get_enum_index(fiber->prog, 0), get_enum_index(fiber->prog, 1));
      break;
    case 5: // Effect
    {
      BValue arg = get_enum_index(fiber->prog, 0);
      BValue fn = get_enum_index(fiber->prog, 1);
      BValue result = call_fn1(fn, arg);
      if (get_variant(result) == 6)
      {
        bsts_prog_runtime_suspend(runtime, fiber, result);
      }
      else
      {
        fiber->prog = result;
      }
      break;
    }
    default:
      fprintf(stderr, "bosatsu Prog execution fault: invalid Prog tag: %u\n", tag);
      runtime->result = bsts_prog_result(1, fiber->prog);
      fiber->state = BSTS_PROG_FINISHED;
      break;
    }
  }

  if (fiber->state == BSTS_PROG_RUNNING)
  {
    fiber->state = BSTS_PROG_READY;
  }
}

static void bsts_prog_ready_cb(uv_idle_t *handle)
{
  BSTS_Prog_Runtime *runtime = handle->data;
  bsts_prog_fiber_step(runtime, &runtime->root);
  if (runtime->root.state != BSTS_PROG_READY || runtime->runtime_status != 0)
  {
    uv_idle_stop(handle);
  }
}

#if !defined(_WIN32)
// Writes can raise a fatal signal in addition to returning EPIPE or EFBIG.
// Darwin may deliver it to a different thread, so masking the writing thread
// is insufficient. Catch only default dispositions while Prog loops run.
// A caught handler (unlike SIG_IGN) resets on exec, preserving child behavior.
static void bsts_prog_write_signal(int signo)
{
  (void)signo;
}

static pthread_mutex_t bsts_signal_lock = PTHREAD_MUTEX_INITIALIZER;
static size_t bsts_active_loops;
static const int bsts_write_signals[] = { SIGPIPE, SIGXFSZ };
enum { BSTS_WRITE_SIGNAL_COUNT = sizeof(bsts_write_signals) / sizeof(bsts_write_signals[0]) };
static struct sigaction bsts_saved_actions[BSTS_WRITE_SIGNAL_COUNT];

static void bsts_prog_write_signals(_Bool entering)
{
  pthread_mutex_lock(&bsts_signal_lock);
  // Nested and concurrent loops share the process dispositions. Never hold
  // the lock while evaluating user code or waiting for an IO operation.
  if (entering) ++bsts_active_loops;
  else --bsts_active_loops;
  if (bsts_active_loops == (entering ? 1U : 0U))
  {
    struct sigaction action = { .sa_handler = bsts_prog_write_signal, .sa_flags = SA_RESTART };
    sigemptyset(&action.sa_mask);
    for (size_t i = 0; i < BSTS_WRITE_SIGNAL_COUNT; ++i)
    {
      int signo = bsts_write_signals[i];
      struct sigaction current;
      if (sigaction(signo, NULL, &current) != 0) continue;
      if (entering && current.sa_handler == SIG_DFL)
        sigaction(signo, &action, &bsts_saved_actions[i]);
      else if (!entering && current.sa_handler == bsts_prog_write_signal)
        sigaction(signo, &bsts_saved_actions[i], NULL);
    }
  }
  pthread_mutex_unlock(&bsts_signal_lock);
}
#endif

static BSTS_Prog_Test_Result bsts_Bosatsu_Prog_run(BValue prog)
{
  BSTS_Prog_Runtime runtime = {
    .root = { .prog = prog, .stack = alloc_enum0(0), .state = BSTS_PROG_READY },
    .result = bsts_prog_result(1, prog),
  };

  int init_result = uv_loop_init(&runtime.loop);
  if (init_result != 0)
  {
    fprintf(stderr, "bosatsu Prog execution fault: uv_loop_init failed: %s\n", uv_strerror(init_result));
    return bsts_prog_result(1, prog);
  }

  // The root withdrawal hook can find this run from its loop callbacks.
  // The runtime stays on this registered stack until the loop is closed.
  runtime.loop.data = &runtime;
  runtime.runtime_status = uv_idle_init(&runtime.loop, &runtime.ready);
  if (runtime.runtime_status == 0)
  {
    runtime.ready.data = &runtime;
    bsts_prog_ready(&runtime);
  }

  if (runtime.runtime_status == 0)
  {
#if !defined(_WIN32)
    bsts_prog_write_signals(1);
#endif
    // The root can reach its result while referenced native handles are
    // still active. A raw spawn's watcher keeps this run alive until the
    // child is reaped, even if no continuation called wait.
    int loop_status = uv_run(&runtime.loop, UV_RUN_DEFAULT);
    if (runtime.runtime_status == 0)
    {
      runtime.runtime_status = loop_status;
    }
#if !defined(_WIN32)
    bsts_prog_io_stop(&runtime.io);
    bsts_prog_write_signals(0);
#endif
  }
  else
  {
    fprintf(stderr, "bosatsu Prog execution fault: failed to start libuv runner: %s\n", uv_strerror(runtime.runtime_status));
  }

  // All accepted effects settle through their native callbacks before
  // releasing their request roots. At teardown the worker is joined.
  // Drain the remaining libuv handle closes before this stack frame ends.
  int close_status = bsts_prog_close_loop(&runtime);

  if (runtime.runtime_status != 0 || close_status != 0 || runtime.root.state != BSTS_PROG_FINISHED)
  {
    return bsts_prog_result(1, prog);
  }
  return runtime.result;
}

int bsts_Bosatsu_Prog_run_main(BValue main_fn, int argc, char **argv)
{
  BValue arg_list = alloc_enum0(0);
  for (int i = argc; i > 0; i--)
  {
    // The OS hands us bytes, which may not be UTF-8. main gets a List[String]
    // before any Prog runs, so there is no IOError to raise: replace invalid
    // bytes with U+FFFD, as the JVM launcher does.
    BValue arg = bsts_string_from_utf8_lossy(strlen(argv[i - 1]), argv[i - 1]);
    arg_list = alloc_enum2(1, arg, arg_list);
  }

  BSTS_Prog_Test_Result result = bsts_Bosatsu_Prog_run(call_fn1(main_fn, arg_list));
  if (result.is_error)
  {
    printf("unexpected top error");
    return 1;
  }
  return (int)bsts_integer_to_int32(result.value);
}

BSTS_Prog_Test_Result bsts_Bosatsu_Prog_run_test(BValue test_fn)
{
  BValue arg_list = alloc_enum0(0);
  return bsts_Bosatsu_Prog_run(call_fn1(test_fn, arg_list));
}
