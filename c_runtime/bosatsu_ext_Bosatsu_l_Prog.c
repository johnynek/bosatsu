#include "bosatsu_ext_Bosatsu_l_Prog.h"
#include "bosatsu_ext_Bosatsu_l_Prog_l_Concurrent.h"
#include "bosatsu_ext_Bosatsu_l_Prog_internal.h"

// Register the IO thread explicitly so startup errors can be reported.
#define GC_NO_THREAD_REDIRECTS
#include <gc.h>
#if !defined(_WIN32)
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <sys/resource.h>
#include <sys/socket.h>
#include <unistd.h>
#endif
#include <limits.h>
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
# The C runtime also reserves private tags. Generated Bosatsu code should
# not construct them directly.
# Suspend(suspend_request, request) => (6, suspend_request, request)
# is an effect result. suspend_request holds a private C callback that
# publishes exactly one completion for request.
# Request(op, payload) => (7, op, payload)
# asks the scheduler for a fiber operation of Bosatsu/Prog/Concurrent.
# Cancel => (8)
# unwinds the fiber. Only the scheduler creates it.
*/

typedef struct {
  _Atomic BValue value;
} BSTS_Prog_Var;

typedef enum {
  BSTS_PROG_RESERVED, // parked by start until its scope commits it
  BSTS_PROG_READY,
  BSTS_PROG_RUNNING,
  BSTS_PROG_WAITING,
  BSTS_PROG_FINISHED
} BSTS_Prog_Fiber_State;

typedef struct BSTS_Prog_Runtime BSTS_Prog_Runtime;
typedef struct BSTS_Prog_Fiber BSTS_Prog_Fiber;
typedef struct BSTS_Prog_Job BSTS_Prog_Job;

// The most workers a pool may start. A worker reports a finished job with
// one byte that holds its slot number, so the count must fit in a byte.
// It also bounds the threads and stack address space a run can reserve.
enum { BSTS_PROG_MAX_WORKERS = 256 };
_Static_assert(BSTS_PROG_MAX_WORKERS <= UCHAR_MAX + 1, "one byte must be able to name any worker slot");

// One wait of a fiber on one or two owned or borrowed fibers. Each target
// lists it. A fiber's join field names its only current registration, so a
// stale list entry cannot resume a later wait (ProgPair ValidWait).
typedef struct {
  BSTS_Prog_Fiber *fiber;
  BSTS_Prog_Fiber *targets[2];
  int count;
} BSTS_Prog_Join;

typedef struct BSTS_Prog_Waiter {
  BSTS_Prog_Join *join;
  struct BSTS_Prog_Waiter *next;
} BSTS_Prog_Waiter;

// The children that start parked during one acquisition of scoped.
typedef struct BSTS_Prog_Reservation {
  BSTS_Prog_Fiber *first;
  BSTS_Prog_Fiber *last;
  struct BSTS_Prog_Reservation *outer;
} BSTS_Prog_Reservation;

/*
 * The loop is the sole writer of fiber state. An effect can park a fiber
 * with its stack intact, and a matching completion makes it eligible for
 * another turn. See ProgRoot.tla in docs/design/prog-concurrency for Start,
 * Direct, Check and Resume. Its Continuation invariant checks token
 * matching, ordered delivery, and that even an inline completion cannot
 * re-enter its starter.
 *
 * Cancellation is a flag beside the state. It is deliverable only while
 * mask is zero. Once canceling is set the fiber can only end Canceled or
 * Errored (ProgScope Handoff).
 */
struct BSTS_Prog_Fiber {
  BValue prog;
  BValue stack;
  BSTS_Prog_Suspended *waiting; // roots the native request until publication
  BSTS_Prog_Join *join;         // the registration of a fiber parked in a join
  BSTS_Prog_Fiber_State state;
  unsigned int mask;
  _Bool cancel_requested;
  _Bool canceling;
  _Bool published;
  BValue outcome;    // immutable once published
  uint64_t sequence; // publication order within the run
  // The mandatory wait edge owner -> this, held while this is unfinished.
  // It also keeps every live fiber reachable from the root for the collector.
  BSTS_Prog_Fiber *owner;
  BSTS_Prog_Fiber *children;
  BSTS_Prog_Fiber *next_child;
  BSTS_Prog_Fiber *prev_child;
  // Waiters resume in the order they parked, as on the other runners.
  BSTS_Prog_Waiter *waiters;
  BSTS_Prog_Waiter *last_waiter;
  BSTS_Prog_Reservation *reservations;
  BSTS_Prog_Fiber *next_reserved;
  BSTS_Prog_Fiber *next_ready;
  uint64_t visit; // the last wait-cycle check that reached this fiber
  BSTS_Prog_Fiber *next_visit;
};

struct BSTS_Prog_Suspended {
  BSTS_Prog_Runtime *runtime;
  BSTS_Prog_Fiber *fiber;
  BValue request;
  BSTS_Prog_Cancel_Wait cancel;
  BSTS_Prog_Job *job; // the one worker job this suspension has outstanding
  // Fiber cancellation withdrew this wait. The fiber's next turn starts
  // unwinding, and the backend's confirmation is not an error to it.
  _Bool withdrawn;
  _Bool cancel_only;
};

#if !defined(_WIN32)
typedef struct BSTS_Prog_Pool BSTS_Prog_Pool;

struct BSTS_Prog_Job {
  BSTS_Prog_Suspended *suspended;
  BValue (*work)(BValue);
  BValue (*error)(int);
  void (*complete)(BSTS_Prog_Suspended *, BValue);
  BValue result;
  atomic_bool done; // publishes result before the worker gives up the request
  // Loop-owned links while the job waits for a worker.
  BSTS_Prog_Job *next;
  _Bool queued;
};

// One long-lived worker thread. It runs one job at a time, exactly as the
// root's IO worker in ProgRoot.tla. The loop hands it a job by raising
// commands under lock and signaling wake, where an idle worker sleeps
// (ProgPool Take, Sleep and NoLostWakeup). It holds no descriptor of its own.
typedef struct {
  uv_timer_t watchdog;
  pthread_t thread;
  pthread_mutex_t lock;  // guards commands and stop, and nothing else
  pthread_cond_t wake;
  unsigned int commands; // posted jobs the worker has not taken: zero or one
  _Bool stop;            // the run is over, so return instead of waiting
  uv_os_sock_t notify;   // the pool's sending end. The thread never reads the pool.
  pthread_mutex_t *sending; // the pool's lock on that end
  unsigned char index;   // this slot's number, which is the byte the worker sends
  BSTS_Prog_Pool *pool;
  _Atomic(BSTS_Prog_Job *) request;
  atomic_int failure;
  int init_status;
  _Bool initialized;
} BSTS_Prog_Worker;

// A bounded pool. Workers start on demand, in order, when every started
// worker is busy. Jobs beyond the pool wait in a loop-owned FIFO, so a full
// pool parks the submitting fiber without blocking the loop. Only the loop
// reads or writes the FIFO and the slots' job pointers are atomic. Each
// worker's lock guards only its command count and stop flag. See
// ProgPool.tla in docs/design/prog-concurrency for Submit, Deliver and
// Cancel, for the shutdown in Stop, Join and Close, and for the
// invariants they keep.
struct BSTS_Prog_Pool {
  BSTS_Prog_Runtime *runtime;
  // limit slots, allocated when the pool first looks for a worker and
  // released after the loop has closed. A slot holds a libuv handle and
  // its worker's thread reads it, so the slots never move. The collector
  // scans them: a slot's request keeps a running job reachable.
  BSTS_Prog_Worker *workers;
  int limit;         // how many workers this pool may start
  size_t stack_size; // zero for the platform default, as the IO pool uses
  // The one channel every worker reports on, opened with the slots. A
  // worker sends its slot number on sockets[1] and the loop polls
  // sockets[0]. Workers send one at a time, under sending, which is not
  // collected and so outlives the run with a worker that was abandoned.
  uv_poll_t poll;
  uv_os_sock_t sockets[2];
  pthread_mutex_t *sending;
  int channel_status; // why the pool has no channel, once the slots exist
  // A worker could not be told to stop or joined. Its thread may still
  // use its slot and the channel, so neither is released.
  _Bool abandoned;
  BSTS_Prog_Job *pending_head;
  BSTS_Prog_Job *pending_tail;
};
#endif

typedef struct {
  BValue request;
  BSTS_Prog_Suspend_Start start;
} BSTS_Prog_Suspend_Request;

BValue bsts_glob_Bosatsu_l_Prog_l_pure(BValue a)
{
  return alloc_enum1(0, a);
}

BValue bsts_glob_Bosatsu_l_Prog_l_raise__error(BValue a)
{
  return alloc_enum1(1, a);
}

BValue bsts_glob_Bosatsu_l_Prog_l_apply__fix(BValue a, BValue f)
{
  return alloc_enum2(4, a, f);
}

// Keep the program tree as written. The fiber loop pushes one frame per
// bind, so a chain nested on the left costs heap, not C stack, and each
// runner spends its turn budget at the same points.
BValue bsts_glob_Bosatsu_l_Prog_l_flat__map(BValue p, BValue f)
{
  return alloc_enum2(2, p, f);
}

BValue bsts_glob_Bosatsu_l_Prog_l_recover(BValue p, BValue f)
{
  return alloc_enum2(3, p, f);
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
  return bsts_glob_Bosatsu_l_Prog_l_pure(BSTS_VALUE_FROM_PTR(cell));
}

static BValue bsts_prog_var_get_effect(BValue var_value)
{
  BSTS_Prog_Var *cell = bsts_prog_unbox_var(var_value);
  BValue current = atomic_load_explicit(&cell->value, memory_order_acquire);
  return bsts_glob_Bosatsu_l_Prog_l_pure(current);
}

static BValue bsts_prog_var_set_effect(BValue pair)
{
  BValue var_value = get_struct_index(pair, 0);
  BValue next_value = get_struct_index(pair, 1);
  BSTS_Prog_Var *cell = bsts_prog_unbox_var(var_value);
  atomic_store_explicit(&cell->value, next_value, memory_order_release);
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

static BValue bsts_prog_var_swap_effect(BValue pair)
{
  BValue var_value = get_struct_index(pair, 0);
  BValue next_value = get_struct_index(pair, 1);
  BSTS_Prog_Var *cell = bsts_prog_unbox_var(var_value);
  BValue current = atomic_exchange_explicit(&cell->value, next_value, memory_order_acq_rel);
  return bsts_glob_Bosatsu_l_Prog_l_pure(current);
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
      return bsts_glob_Bosatsu_l_Prog_l_pure(result);
    }
  }
}

BValue bsts_glob_Bosatsu_l_Prog_l_new__var(BValue a)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_prog_new_var_effect);
  return bsts_prog_effect(a, &effect);
}

BValue bsts_glob_Bosatsu_l_Prog_l_get(BValue a)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_prog_var_get_effect);
  return bsts_prog_effect(a, &effect);
}

BValue bsts_glob_Bosatsu_l_Prog_l_set(BValue a, BValue b)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_prog_var_set_effect);
  return bsts_prog_effect(alloc_struct2(a, b), &effect);
}

BValue bsts_glob_Bosatsu_l_Prog_l_swap(BValue a, BValue b)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_prog_var_swap_effect);
  return bsts_prog_effect(alloc_struct2(a, b), &effect);
}

BValue bsts_glob_Bosatsu_l_Prog_l_update(BValue a, BValue b)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_prog_var_update_effect);
  return bsts_prog_effect(alloc_struct2(a, b), &effect);
}

static volatile BValue bsts_prog_observe_sink = (BValue)0;

static BValue bsts_prog_observe_effect(BValue arg)
{
  bsts_prog_observe_sink = arg;
  bsts_prog_observe_sink = bsts_unit_value();
  return bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
}

BValue bsts_glob_Bosatsu_l_Prog_l_observe(BValue a)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_prog_observe_effect);
  return bsts_prog_effect(a, &effect);
}

BValue bsts_prog_step_fix_closure(BValue *slots, BValue a)
{
  return bsts_glob_Bosatsu_l_Prog_l_apply__fix(a, slots[0]);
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
  // FIFO of ready fibers. The idle handle runs while it is nonempty.
  BSTS_Prog_Fiber *ready_head;
  BSTS_Prog_Fiber *ready_tail;
  uint64_t next_sequence; // publication stamps. 64 bits cannot wrap in a run.
  uint64_t visit_epoch;
  BSTS_Prog_Test_Result result;
  int runtime_status;
  // A protocol violation. The scheduler's state cannot be trusted, so no
  // fiber takes another step. Any other runner fault unwinds the run.
  _Bool halted;
  void *io_state; // roots the IO backend's run-local state until the loop closes
  BSTS_Prog_Teardown teardown; // how the backend gives up what io_state owns
#if !defined(_WIN32)
  // Filesystem work and pure computation never share workers: a CPU job
  // must not delay the file close another scope needs to finish.
  BSTS_Prog_Pool io;
  BSTS_Prog_Pool compute;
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

// Append to the FIFO and keep idle processing active while work remains
// (ProgLoop Conservation: an empty queue that receives work must restart).
static void bsts_prog_make_ready(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber)
{
  fiber->state = BSTS_PROG_READY;
  fiber->next_ready = NULL;
  if (runtime->ready_tail != NULL)
  {
    runtime->ready_tail->next_ready = fiber;
  }
  else
  {
    runtime->ready_head = fiber;
  }
  runtime->ready_tail = fiber;
  bsts_prog_ready(runtime);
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

void bsts_Bosatsu_Prog_on_teardown(BSTS_Prog_Suspended *suspended, BSTS_Prog_Teardown teardown)
{
  suspended->runtime->teardown = teardown;
}

// Have the backend stop or release what the run still owns. The root is
// past unwinding by now, so a failure is only recorded: it fails the run
// without asking any fiber to stop.
static void bsts_prog_teardown(BSTS_Prog_Runtime *runtime, BSTS_Prog_Teardown_Phase phase)
{
  if (runtime->teardown == NULL)
  {
    return;
  }
  int status = runtime->teardown(runtime->io_state, phase);
  if (status != 0 && runtime->runtime_status == 0)
  {
    runtime->runtime_status = status;
  }
}

void bsts_Bosatsu_Prog_suspended_on_cancel(BSTS_Prog_Suspended *suspended, BSTS_Prog_Cancel_Wait cancel)
{
  suspended->cancel = cancel;
  suspended->cancel_only = 0;
}

void bsts_Bosatsu_Prog_suspended_on_cancel_only(BSTS_Prog_Suspended *suspended, BSTS_Prog_Cancel_Wait cancel)
{
  suspended->cancel = cancel;
  suspended->cancel_only = 1;
}

_Bool bsts_Bosatsu_Prog_cancel_root_wait(uv_loop_t *loop)
{
  BSTS_Prog_Runtime *runtime = loop->data;
  if (runtime == NULL)
    return 0;
  BSTS_Prog_Suspended *suspended = runtime->root.waiting;
  if (suspended == NULL || suspended->cancel == NULL || suspended->cancel_only)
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
  // A wait withdrawn for cancellation publishes like any other. The
  // request was deliverable then and the fiber has not run since, so its
  // next turn starts unwinding: a value is dropped there and a failure of
  // the operation itself keeps its path.
  fiber->prog = result;
  bsts_prog_make_ready(suspended->runtime, fiber);
}

void bsts_Bosatsu_Prog_suspended_interrupted(BSTS_Prog_Suspended *suspended, BValue error)
{
  // The backend reports that it stopped because the hook asked it to.
  // That is not a failure of the operation, so a canceled fiber must not
  // see it as one. Only cancel_root_wait, which interrupts a wait without
  // canceling its fiber, delivers the error.
  bsts_Bosatsu_Prog_suspended_result(
      suspended,
      suspended->withdrawn
          ? bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value())
          : bsts_glob_Bosatsu_l_Prog_l_raise__error(error));
}

void bsts_Bosatsu_Prog_suspended_success(BSTS_Prog_Suspended *suspended, BValue value)
{
  bsts_Bosatsu_Prog_suspended_result(suspended, bsts_glob_Bosatsu_l_Prog_l_pure(value));
}

void bsts_Bosatsu_Prog_suspended_error(BSTS_Prog_Suspended *suspended, BValue error)
{
  bsts_Bosatsu_Prog_suspended_result(suspended, bsts_glob_Bosatsu_l_Prog_l_raise__error(error));
}

#if !defined(_WIN32)
// ProgRoot WorkerNotify and ProgPool Notify: tell the loop which slot has
// a result. Darwin refuses a non-blocking send while another thread is
// sending on the same socket, so the workers of a pool send one at a
// time. The lock is held for that one call, which cannot block. A send
// that still fails leaves the result to the slot's watchdog.
static void bsts_prog_worker_notify(const BSTS_Prog_Worker *worker)
{
  int locked = pthread_mutex_lock(worker->sending);
  ssize_t sent;
  do
  {
    sent = send(worker->notify, &worker->index, 1, MSG_DONTWAIT | MSG_NOSIGNAL);
  } while (sent < 0 && errno == EINTR);
  if (locked == 0)
  {
    (void)pthread_mutex_unlock(worker->sending);
  }
}

// The runtime tests make a wait return as a platform may, with no signal
// or with an error, through this hook. It is NULL in every other program.
int (*bsts_prog_test_wait)(pthread_cond_t *, pthread_mutex_t *) = NULL;

// The watchdog's period in milliseconds. The runtime tests lengthen it to
// show that a notification, and not the timer, delivers a result.
uint64_t bsts_prog_test_watchdog_ms = 10;

typedef struct {
  BSTS_Prog_Worker *worker;
  int status; // 1 to run the posted job, 0 to return, negative for a failure
} BSTS_Prog_Wait;

// Sleep until the loop posts a job or ends the run (ProgPool Sleep, Take
// and Exit). The lock is held whenever the count and the flag are read.
// pthread_cond_wait gives the lock up and blocks in one step with respect
// to a thread that takes the lock and then signals, so the loop cannot
// signal between this worker's look and its sleep. A signal sent while
// nobody waits is not remembered, and a wait may return with no signal at
// all. So the count and the flag decide what to do, never the return.
static void *bsts_prog_worker_wait(void *data)
{
  BSTS_Prog_Wait *wait = data;
  BSTS_Prog_Worker *worker = wait->worker;
  int status = pthread_mutex_lock(&worker->lock);
  if (status != 0)
  {
    wait->status = uv_translate_sys_error(status);
    return NULL;
  }
  // An error return still holds the lock: POSIX reports one before it
  // changes the mutex. Darwin's kernel can refuse a wait under load, which
  // its library reports as EINVAL after taking the lock again (libuv
  // issue 4165). Treat an error as a return without a signal, and give up
  // only if it persists, so that a broken condition cannot spin.
  int failures = 0;
  while (worker->commands == 0 && !worker->stop && failures < BSTS_PROG_WAIT_RETRIES)
  {
    status = bsts_prog_test_wait != NULL
        ? bsts_prog_test_wait(&worker->wake, &worker->lock)
        : pthread_cond_wait(&worker->wake, &worker->lock);
    if (status == 0)
    {
      failures = 0;
    }
    else if (++failures < BSTS_PROG_WAIT_RETRIES)
    {
      // Give a passing fault a moment to clear, without the lock the loop
      // needs to post. The count and the flag are read again under it.
      // After the last failure the lock stays held, so the worker gives
      // up on what it saw.
      (void)pthread_mutex_unlock(&worker->lock);
      usleep(1000);
      int relocked = pthread_mutex_lock(&worker->lock);
      if (relocked != 0)
      {
        wait->status = uv_translate_sys_error(relocked);
        return NULL;
      }
    }
  }
  if (worker->stop)
  {
    wait->status = 0;
  }
  else if (worker->commands > 0)
  {
    // One command authorizes exactly one request.
    worker->commands -= 1;
    wait->status = 1;
  }
  else
  {
    wait->status = uv_translate_sys_error(status);
  }
  // POSIX defines no failure for unlocking a default mutex its owner
  // holds, and nothing could be done about one.
  (void)pthread_mutex_unlock(&worker->lock);
  return NULL;
}

// Give the worker one command, or tell it to return. The change and the
// signal are made under the worker's lock, so a worker that found nothing
// to do is already waiting when the signal is sent (ProgPool NoLostWakeup).
static int bsts_prog_worker_signal(BSTS_Prog_Worker *worker, _Bool stop)
{
  int status = uv_translate_sys_error(pthread_mutex_lock(&worker->lock));
  if (status < 0)
  {
    return status;
  }
  if (stop)
  {
    worker->stop = 1;
  }
  else
  {
    worker->commands += 1;
  }
  status = uv_translate_sys_error(pthread_cond_signal(&worker->wake));
  if (status < 0 && !stop)
  {
    // The worker needs this lock to look, so it has not seen the command.
    worker->commands -= 1;
  }
  (void)pthread_mutex_unlock(&worker->lock);
  return status;
}

static void *bsts_prog_worker_main(void *data)
{
  BSTS_Prog_Worker *worker = data;
  struct GC_stack_base stack_base;
  int registration = GC_get_stack_base(&stack_base);
  if (registration == GC_SUCCESS)
  {
    registration = GC_register_my_thread(&stack_base);
  }
  if (registration != GC_SUCCESS && registration != GC_DUPLICATE)
  {
    atomic_store(&worker->failure, UV_EIO);
    return NULL;
  }

  // The loop keeps ownership of the request root until it observes the
  // worker's published result.
  BSTS_Prog_Wait wait = { .worker = worker };
  for (;;)
  {
    // The wait touches only native values in the worker's slot, which is
    // not collected. Keep its frames out of Boehm's conservative stack
    // scan, and the thread out of its stop-the-world, while it sleeps.
    GC_do_blocking(bsts_prog_worker_wait, &wait);
    if (wait.status <= 0)
    {
      if (wait.status < 0)
      {
        atomic_store(&worker->failure, wait.status);
      }
      break;
    }

    BSTS_Prog_Job *request = atomic_load(&worker->request);
    request->result = request->work(request->suspended->request);
    // ProgRoot WorkerPublish and WorkerNotify. The atomic store makes
    // result visible before either loop callback can consume it. From this
    // point the worker only touches the pool's channel and its own lock,
    // so the loop can release the old request root and post a new one
    // before the send.
    atomic_store(&request->done, 1);
    bsts_prog_worker_notify(worker);
  }

  // This thread allocates nothing after this, and its free cells would
  // otherwise outlive it.
  bsts_cell_lists_release();
  if (registration == GC_SUCCESS)
  {
    GC_unregister_my_thread();
  }
  return NULL;
}

static void bsts_prog_pool_dispatch(BSTS_Prog_Pool *pool);

static void bsts_prog_worker_deliver(BSTS_Prog_Worker *worker)
{
  BSTS_Prog_Job *request = atomic_load(&worker->request);
  if (request == NULL)
  {
    return;
  }

  int failure = atomic_load(&worker->failure);
  _Bool done = atomic_load(&request->done);
  if (done || failure < 0)
  {
    // ProgRoot Check claims the current slot once, whether called from
    // the pool's poll watcher or the watchdog. Clear it before the completion
    // callback, which can submit the next IO on this same suspension.
    atomic_store(&worker->request, NULL);
    uv_timer_stop(&worker->watchdog);
    // Admit the jobs that were already waiting before this completion
    // can submit another (ProgPool Fifo and Conservation).
    bsts_prog_pool_dispatch(worker->pool);
    request->suspended->job = NULL;
    BValue result = done ? request->result : bsts_glob_Bosatsu_l_Prog_l_raise__error(request->error(failure));
    request->complete(request->suspended, result);
  }
}

static void bsts_prog_pool_poll(uv_poll_t *poll, int status, int events)
{
  BSTS_Prog_Pool *pool = poll->data;
  ssize_t got = -1;
  errno = EAGAIN;
  // The slots named since the last callback, each once, in the order
  // their first bytes arrived.
  unsigned char named[UCHAR_MAX + 1];
  _Bool seen[UCHAR_MAX + 1] = { 0 };
  int count = 0;
  if (status >= 0 && (events & UV_READABLE))
  {
    unsigned char bytes[256];
    // A notification names a slot and no job. It only prompts a check of
    // that slot's done bit, so a late byte cannot complete a newer
    // request. Take every byte before delivering any: no job is posted
    // meanwhile, so at most one more per worker can arrive and this
    // cannot keep the loop from its other work.
    do
    {
      got = recv(pool->sockets[0], bytes, sizeof(bytes), MSG_DONTWAIT);
      for (ssize_t at = 0; at < got; at++)
      {
        if (!seen[bytes[at]])
        {
          seen[bytes[at]] = 1;
          named[count++] = bytes[at];
        }
      }
    } while (got == (ssize_t)sizeof(bytes));
  }
  if (status < 0 || got == 0 || (got < 0 && errno != EAGAIN && errno != EWOULDBLOCK && errno != EINTR))
  {
    // A closed or broken channel stays readable and would wake the loop
    // on every iteration. Each watchdog still checks its own request.
    uv_poll_stop(&pool->poll);
  }
  // Each named slot's worker set done before it sent, so its result is
  // there to claim unless the watchdog already took it. A delivery can
  // submit again. The worker that takes that job sends a byte of its own,
  // which this pass has not read.
  for (int at = 0; at < count; at++)
  {
    if (named[at] < pool->limit)
    {
      BSTS_Prog_Worker *worker = &pool->workers[named[at]];
      if (worker->initialized && worker->init_status == 0)
      {
        bsts_prog_worker_deliver(worker);
      }
    }
  }
}

static void bsts_prog_worker_watchdog(uv_timer_t *timer)
{
  bsts_prog_worker_deliver(timer->data);
}

// Open the channel the pool's workers report on. Without it no worker
// starts, so a pool that cannot have one rejects its jobs.
static int bsts_prog_pool_open(BSTS_Prog_Pool *pool)
{
  int status = uv_socketpair(SOCK_STREAM, 0, pool->sockets, UV_NONBLOCK_PIPE, 0);
  if (status < 0)
  {
    return status;
  }
  pool->sending = GC_malloc_uncollectable(sizeof(pthread_mutex_t));
  if (pool->sending == NULL)
  {
    perror("GC_malloc failure in bsts_prog_pool_open");
    abort();
  }
  status = uv_translate_sys_error(pthread_mutex_init(pool->sending, NULL));
  _Bool locked = status == 0;
  if (status == 0)
  {
    status = uv_poll_init_socket(&pool->runtime->loop, &pool->poll, pool->sockets[0]);
  }
  if (status == 0)
  {
    pool->poll.data = pool;
    status = uv_poll_start(&pool->poll, UV_READABLE, bsts_prog_pool_poll);
    // The idle notification channel must not keep a completed run alive.
    uv_unref((uv_handle_t *)&pool->poll);
  }
  if (status < 0)
  {
    if (pool->poll.data == pool)
    {
      uv_poll_stop(&pool->poll);
    }
    if (locked)
    {
      pthread_mutex_destroy(pool->sending);
    }
    GC_free(pool->sending);
    pool->sending = NULL;
    close(pool->sockets[0]);
    close(pool->sockets[1]);
  }
  return status;
}

static int bsts_prog_worker_init(BSTS_Prog_Pool *pool, BSTS_Prog_Worker *worker)
{
  int status = pool->channel_status;
  if (status < 0)
  {
    return status;
  }
  worker->notify = pool->sockets[1];
  worker->sending = pool->sending;
  worker->index = (unsigned char)(worker - pool->workers);
  atomic_init(&worker->request, NULL);
  atomic_init(&worker->failure, 0);
  status = uv_timer_init(&pool->runtime->loop, &worker->watchdog);
  worker->watchdog.data = worker;
  // Check the native calls directly: libuv's wrappers for a mutex, a
  // condition and thread attributes abort where these report an error.
  _Bool locked = 0;
  _Bool waking = 0;
  if (status == 0)
  {
    status = uv_translate_sys_error(pthread_mutex_init(&worker->lock, NULL));
    locked = status == 0;
  }
  if (status == 0)
  {
    status = uv_translate_sys_error(pthread_cond_init(&worker->wake, NULL));
    waking = status == 0;
  }
  if (status == 0)
  {
    GC_allow_register_threads();
    // A worker that silently got a smaller stack than requested could
    // overflow on an admitted job.
    pthread_attr_t attr;
    pthread_attr_t *use_attr = NULL;
    if (pool->stack_size != 0)
    {
      status = uv_translate_sys_error(pthread_attr_init(&attr));
      if (status == 0)
      {
        use_attr = &attr;
        status = uv_translate_sys_error(pthread_attr_setstacksize(&attr, pool->stack_size));
      }
    }
    if (status == 0)
    {
      status = uv_translate_sys_error(pthread_create(&worker->thread, use_attr, bsts_prog_worker_main, worker));
    }
    if (use_attr != NULL)
    {
      pthread_attr_destroy(use_attr);
    }
  }
  if (status < 0)
  {
    if (waking)
    {
      pthread_cond_destroy(&worker->wake);
    }
    if (locked)
    {
      pthread_mutex_destroy(&worker->lock);
    }
  }
  return status;
}

static void bsts_prog_pool_stop(BSTS_Prog_Pool *pool)
{
  // A pool that was never asked for a worker has no slots and no channel.
  if (pool->workers == NULL)
  {
    return;
  }
  if (pool->channel_status == 0)
  {
    uv_poll_stop(&pool->poll);
  }
  for (int i = 0; i < pool->limit; i++)
  {
    BSTS_Prog_Worker *worker = &pool->workers[i];
    if (worker->initialized && worker->init_status == 0)
    {
      // ProgPool Stop and Join. The referenced watchdog kept uv_run alive
      // until every accepted request settled, so no command is pending
      // and the worker returns as soon as it sees the flag. It may still
      // be sending its last notification. Join it before anything it uses
      // is released: a condition may be destroyed only when no thread
      // waits on it, and a mutex only when it is unlocked.
      int status = bsts_prog_worker_signal(worker, 1);
      if (status == 0)
      {
        status = uv_translate_sys_error(pthread_join(worker->thread, NULL));
      }
      if (status == 0)
      {
        pthread_cond_destroy(&worker->wake);
        pthread_mutex_destroy(&worker->lock);
      }
      else
      {
        // The thread may still run, so the run cannot vouch for what it
        // leaves behind.
        fprintf(stderr, "bosatsu Prog execution fault: a worker thread could not be stopped: %s\n", uv_strerror(status));
        pool->abandoned = 1;
        if (pool->runtime->runtime_status == 0)
        {
          pool->runtime->runtime_status = status;
        }
      }
    }
  }
  // ProgPool Close and Ownership: every worker has returned, so none can
  // send on the channel again and none holds its lock.
  if (pool->channel_status == 0 && !pool->abandoned)
  {
    pthread_mutex_destroy(pool->sending);
    close(pool->sockets[0]);
    close(pool->sockets[1]);
  }
}

// Release the slots once the loop holds none of their handles.
static void bsts_prog_pool_free(BSTS_Prog_Pool *pool)
{
  if (!pool->abandoned)
  {
    GC_free(pool->sending);
    pool->sending = NULL;
    GC_free(pool->workers);
    pool->workers = NULL;
  }
}

// The first worker that can take a job now, starting the next one when
// every started worker is busy or broken. With no such worker, busy says
// whether a running job will free one. Otherwise status is why none can run.
static BSTS_Prog_Worker *bsts_prog_pool_idle(BSTS_Prog_Pool *pool, _Bool *busy, int *status)
{
  *busy = 0;
  if (pool->workers == NULL)
  {
    size_t size = (size_t)pool->limit * sizeof(BSTS_Prog_Worker);
    pool->workers = GC_malloc_uncollectable(size);
    if (pool->workers == NULL)
    {
      perror("GC_malloc failure in bsts_prog_pool_idle");
      abort();
    }
    memset(pool->workers, 0, size);
    pool->channel_status = bsts_prog_pool_open(pool);
  }
  for (int i = 0; i < pool->limit; i++)
  {
    BSTS_Prog_Worker *worker = &pool->workers[i];
    if (!worker->initialized)
    {
      worker->initialized = 1;
      worker->pool = pool;
      worker->init_status = bsts_prog_worker_init(pool, worker);
    }
    if (worker->init_status < 0)
    {
      // Thread creation can fail partway through a pool. Use the workers
      // that did start.
      *status = worker->init_status;
      continue;
    }
    int failure = atomic_load(&worker->failure);
    if (failure < 0 && atomic_load(&worker->request) == NULL)
    {
      *status = failure;
      continue;
    }
    if (atomic_load(&worker->request) == NULL)
    {
      return worker;
    }
    // A broken worker still owes delivery of its current request's error.
    *busy = 1;
  }
  return NULL;
}

static int bsts_prog_worker_post(BSTS_Prog_Worker *worker, BSTS_Prog_Job *job)
{
  // ProgRoot Completes depends on a returning native call and fair
  // loop turns. A referenced watchdog keeps the loop alive and delivers
  // even if the notification is lost or the worker fails during startup.
  uv_update_time(&worker->pool->runtime->loop);
  uint64_t period = bsts_prog_test_watchdog_ms;
  int status = uv_timer_start(&worker->watchdog, bsts_prog_worker_watchdog, period, period);
  if (status < 0)
  {
    return status;
  }

  atomic_store(&worker->request, job);
  status = bsts_prog_worker_signal(worker, 0);
  if (status < 0)
  {
    // No command reached the worker. Remove the request and stop
    // the watchdog before returning the submission error. Its lock or
    // condition is broken, so no later job may choose this worker.
    atomic_store(&worker->request, NULL);
    uv_timer_stop(&worker->watchdog);
    atomic_store(&worker->failure, status);
  }
  return status;
}

static void bsts_prog_pool_dispatch(BSTS_Prog_Pool *pool)
{
  // A halted run starts no new work. After any other runner fault both
  // pools keep serving the releases of the unwinding run.
  while (pool->pending_head != NULL && !pool->runtime->halted)
  {
    _Bool busy;
    int status = UV_EIO;
    BSTS_Prog_Worker *worker = bsts_prog_pool_idle(pool, &busy, &status);
    if (worker == NULL && busy)
    {
      return;
    }
    BSTS_Prog_Job *job = pool->pending_head;
    pool->pending_head = job->next;
    if (pool->pending_head == NULL)
    {
      pool->pending_tail = NULL;
    }
    job->next = NULL;
    job->queued = 0;
    if (worker != NULL)
    {
      status = bsts_prog_worker_post(worker, job);
    }
    if (status < 0)
    {
      // No worker can run this job and no busy slot is left to admit it
      // later, or the post to a free worker failed. Report it as a
      // failed worker would (ProgPool stranded). The model has no failed
      // post: this job fails even if another worker is still alive.
      job->suspended->job = NULL;
      job->complete(job->suspended, bsts_glob_Bosatsu_l_Prog_l_raise__error(job->error(status)));
    }
  }
}

// Remove a job that no worker has started. A running job cannot be
// withdrawn: it finishes and its fiber sees the request on resumption.
static _Bool bsts_prog_pool_unqueue(BSTS_Prog_Pool *pool, BSTS_Prog_Job *job)
{
  if (job == NULL || !job->queued)
  {
    return 0;
  }
  BSTS_Prog_Job *prev = NULL;
  for (BSTS_Prog_Job *at = pool->pending_head; at != NULL; prev = at, at = at->next)
  {
    if (at == job)
    {
      if (prev == NULL)
        pool->pending_head = job->next;
      else
        prev->next = job->next;
      if (pool->pending_tail == job)
        pool->pending_tail = prev;
      job->next = NULL;
      job->queued = 0;
      return 1;
    }
  }
  return 0;
}

static int bsts_prog_pool_submit(
    BSTS_Prog_Pool *pool,
    BSTS_Prog_Suspended *suspended,
    BValue (*work)(BValue),
    BValue (*error)(int),
    void (*complete)(BSTS_Prog_Suspended *, BValue))
{
  if (suspended->fiber->waiting != suspended)
  {
    return UV_ECANCELED;
  }
  // A suspension has one outstanding job. Accepting another could resume
  // its fiber twice.
  if (suspended->job != NULL)
  {
    return UV_EBUSY;
  }

  _Bool busy;
  int status = UV_EIO;
  BSTS_Prog_Worker *worker = bsts_prog_pool_idle(pool, &busy, &status);
  if (worker == NULL && !busy)
  {
    return status;
  }

  BSTS_Prog_Job *job = GC_malloc(sizeof(*job));
  if (job == NULL)
  {
    perror("GC_malloc failure in bsts_prog_pool_submit");
    abort();
  }
  job->suspended = suspended;
  job->work = work;
  job->error = error;
  job->complete = complete;
  atomic_init(&job->done, 0);

  if (worker != NULL)
  {
    status = bsts_prog_worker_post(worker, job);
    if (status < 0)
    {
      return status;
    }
  }
  else
  {
    // Every worker is busy. Park the job without blocking the loop.
    job->queued = 1;
    if (pool->pending_tail != NULL)
      pool->pending_tail->next = job;
    else
      pool->pending_head = job;
    pool->pending_tail = job;
  }
  suspended->job = job;
  return 0;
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
  return bsts_prog_pool_submit(&suspended->runtime->io, suspended, work, error, complete);
#endif
}

static void bsts_prog_abort_fiber(BSTS_Prog_Fiber *fiber);
static void bsts_prog_runner_fault(BSTS_Prog_Runtime *runtime, int status);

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
    // The wait never started. Unwind this fiber within its current turn.
    bsts_prog_abort_fiber(fiber);
    fiber->state = BSTS_PROG_RUNNING;
    bsts_prog_runner_fault(runtime, status);
  }
}

/*
 * Continuation frames. Pure skips Recover and Raise skips FlatMap.
 * Done => (0)
 * FlatMap(fn, tail) => (1, fn, tail)
 * Recover(fn, tail) => (2, fn, tail)
 * Acquire(use, settle, finish, tail) => (3, ...) acquire runs under the mask
 * Use(resource, settle, finish, tail) => (4, ...) the body owes one settle
 * Settle(outcome, finish, tail) => (5, ...) settle runs under the mask
 * Handler(tail) => (6, tail) a recover handler reached during cancellation
 *
 * enum Outcome: Canceled (0), Errored(error) (1), Succeeded(value) (2)
 * enum First: LeftFirst(result) (0), RightFirst(result) (1)
 * enum WaitMode: Observe (0), CancelAndWait (1)
 * enum JoinError: CyclicJoin, a single constructor without fields: unit
 * struct Owned(fiber) is its single field.
 */
enum {
  BSTS_PROG_FRAME_DONE,
  BSTS_PROG_FRAME_FLAT_MAP,
  BSTS_PROG_FRAME_RECOVER,
  BSTS_PROG_FRAME_ACQUIRE,
  BSTS_PROG_FRAME_USE,
  BSTS_PROG_FRAME_SETTLE,
  BSTS_PROG_FRAME_HANDLER
};

enum {
  BSTS_PROG_OUTCOME_CANCELED,
  BSTS_PROG_OUTCOME_ERRORED,
  BSTS_PROG_OUTCOME_SUCCEEDED
};

enum {
  BSTS_PROG_TAG_PURE,
  BSTS_PROG_TAG_RAISE,
  BSTS_PROG_TAG_FLAT_MAP,
  BSTS_PROG_TAG_RECOVER,
  BSTS_PROG_TAG_APPLY_FIX,
  BSTS_PROG_TAG_EFFECT,
  BSTS_PROG_TAG_SUSPEND,
  BSTS_PROG_TAG_REQUEST,
  BSTS_PROG_TAG_CANCEL
};

enum {
  BSTS_PROG_REQ_CEDE,
  BSTS_PROG_REQ_START,
  BSTS_PROG_REQ_JOIN_EITHER,
  BSTS_PROG_REQ_WAIT_FIBER,
  BSTS_PROG_REQ_REQUEST_CANCEL,
  BSTS_PROG_REQ_SCOPED
};

static BValue bsts_prog_request(int op, BValue payload)
{
  return alloc_enum2(BSTS_PROG_TAG_REQUEST, alloc_enum0(op), payload);
}

// A fault in the protocol itself. Well-typed programs and the library
// cannot reach one. Record it for the runner and halt: with the state in
// doubt, unwinding could run a release twice or not at all.
static void bsts_prog_fault(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber, const char *detail)
{
  fprintf(stderr, "bosatsu Prog execution fault: %s\n", detail);
  if (runtime->runtime_status == 0)
  {
    runtime->runtime_status = UV_EPROTO;
  }
  runtime->halted = 1;
  fiber->state = BSTS_PROG_FINISHED;
}

static _Bool bsts_prog_deliverable(const BSTS_Prog_Fiber *fiber)
{
  return fiber->cancel_requested && fiber->mask == 0 && !fiber->canceling;
}

// Start unwinding. A failure already in flight keeps its typed path
// through the handlers: it takes precedence over cancellation.
static void bsts_prog_deliver(BSTS_Prog_Fiber *fiber)
{
  fiber->canceling = 1;
  if (get_variant(fiber->prog) != BSTS_PROG_TAG_RAISE)
  {
    fiber->prog = alloc_enum0(BSTS_PROG_TAG_CANCEL);
  }
}

static void bsts_prog_park_join(BSTS_Prog_Fiber *fiber, BSTS_Prog_Fiber *first, BSTS_Prog_Fiber *second)
{
  BSTS_Prog_Join *join = GC_malloc(sizeof(*join));
  if (join == NULL)
  {
    perror("GC_malloc failure in bsts_prog_park_join");
    abort();
  }
  join->fiber = fiber;
  join->targets[0] = first;
  join->targets[1] = second;
  join->count = second == NULL ? 1 : 2;
  for (int i = 0; i < join->count; i++)
  {
    BSTS_Prog_Waiter *waiter = GC_malloc(sizeof(*waiter));
    if (waiter == NULL)
    {
      perror("GC_malloc failure in bsts_prog_park_join");
      abort();
    }
    BSTS_Prog_Fiber *target = join->targets[i];
    waiter->join = join;
    waiter->next = NULL;
    if (target->last_waiter == NULL)
      target->waiters = waiter;
    else
      target->last_waiter->next = waiter;
    target->last_waiter = waiter;
  }
  fiber->join = join;
  fiber->state = BSTS_PROG_WAITING;
}

// Retire a registration on every target (ProgPair: claim the record once
// and unlink both registrations).
static void bsts_prog_retire_join(BSTS_Prog_Join *join)
{
  for (int i = 0; i < join->count; i++)
  {
    BSTS_Prog_Fiber *target = join->targets[i];
    BSTS_Prog_Waiter *last = NULL;
    BSTS_Prog_Waiter **link = &target->waiters;
    while (*link != NULL)
    {
      if ((*link)->join == join)
      {
        *link = (*link)->next;
      }
      else
      {
        last = *link;
        link = &(*link)->next;
      }
    }
    target->last_waiter = last;
  }
  join->fiber->join = NULL;
}

static void bsts_prog_publish(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber, BValue outcome)
{
  // Assign the stamp in the transition that makes the outcome visible.
  fiber->outcome = outcome;
  fiber->published = 1;
  fiber->sequence = ++runtime->next_sequence;
  fiber->state = BSTS_PROG_FINISHED;
  fiber->prog = bsts_unit_value();
  fiber->stack = alloc_enum0(BSTS_PROG_FRAME_DONE);

  BSTS_Prog_Fiber *owner = fiber->owner;
  if (owner != NULL)
  {
    if (fiber->prev_child != NULL)
      fiber->prev_child->next_child = fiber->next_child;
    else
      owner->children = fiber->next_child;
    if (fiber->next_child != NULL)
      fiber->next_child->prev_child = fiber->prev_child;
    // A retained handle must not keep its finished family reachable.
    fiber->owner = NULL;
    fiber->next_child = NULL;
    fiber->prev_child = NULL;
  }

  // Detach the waiter list. Each waiter resumes its request and compares
  // publication stamps then, so delivery order cannot pick the winner.
  BSTS_Prog_Waiter *waiter = fiber->waiters;
  fiber->waiters = NULL;
  fiber->last_waiter = NULL;
  for (; waiter != NULL; waiter = waiter->next)
  {
    BSTS_Prog_Join *join = waiter->join;
    if (join->fiber->join == join)
    {
      bsts_prog_retire_join(join);
      bsts_prog_make_ready(runtime, join->fiber);
    }
  }

  if (fiber == &runtime->root)
  {
    unsigned int variant = get_variant(outcome);
    if (variant == BSTS_PROG_OUTCOME_CANCELED)
    {
      // Nothing holds the root's fiber, so only the unwind after a runner
      // fault can cancel it. The run has already failed then.
      if (runtime->runtime_status == 0)
      {
        bsts_prog_fault(runtime, fiber, "the root fiber was canceled");
      }
    }
    else
    {
      runtime->result = bsts_prog_result(variant == BSTS_PROG_OUTCOME_ERRORED, get_enum_index(outcome, 0));
    }
  }
}

// The idempotent signal shared by request_cancel and cancel.
static void bsts_prog_request_cancel(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *target)
{
  if (target->published)
  {
    return;
  }
  target->cancel_requested = 1;
  if (!bsts_prog_deliverable(target))
  {
    return;
  }
  if (target->join != NULL)
  {
    // Detach only this waiter. Its next turn starts unwinding.
    bsts_prog_retire_join(target->join);
    bsts_prog_make_ready(runtime, target);
  }
  else if (target->waiting != NULL && target->waiting->cancel != NULL)
  {
    // Consume the hook before running backend code. The backend settles
    // its native callbacks and then publishes through the token check.
    BSTS_Prog_Suspended *suspended = target->waiting;
    BSTS_Prog_Cancel_Wait cancel = suspended->cancel;
    suspended->cancel = NULL;
    suspended->withdrawn = 1;
    cancel(suspended);
  }
  // Any other wait keeps its outstanding request. The fiber sees the
  // signal when that request settles.
}

// The fiber's own operation was lost to a runner fault. It has no value
// and no typed error to continue with, so it unwinds as on cancellation
// (Failure boundaries in the design). That holds inside a protected
// region too: the operation the region needed cannot complete.
static void bsts_prog_abort_fiber(BSTS_Prog_Fiber *fiber)
{
  fiber->waiting = NULL;
  fiber->canceling = 1;
  fiber->prog = alloc_enum0(BSTS_PROG_TAG_CANCEL);
}

// Record the first runner fault and wake the run for a supervised unwind.
// Asking the root to stop is enough: each scope it unwinds stops and joins
// its own children, so every owed release still runs. Both pools stay in
// service for those releases (Failure boundaries in the design): a job
// either gets a worker or fails as its own lost operation. The run fails
// whatever outcome the root reaches.
static void bsts_prog_runner_fault(BSTS_Prog_Runtime *runtime, int status)
{
  if (runtime->runtime_status != 0)
  {
    return;
  }
  runtime->runtime_status = status;
  bsts_prog_request_cancel(runtime, &runtime->root);
}

void bsts_Bosatsu_Prog_suspended_fault(BSTS_Prog_Suspended *suspended, int status)
{
  if (suspended->fiber->waiting == suspended)
  {
    BSTS_Prog_Runtime *runtime = suspended->runtime;
    bsts_prog_abort_fiber(suspended->fiber);
    bsts_prog_make_ready(runtime, suspended->fiber);
    bsts_prog_runner_fault(runtime, status);
  }
}

// Adding waiter -> target closes a cycle exactly when target already
// reaches waiter, including a path of length zero (ProgJoins CheckWait).
// The worklist is threaded through the fibers, so the search needs no
// allocation and cannot overflow the C stack.
static _Bool bsts_prog_reaches(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *target, BSTS_Prog_Fiber *waiter)
{
  uint64_t epoch = ++runtime->visit_epoch;
  BSTS_Prog_Fiber *todo = target;
  target->visit = epoch;
  target->next_visit = NULL;
  while (todo != NULL)
  {
    BSTS_Prog_Fiber *next = todo;
    todo = next->next_visit;
    // A stale link would keep a finished fiber reachable.
    next->next_visit = NULL;
    if (next == waiter)
    {
      while (todo != NULL)
      {
        BSTS_Prog_Fiber *rest = todo->next_visit;
        todo->next_visit = NULL;
        todo = rest;
      }
      return 1;
    }
    if (next->published)
    {
      continue;
    }
    for (BSTS_Prog_Fiber *child = next->children; child != NULL; child = child->next_child)
    {
      if (child->visit != epoch)
      {
        child->visit = epoch;
        child->next_visit = todo;
        todo = child;
      }
    }
    if (next->join != NULL)
    {
      for (int i = 0; i < next->join->count; i++)
      {
        BSTS_Prog_Fiber *joined = next->join->targets[i];
        if (joined->visit != epoch)
        {
          joined->visit = epoch;
          joined->next_visit = todo;
          todo = joined;
        }
      }
    }
  }
  return 0;
}

// frame is the Use frame on top of the stack.
static void bsts_prog_start_settle(BSTS_Prog_Fiber *fiber, BValue body, BValue frame)
{
  fiber->mask += 1;
  fiber->stack = alloc_enum3(
      BSTS_PROG_FRAME_SETTLE, body, get_enum_index(frame, 2), get_enum_index(frame, 3));
  fiber->prog = call_fn1(get_enum_index(frame, 1), get_enum_index(frame, 0));
}

// Decide between delivery and cancellation and apply finish in one
// transition (ProgScope Handoff).
static void bsts_prog_handoff(BSTS_Prog_Fiber *fiber, BValue body, BValue settled, BValue finish)
{
  if (bsts_prog_deliverable(fiber))
  {
    fiber->canceling = 1;
  }
  _Bool unwinding = fiber->canceling && fiber->mask == 0;
  if (unwinding && get_variant(body) == BSTS_PROG_OUTCOME_SUCCEEDED)
  {
    body = alloc_enum0(BSTS_PROG_OUTCOME_CANCELED);
  }
  BValue out = call_fn2(finish, body, settled);
  unsigned int variant = get_variant(out);
  if (variant == BSTS_PROG_OUTCOME_ERRORED)
  {
    fiber->prog = bsts_glob_Bosatsu_l_Prog_l_raise__error(get_enum_index(out, 0));
  }
  else if (variant == BSTS_PROG_OUTCOME_SUCCEEDED && !unwinding)
  {
    fiber->prog = bsts_glob_Bosatsu_l_Prog_l_pure(get_enum_index(out, 0));
  }
  else
  {
    // Cancellation at this scope. Once unwinding has started a success
    // cannot be delivered.
    fiber->cancel_requested = 1;
    fiber->canceling = 1;
    fiber->prog = alloc_enum0(BSTS_PROG_TAG_CANCEL);
  }
}

// Make the children of the innermost acquisition runnable, in the order
// they were reserved.
static void bsts_prog_commit(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber)
{
  BSTS_Prog_Reservation *reserved = fiber->reservations;
  fiber->reservations = reserved->outer;
  BSTS_Prog_Fiber *child = reserved->first;
  while (child != NULL)
  {
    BSTS_Prog_Fiber *next = child->next_reserved;
    child->next_reserved = NULL;
    bsts_prog_make_ready(runtime, child);
    child = next;
  }
}

// No child code has run and no child outcome is owed.
static void bsts_prog_discard(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber)
{
  BSTS_Prog_Reservation *reserved = fiber->reservations;
  fiber->reservations = reserved->outer;
  BSTS_Prog_Fiber *child = reserved->first;
  while (child != NULL)
  {
    BSTS_Prog_Fiber *next = child->next_reserved;
    child->next_reserved = NULL;
    bsts_prog_publish(runtime, child, alloc_enum0(BSTS_PROG_OUTCOME_CANCELED));
    child = next;
  }
}

// A fiber never finishes before the fibers it owns. Every scope joins
// its children in its release, so only a release cut short by a runner
// fault leaves any here. Stop them all, then wait for one in place of
// that release. The fiber keeps its program and reaches this point again
// on its next turn.
static _Bool bsts_prog_join_children(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber)
{
  BSTS_Prog_Fiber *first = fiber->children;
  if (first == NULL)
  {
    return 0;
  }
  bsts_prog_park_join(fiber, first, NULL);
  for (BSTS_Prog_Fiber *child = first; child != NULL;)
  {
    BSTS_Prog_Fiber *next = child->next_child;
    bsts_prog_request_cancel(runtime, child);
    child = next;
  }
  return 1;
}

static void bsts_prog_succeed(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber, BValue value)
{
  BValue frame = fiber->stack;
  switch (get_variant(frame))
  {
  case BSTS_PROG_FRAME_DONE:
    if (bsts_prog_join_children(runtime, fiber))
    {
      break;
    }
    bsts_prog_publish(runtime, fiber, alloc_enum1(BSTS_PROG_OUTCOME_SUCCEEDED, value));
    break;
  case BSTS_PROG_FRAME_FLAT_MAP:
    fiber->stack = get_enum_index(frame, 1);
    fiber->prog = call_fn1(get_enum_index(frame, 0), value);
    break;
  case BSTS_PROG_FRAME_RECOVER:
    fiber->stack = get_enum_index(frame, 1);
    break;
  case BSTS_PROG_FRAME_ACQUIRE:
    // Install the settlement frame and commit the reserved children
    // before unmasking, even if a request is pending.
    bsts_prog_commit(runtime, fiber);
    fiber->stack = alloc_enum4(
        BSTS_PROG_FRAME_USE, value, get_enum_index(frame, 1), get_enum_index(frame, 2), get_enum_index(frame, 3));
    fiber->mask -= 1;
    if (bsts_prog_deliverable(fiber))
    {
      // A request that is now deliverable skips the body.
      bsts_prog_deliver(fiber);
    }
    else
    {
      fiber->prog = call_fn1(get_enum_index(frame, 0), value);
    }
    break;
  case BSTS_PROG_FRAME_USE:
    bsts_prog_start_settle(fiber, alloc_enum1(BSTS_PROG_OUTCOME_SUCCEEDED, value), frame);
    break;
  case BSTS_PROG_FRAME_SETTLE:
    fiber->stack = get_enum_index(frame, 2);
    fiber->mask -= 1;
    bsts_prog_handoff(fiber, get_enum_index(frame, 0), value, get_enum_index(frame, 1));
    break;
  case BSTS_PROG_FRAME_HANDLER:
    // The handler recovered. Resume cancellation and skip the success
    // continuations outside it.
    fiber->stack = get_enum_index(frame, 0);
    fiber->mask -= 1;
    fiber->prog = alloc_enum0(BSTS_PROG_TAG_CANCEL);
    break;
  default:
    bsts_prog_fault(runtime, fiber, "invalid Prog frame");
    break;
  }
}

static void bsts_prog_fail(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber, BValue error)
{
  BValue frame = fiber->stack;
  switch (get_variant(frame))
  {
  case BSTS_PROG_FRAME_DONE:
    if (bsts_prog_join_children(runtime, fiber))
    {
      break;
    }
    bsts_prog_publish(runtime, fiber, alloc_enum1(BSTS_PROG_OUTCOME_ERRORED, error));
    break;
  case BSTS_PROG_FRAME_FLAT_MAP:
    fiber->stack = get_enum_index(frame, 1);
    break;
  case BSTS_PROG_FRAME_RECOVER:
    if (fiber->canceling && fiber->mask == 0)
    {
      // A real failure crossed a handler during cancellation. Run it
      // masked, including its binds and finalizers.
      fiber->mask += 1;
      fiber->stack = alloc_enum1(BSTS_PROG_FRAME_HANDLER, get_enum_index(frame, 1));
    }
    else
    {
      fiber->stack = get_enum_index(frame, 1);
    }
    fiber->prog = call_fn1(get_enum_index(frame, 0), error);
    break;
  case BSTS_PROG_FRAME_ACQUIRE:
    // A failed acquisition owes no release.
    bsts_prog_discard(runtime, fiber);
    fiber->stack = get_enum_index(frame, 3);
    fiber->mask -= 1;
    // A request that waited out the acquisition is deliverable here
    // with the failure in flight. The failure keeps its path, so the
    // handlers it crosses run masked.
    if (bsts_prog_deliverable(fiber))
    {
      bsts_prog_deliver(fiber);
    }
    break;
  case BSTS_PROG_FRAME_USE:
    bsts_prog_start_settle(fiber, alloc_enum1(BSTS_PROG_OUTCOME_ERRORED, error), frame);
    break;
  case BSTS_PROG_FRAME_HANDLER:
    fiber->stack = get_enum_index(frame, 0);
    fiber->mask -= 1;
    break;
  case BSTS_PROG_FRAME_SETTLE:
    // settle has type forall f. Prog[f, y]
    bsts_prog_fault(runtime, fiber, "settle raised an error");
    break;
  default:
    bsts_prog_fault(runtime, fiber, "invalid Prog frame");
    break;
  }
}

static void bsts_prog_unwind(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber)
{
  BValue frame = fiber->stack;
  switch (get_variant(frame))
  {
  case BSTS_PROG_FRAME_DONE:
    if (bsts_prog_join_children(runtime, fiber))
    {
      break;
    }
    bsts_prog_publish(runtime, fiber, alloc_enum0(BSTS_PROG_OUTCOME_CANCELED));
    break;
  case BSTS_PROG_FRAME_FLAT_MAP:
  case BSTS_PROG_FRAME_RECOVER:
    fiber->stack = get_enum_index(frame, 1);
    break;
  case BSTS_PROG_FRAME_USE:
    bsts_prog_start_settle(fiber, alloc_enum0(BSTS_PROG_OUTCOME_CANCELED), frame);
    break;
  // Only a runner fault brings an unwind to the next three frames. It
  // aborts a fiber inside a protected region, and a scope there whose
  // child was aborted finishes as canceled. Without a fault the library
  // never cancels under a mask.
  case BSTS_PROG_FRAME_HANDLER:
    fiber->stack = get_enum_index(frame, 0);
    fiber->mask -= 1;
    break;
  case BSTS_PROG_FRAME_ACQUIRE:
    bsts_prog_discard(runtime, fiber);
    fiber->stack = get_enum_index(frame, 3);
    fiber->mask -= 1;
    break;
  case BSTS_PROG_FRAME_SETTLE:
    if (runtime->runtime_status == 0)
    {
      bsts_prog_fault(runtime, fiber, "settle was canceled");
      break;
    }
    // The fault stopped this release partway. Its scope has no settlement
    // to hand off, so the unwind continues outward. The children the
    // release would have joined are joined before this fiber finishes.
    fiber->stack = get_enum_index(frame, 2);
    fiber->mask -= 1;
    break;
  default:
    bsts_prog_fault(runtime, fiber, "invalid Prog frame");
    break;
  }
}

static void bsts_prog_perform(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber, BValue request)
{
  BValue payload = get_enum_index(request, 1);
  switch (get_variant(get_enum_index(request, 0)))
  {
  case BSTS_PROG_REQ_CEDE:
    fiber->prog = bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
    bsts_prog_make_ready(runtime, fiber);
    break;
  case BSTS_PROG_REQ_START:
  {
    BSTS_Prog_Reservation *reserved = fiber->reservations;
    if (reserved == NULL)
    {
      bsts_prog_fault(runtime, fiber, "start outside an acquisition");
      break;
    }
    BSTS_Prog_Fiber *child = GC_malloc(sizeof(*child));
    if (child == NULL)
    {
      perror("GC_malloc failure in bsts_prog_perform");
      abort();
    }
    child->prog = payload;
    child->stack = alloc_enum0(BSTS_PROG_FRAME_DONE);
    child->state = BSTS_PROG_RESERVED;
    child->outcome = bsts_unit_value();
    // Install the owner edge with the reservation. The child stays
    // parked until its scope commits it.
    child->owner = fiber;
    child->next_child = fiber->children;
    if (fiber->children != NULL)
      fiber->children->prev_child = child;
    fiber->children = child;
    if (reserved->last != NULL)
      reserved->last->next_reserved = child;
    else
      reserved->first = child;
    reserved->last = child;
    fiber->prog = bsts_glob_Bosatsu_l_Prog_l_pure(BSTS_VALUE_FROM_PTR(child));
    break;
  }
  case BSTS_PROG_REQ_JOIN_EITHER:
  {
    // Inspect both outcomes and register the wait in one transition. The
    // earlier publication wins. A woken fiber runs this request again.
    BSTS_Prog_Fiber *left = BSTS_PTR(BSTS_Prog_Fiber, get_struct_index(payload, 0));
    BSTS_Prog_Fiber *right = BSTS_PTR(BSTS_Prog_Fiber, get_struct_index(payload, 1));
    if (left->published && (!right->published || left == right || left->sequence < right->sequence))
    {
      fiber->prog = bsts_glob_Bosatsu_l_Prog_l_pure(alloc_enum1(0, left->outcome));
    }
    else if (right->published)
    {
      fiber->prog = bsts_glob_Bosatsu_l_Prog_l_pure(alloc_enum1(1, right->outcome));
    }
    else
    {
      bsts_prog_park_join(fiber, left, left == right ? NULL : right);
    }
    break;
  }
  case BSTS_PROG_REQ_WAIT_FIBER:
  {
    BSTS_Prog_Fiber *target = BSTS_PTR(BSTS_Prog_Fiber, get_struct_index(payload, 0));
    _Bool cancel = bsts_tag_of(get_struct_index(payload, 1)) == 1;
    if (target->published)
    {
      fiber->prog = bsts_glob_Bosatsu_l_Prog_l_pure(target->outcome);
    }
    else if (bsts_prog_reaches(runtime, target, fiber))
    {
      // A rejected wait changes nothing (ProgJoins RejectIsAtomic).
      fiber->prog = bsts_glob_Bosatsu_l_Prog_l_raise__error(bsts_unit_value());
    }
    else
    {
      // Validate the edge, register the waiter and signal in one
      // transition.
      bsts_prog_park_join(fiber, target, NULL);
      if (cancel)
      {
        bsts_prog_request_cancel(runtime, target);
      }
    }
    break;
  }
  case BSTS_PROG_REQ_REQUEST_CANCEL:
    bsts_prog_request_cancel(runtime, BSTS_PTR(BSTS_Prog_Fiber, payload));
    fiber->prog = bsts_glob_Bosatsu_l_Prog_l_pure(bsts_unit_value());
    break;
  case BSTS_PROG_REQ_SCOPED:
  {
    BSTS_Prog_Reservation *reserved = GC_malloc(sizeof(*reserved));
    if (reserved == NULL)
    {
      perror("GC_malloc failure in bsts_prog_perform");
      abort();
    }
    reserved->outer = fiber->reservations;
    fiber->reservations = reserved;
    fiber->mask += 1;
    fiber->stack = alloc_enum4(
        BSTS_PROG_FRAME_ACQUIRE,
        get_struct_index(payload, 1),
        get_struct_index(payload, 2),
        get_struct_index(payload, 3),
        fiber->stack);
    fiber->prog = get_struct_index(payload, 0);
    break;
  }
  default:
    bsts_prog_fault(runtime, fiber, "invalid Prog request");
    break;
  }
}

// Bound each turn so timers, IO and the other fibers still get service
// while a fiber stays ready. Count discarded recovery and flat_map frames
// too. ProgLoop models fair turns. The C timer regression checks this budget.
enum { BSTS_PROG_TURN_STEPS = 1024 };

static int bsts_prog_fiber_turn(BSTS_Prog_Runtime *runtime, BSTS_Prog_Fiber *fiber)
{
  fiber->state = BSTS_PROG_RUNNING;
  // Check on resumption and at each scheduling boundary.
  if (bsts_prog_deliverable(fiber))
  {
    bsts_prog_deliver(fiber);
  }
  int steps = 0;
  for (; steps < BSTS_PROG_TURN_STEPS && fiber->state == BSTS_PROG_RUNNING; steps++)
  {
    unsigned int tag = get_variant(fiber->prog);
    switch (tag)
    {
    case BSTS_PROG_TAG_PURE:
      bsts_prog_succeed(runtime, fiber, get_enum_index(fiber->prog, 0));
      break;
    case BSTS_PROG_TAG_RAISE:
      bsts_prog_fail(runtime, fiber, get_enum_index(fiber->prog, 0));
      break;
    case BSTS_PROG_TAG_FLAT_MAP:
    case BSTS_PROG_TAG_RECOVER:
      // Stack frames 1 and 2 handle a success and an error respectively.
      fiber->stack = alloc_enum2(tag - 1, get_enum_index(fiber->prog, 1), fiber->stack);
      fiber->prog = get_enum_index(fiber->prog, 0);
      break;
    case BSTS_PROG_TAG_APPLY_FIX:
      fiber->prog = bsts_prog_step_fix(get_enum_index(fiber->prog, 0), get_enum_index(fiber->prog, 1));
      break;
    case BSTS_PROG_TAG_EFFECT:
    {
      // Check before starting an effect.
      if (bsts_prog_deliverable(fiber))
      {
        bsts_prog_deliver(fiber);
        break;
      }
      BValue arg = get_enum_index(fiber->prog, 0);
      BValue fn = get_enum_index(fiber->prog, 1);
      BValue result = call_fn1(fn, arg);
      if (get_variant(result) == BSTS_PROG_TAG_SUSPEND)
      {
        bsts_prog_runtime_suspend(runtime, fiber, result);
      }
      else
      {
        fiber->prog = result;
      }
      break;
    }
    case BSTS_PROG_TAG_REQUEST:
      if (bsts_prog_deliverable(fiber))
      {
        bsts_prog_deliver(fiber);
      }
      else
      {
        bsts_prog_perform(runtime, fiber, fiber->prog);
      }
      break;
    case BSTS_PROG_TAG_CANCEL:
      bsts_prog_unwind(runtime, fiber);
      break;
    default:
      fprintf(stderr, "bosatsu Prog execution fault: invalid Prog tag: %u\n", tag);
      if (runtime->runtime_status == 0)
      {
        runtime->runtime_status = UV_EPROTO;
      }
      runtime->halted = 1;
      fiber->state = BSTS_PROG_FINISHED;
      break;
    }
  }

  if (fiber->state == BSTS_PROG_RUNNING)
  {
    bsts_prog_make_ready(runtime, fiber);
  }
  return steps;
}

static void bsts_prog_ready_cb(uv_idle_t *handle)
{
  BSTS_Prog_Runtime *runtime = handle->data;
  // Bound the total work of one loop iteration as well as each turn. A
  // turn is never cut short, so a callback runs fewer than two budgets.
  int steps = 0;
  while (steps < BSTS_PROG_TURN_STEPS && runtime->ready_head != NULL && !runtime->halted)
  {
    BSTS_Prog_Fiber *fiber = runtime->ready_head;
    runtime->ready_head = fiber->next_ready;
    if (runtime->ready_head == NULL)
    {
      runtime->ready_tail = NULL;
    }
    fiber->next_ready = NULL;
    steps += bsts_prog_fiber_turn(runtime, fiber);
  }
  // Stop on the transition to empty so the loop can sleep.
  if (runtime->ready_head == NULL || runtime->halted)
  {
    uv_idle_stop(handle);
  }
  // Every scope has joined its children before the root has its outcome,
  // and a halted run steps nothing, so no fiber can use a resource from
  // here on. A child process the program left running would hold the loop
  // open through its watcher until it exited by itself. Stop those now.
  // A halted run can still accept a launch from a worker. That completion
  // readies its fiber, so this callback runs again and stops that child.
  // The handles wait until the loop has delivered its last native request.
  if (runtime->root.published || runtime->halted)
  {
    bsts_prog_teardown(runtime, BSTS_PROG_TEARDOWN_STOP);
  }
}

static BValue bsts_prog_cede_request(void)
{
  return bsts_prog_request(BSTS_PROG_REQ_CEDE, bsts_unit_value());
}

#if defined(_WIN32)
// This build has no worker pool. It offers only cooperative execution:
// yield first, then evaluate on the loop.
static BValue bsts_prog_compute_local(BValue *slots, BValue unit)
{
  return bsts_glob_Bosatsu_l_Prog_l_pure(call_fn1(slots[0], unit));
}

BValue bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_compute(BValue thunk)
{
  BValue captures[1] = {thunk};
  return bsts_glob_Bosatsu_l_Prog_l_flat__map(
      bsts_prog_cede_request(), alloc_closure1(1, captures, bsts_prog_compute_local));
}
#else
// A compute worker evaluates only thunk(()). It never runs a Prog
// continuation, touches a handle or submits more work.
static BValue bsts_prog_compute_work(BValue thunk)
{
  return bsts_glob_Bosatsu_l_Prog_l_pure(call_fn1(thunk, bsts_unit_value()));
}

static BValue bsts_prog_compute_error(int status)
{
  return bsts_integer_from_int(status);
}

static void bsts_prog_compute_complete(BSTS_Prog_Suspended *suspended, BValue result)
{
  if (get_variant(result) != BSTS_PROG_TAG_PURE)
  {
    // compute has no error value to carry a lost worker. Evaluating the
    // thunk here instead could stall every timer, IO completion and
    // cancellation, so the run fails.
    int status = (int)bsts_integer_to_int32(get_enum_index(result, 0));
    fprintf(stderr, "bosatsu Prog execution fault: compute worker failed: %s\n", uv_strerror(status));
    bsts_Bosatsu_Prog_suspended_fault(suspended, status);
    return;
  }
  bsts_Bosatsu_Prog_suspended_result(suspended, result);
}

static void bsts_prog_compute_cancel(BSTS_Prog_Suspended *suspended)
{
  // Withdraw a job that no worker has started. A running thunk cannot be
  // interrupted: its fiber resumes as canceled when the thunk returns.
  if (bsts_prog_pool_unqueue(&suspended->runtime->compute, suspended->job))
  {
    suspended->job = NULL;
    bsts_Bosatsu_Prog_suspended_success(suspended, bsts_unit_value());
  }
}

static int bsts_prog_compute_start(BSTS_Prog_Suspended *suspended)
{
  int status = bsts_prog_pool_submit(
      &suspended->runtime->compute,
      suspended,
      bsts_prog_compute_work,
      bsts_prog_compute_error,
      bsts_prog_compute_complete);
  if (status == 0)
  {
    bsts_Bosatsu_Prog_suspended_on_cancel_only(suspended, bsts_prog_compute_cancel);
  }
  else
  {
    fprintf(stderr, "bosatsu Prog execution fault: no compute worker can run: %s\n", uv_strerror(status));
  }
  return status;
}

static BValue bsts_prog_compute_effect(BValue thunk)
{
  return bsts_Bosatsu_Prog_suspend(thunk, bsts_prog_compute_start);
}

BValue bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_compute(BValue thunk)
{
  static const BSTS_Closure effect = BSTS_STATIC_FN_INIT(1, bsts_prog_compute_effect);
  return bsts_prog_effect(thunk, &effect);
}
#endif

BValue bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_cede(void)
{
  return bsts_prog_cede_request();
}

BValue bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_start(BValue prog)
{
  return bsts_prog_request(BSTS_PROG_REQ_START, prog);
}

BValue bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_join__either(BValue left, BValue right)
{
  return bsts_prog_request(BSTS_PROG_REQ_JOIN_EITHER, alloc_struct2(left, right));
}

BValue bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_wait__fiber(BValue fiber, BValue mode)
{
  return bsts_prog_request(BSTS_PROG_REQ_WAIT_FIBER, alloc_struct2(fiber, mode));
}

BValue bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_request__cancel(BValue fiber)
{
  return bsts_prog_request(BSTS_PROG_REQ_REQUEST_CANCEL, fiber);
}

BValue bsts_glob_Bosatsu_l_Prog_l_Concurrent_l_scoped(BValue acquire, BValue use, BValue settle, BValue finish)
{
  return bsts_prog_request(BSTS_PROG_REQ_SCOPED, alloc_struct4(acquire, use, settle, finish));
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

#if !defined(_WIN32)
// Pure code can recurse as deeply on a worker as on the main thread, so
// compute workers get the main stack's limit, up to a cap that bounds the
// address space each worker reserves. An unlimited or unreadable limit
// gets the cap too: the platform's default thread stack is smaller than
// the usual main stack.
static size_t bsts_prog_compute_stack_size(void)
{
  enum { BSTS_PROG_MAX_STACK = 64 * 1024 * 1024 };
  struct rlimit limit;
  long page = sysconf(_SC_PAGESIZE);
  size_t unit = page > 0 ? (size_t)page : 4096;
  size_t size = BSTS_PROG_MAX_STACK;
  if (getrlimit(RLIMIT_STACK, &limit) == 0 && limit.rlim_cur != RLIM_INFINITY && limit.rlim_cur < BSTS_PROG_MAX_STACK)
  {
    size = (size_t)limit.rlim_cur;
  }
  if (size < PTHREAD_STACK_MIN)
  {
    size = PTHREAD_STACK_MIN;
  }
  return (size + unit - 1) / unit * unit;
}

unsigned int bsts_Bosatsu_Prog_available_cpus(void)
{
#if UV_VERSION_HEX >= ((1 << 16) | (44 << 8))
  return uv_available_parallelism();
#else
  // A system libuv older than 1.44 cannot report the CPU budget.
  long online = sysconf(_SC_NPROCESSORS_ONLN);
  return online < 1 ? 1 : (unsigned int)online;
#endif
}

static int bsts_prog_compute_workers(void)
{
  return bsts_Bosatsu_Prog_compute_worker_limit(
      getenv("BOSATSU_WORKER_THREADS"), bsts_Bosatsu_Prog_available_cpus());
}
#endif

int bsts_Bosatsu_Prog_compute_worker_limit(const char *requested, unsigned int cpus)
{
  // Accept decimal digits only. strtol would also take a sign, leading
  // spaces and a prefix of "8 threads".
  int asked = 0;
  for (const char *at = requested; at != NULL && *at != '\0'; at++)
  {
    if (*at < '0' || *at > '9')
    {
      asked = 0;
      break;
    }
    // Stop growing once past the bound, so a long number cannot overflow.
    if (asked <= BSTS_PROG_MAX_WORKERS)
    {
      asked = asked * 10 + (*at - '0');
    }
  }
  if (asked > 0)
  {
    return asked > BSTS_PROG_MAX_WORKERS ? BSTS_PROG_MAX_WORKERS : asked;
  }
  return cpus > BSTS_PROG_MAX_WORKERS ? BSTS_PROG_MAX_WORKERS : cpus < 1 ? 1 : (int)cpus;
}

static BSTS_Prog_Test_Result bsts_Bosatsu_Prog_run(BValue prog)
{
  BSTS_Prog_Runtime runtime = {
    .root = {
      .prog = prog,
      .stack = alloc_enum0(BSTS_PROG_FRAME_DONE),
      .state = BSTS_PROG_READY,
      .outcome = bsts_unit_value(),
    },
    .result = bsts_prog_result(1, prog),
  };

  int init_result = uv_loop_init(&runtime.loop);
  if (init_result != 0)
  {
    fprintf(stderr, "bosatsu Prog execution fault: uv_loop_init failed: %s\n", uv_strerror(init_result));
    return bsts_prog_result(1, prog);
  }

#if !defined(_WIN32)
  // Workers start on first use, so a run that needs none creates no thread.
  // Each pool allocates its slots and opens its channel when it is first
  // asked for a worker.
  runtime.io.runtime = &runtime;
  runtime.io.limit = 1;
  runtime.compute.runtime = &runtime;
  runtime.compute.limit = bsts_prog_compute_workers();
  runtime.compute.stack_size = bsts_prog_compute_stack_size();
#endif

  // The root withdrawal hook can find this run from its loop callbacks.
  // The runtime stays on this registered stack until the loop is closed.
  runtime.loop.data = &runtime;
  runtime.runtime_status = uv_idle_init(&runtime.loop, &runtime.ready);
  if (runtime.runtime_status == 0)
  {
    runtime.ready.data = &runtime;
    bsts_prog_make_ready(&runtime, &runtime.root);
  }

  if (runtime.runtime_status == 0)
  {
#if !defined(_WIN32)
    bsts_prog_write_signals(1);
#endif
    // The root can reach its result while the program still holds child
    // processes and handles. The ready callback stops and collects those
    // children at that point, so a raw spawn does not keep this run alive:
    // a program that needs its child to finish must wait for it. The loop
    // then returns once every accepted native request has been delivered.
    int loop_status = uv_run(&runtime.loop, UV_RUN_DEFAULT);
    if (runtime.runtime_status == 0)
    {
      runtime.runtime_status = loop_status;
    }
    // Nothing native is in flight now, so no worker or watcher can still
    // be using a descriptor that the release closes. Stopping again covers
    // a loop that ended without the root's outcome.
    bsts_prog_teardown(&runtime, BSTS_PROG_TEARDOWN_STOP);
    bsts_prog_teardown(&runtime, BSTS_PROG_TEARDOWN_RELEASE);
#if !defined(_WIN32)
    bsts_prog_pool_stop(&runtime.io);
    bsts_prog_pool_stop(&runtime.compute);
    bsts_prog_write_signals(0);
#endif
  }
  else
  {
    fprintf(stderr, "bosatsu Prog execution fault: failed to start libuv runner: %s\n", uv_strerror(runtime.runtime_status));
  }

  // All accepted effects settle through their native callbacks before
  // releasing their request roots. At teardown the workers are joined.
  // Drain the remaining libuv handle closes before this stack frame ends.
  int close_status = bsts_prog_close_loop(&runtime);
#if !defined(_WIN32)
  // The workers are joined and the loop holds none of their handles now.
  // A loop that would not close keeps its handles, so leave the slots.
  if (close_status == 0)
  {
    bsts_prog_pool_free(&runtime.io);
    bsts_prog_pool_free(&runtime.compute);
  }
#endif

  if (runtime.runtime_status != 0 || close_status != 0 || !runtime.root.published)
  {
    return bsts_prog_result(1, prog);
  }
  return runtime.result;
}

int bsts_Bosatsu_Prog_run_main(BValue main_fn, int argc, char **argv)
{
  BValue arg_list = bsts_list_empty();
  for (int i = argc; i > 0; i--)
  {
    // The OS hands us bytes, which may not be UTF-8. main gets a List[String]
    // before any Prog runs, so there is no IOError to raise: replace invalid
    // bytes with U+FFFD, as the JVM launcher does.
    BValue arg = bsts_string_from_utf8_lossy(strlen(argv[i - 1]), argv[i - 1]);
    arg_list = bsts_list_cons(arg, arg_list);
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
  BValue arg_list = bsts_list_empty();
  return bsts_Bosatsu_Prog_run(call_fn1(test_fn, arg_list));
}
