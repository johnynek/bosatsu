#ifndef BOSATSU_EXT_BOSATSU_L_PROG_INTERNAL_H
#define BOSATSU_EXT_BOSATSU_L_PROG_INTERNAL_H

#include "bosatsu_runtime.h"

#include <uv.h>

typedef struct BSTS_Prog_Suspended BSTS_Prog_Suspended;

typedef int (*BSTS_Prog_Suspend_Start)(BSTS_Prog_Suspended *suspended);
typedef void (*BSTS_Prog_Cancel_Wait)(BSTS_Prog_Suspended *suspended);

BValue bsts_Bosatsu_Prog_suspend(BValue request, BSTS_Prog_Suspend_Start start);
BValue bsts_Bosatsu_Prog_suspended_request(BSTS_Prog_Suspended *suspended);
uv_loop_t *bsts_Bosatsu_Prog_suspended_loop(BSTS_Prog_Suspended *suspended);
// Loop-owned storage for the C IO backend. It is scanned for GC roots.
void **bsts_Bosatsu_Prog_io_state(BSTS_Prog_Suspended *suspended);

// How the IO backend gives up what a run still owns when it ends. Both
// phases can run more than once, and each returns zero or the libuv error
// of the first failure so far. A failure is a runner fault: the run fails
// whatever outcome the root reached.
typedef enum {
  // On the loop, after each ready callback once the root has its outcome
  // or the run has halted, and again after the loop. No fiber takes
  // another step. The backend stops and collects whatever would otherwise
  // keep the loop alive.
  BSTS_PROG_TEARDOWN_STOP,
  // After the loop has delivered its last native request. The backend
  // releases everything else.
  BSTS_PROG_TEARDOWN_RELEASE
} BSTS_Prog_Teardown_Phase;

typedef int (*BSTS_Prog_Teardown)(void *io_state, BSTS_Prog_Teardown_Phase phase);

// Register the teardown of this run's io_state.
void bsts_Bosatsu_Prog_on_teardown(BSTS_Prog_Suspended *suspended, BSTS_Prog_Teardown teardown);
// Register how to withdraw this native wait. Fiber cancellation consumes
// the hook, and so does cancel_root_wait, which interrupts the root's wait
// without canceling it. The backend then settles its native callbacks and
// publishes once: suspended_interrupted if it stopped because it was
// asked to, or the operation's own result if that arrived first.
void bsts_Bosatsu_Prog_suspended_on_cancel(BSTS_Prog_Suspended *suspended, BSTS_Prog_Cancel_Wait cancel);
_Bool bsts_Bosatsu_Prog_cancel_root_wait(uv_loop_t *loop);
void bsts_Bosatsu_Prog_suspended_success(BSTS_Prog_Suspended *suspended, BValue value);
void bsts_Bosatsu_Prog_suspended_error(BSTS_Prog_Suspended *suspended, BValue error);
// Confirm a withdrawal. A fiber being canceled resumes as canceled. A
// root interrupted by cancel_root_wait resumes with `error`. A failure of
// the operation itself goes through suspended_error instead, and then
// takes precedence over the cancellation.
void bsts_Bosatsu_Prog_suspended_interrupted(BSTS_Prog_Suspended *suspended, BValue error);
// Publish a constructed Pure or Raise. Completion runs on the loop.
void bsts_Bosatsu_Prog_suspended_result(BSTS_Prog_Suspended *suspended, BValue result);

// How many compute workers a run may start. `requested` is the value of
// BOSATSU_WORKER_THREADS, or NULL when it is unset. A positive decimal
// integer sets the count. Anything else is ignored, and the count is then
// `cpus`, the CPUs available to this process, reduced so that the workers
// hold at most a quarter of `descriptors`, the most descriptors the
// process may have open, or zero if that is unknown or unlimited. The
// count is at least one and at most 256.
int bsts_Bosatsu_Prog_compute_worker_limit(const char *requested, unsigned int cpus, unsigned long descriptors);

// One outstanding native IO operation for this suspension. A second
// submission before the first completes returns UV_EBUSY. Work runs on the
// IO worker, returns Pure or Raise and can use managed values. A request
// that finds the worker busy waits its turn without blocking the loop.
// The error mapper runs on the loop.
int bsts_Bosatsu_Prog_suspended_submit_io(
    BSTS_Prog_Suspended *suspended,
    BValue (*work)(BValue),
    BValue (*error)(int),
    void (*complete)(BSTS_Prog_Suspended *, BValue));

#endif
