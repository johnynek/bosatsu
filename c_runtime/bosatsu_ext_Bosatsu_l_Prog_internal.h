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
// Internal withdrawal of the root's current native wait. Fiber cancellation
// will use the same hook when it can address other fibers.
void bsts_Bosatsu_Prog_suspended_on_cancel(BSTS_Prog_Suspended *suspended, BSTS_Prog_Cancel_Wait cancel);
_Bool bsts_Bosatsu_Prog_cancel_root_wait(uv_loop_t *loop);
void bsts_Bosatsu_Prog_suspended_success(BSTS_Prog_Suspended *suspended, BValue value);
void bsts_Bosatsu_Prog_suspended_error(BSTS_Prog_Suspended *suspended, BValue error);
// Publish a constructed Pure or Raise. Completion runs on the loop.
void bsts_Bosatsu_Prog_suspended_result(BSTS_Prog_Suspended *suspended, BValue result);

// Single outstanding native IO operation for the root. Work returns Pure or
// Raise and can use managed values. The error mapper runs on the loop.
int bsts_Bosatsu_Prog_suspended_submit_io(
    BSTS_Prog_Suspended *suspended,
    BValue (*work)(BValue),
    BValue (*error)(int),
    void (*complete)(BSTS_Prog_Suspended *, BValue));

#endif
