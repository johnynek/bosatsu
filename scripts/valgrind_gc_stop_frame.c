// Preloaded by scripts/test_c_valgrind.sh into programs run under Memcheck.
// It is not part of the runtime and no shipped program loads it.
//
// The collector stops each thread with a signal (SIGPWR on Linux) and scans
// the stopped thread's stack, from the signal handler up to the stack base.
// Valgrind builds the frame for that handler itself. On x86-64 it places the
// frame at
//
//   rsp = round_down(SP - 128 - sizeof(frame), 16) - 8
//
// where SP is the interrupted stack pointer and 128 is the red zone, but it
// reports the range [rsp - 128, rsp - 128 + sizeof(frame)) to Memcheck: 128
// bytes too low. The top 128 bytes of the frame and the 8 to 23 bytes of
// padding above it stay unaddressable for Memcheck, although they lie inside
// the part of the stack the collector has to scan. Memcheck then reports
//
//   Invalid read of size 8
//      at GC_mark_from
//   Address ... is on thread N's stack
//
// for a program that did nothing wrong. A program with no collector shows
// the same unaddressable words after any signal.
//
// This file wraps the handler of the suspend signal. While the handler runs,
// which is the whole time the thread is stopped, the at most 152 bytes below
// the interrupted thread's red zone are addressable. When the handler
// returns they are unaddressable again. Every other address keeps the state
// Memcheck gave it, so a read by the collector anywhere else is still an
// error.
#define _GNU_SOURCE
#include <dlfcn.h>
#include <signal.h>
#include <stddef.h>
#include <stdint.h>
#include <ucontext.h>
#include <valgrind/memcheck.h>

#if !defined(__linux__) || !defined(__x86_64__)
#error "the frame layout described here is the one valgrind uses on x86-64 Linux"
#endif

// The collector's suspend signal on Linux.
#define GC_STOP_SIGNAL SIGPWR
#define RED_ZONE_BYTES 128
// 128 bytes of frame plus at most 23 of padding, rounded up to a word.
#define UNREPORTED_BYTES 152

static struct sigaction gc_stop_action;

static void stop_handler(int sig, siginfo_t *info, void *context) {
  ucontext_t *uc = context;
  uintptr_t sp = (uintptr_t)uc->uc_mcontext.gregs[REG_RSP];
  void *unreported = (void *)(sp - RED_ZONE_BYTES - UNREPORTED_BYTES);
  VALGRIND_MAKE_MEM_DEFINED(unreported, UNREPORTED_BYTES);
  if (gc_stop_action.sa_flags & SA_SIGINFO) {
    gc_stop_action.sa_sigaction(sig, info, context);
  } else {
    gc_stop_action.sa_handler(sig);
  }
  VALGRIND_MAKE_MEM_NOACCESS(unreported, UNREPORTED_BYTES);
}

int sigaction(int sig, const struct sigaction *act, struct sigaction *old) {
  static int (*libc_sigaction)(int, const struct sigaction *,
                               struct sigaction *);
  if (libc_sigaction == NULL) {
    libc_sigaction = dlsym(RTLD_NEXT, "sigaction");
  }
  int installs_handler = act != NULL && ((act->sa_flags & SA_SIGINFO) ||
                                         (act->sa_handler != SIG_DFL &&
                                          act->sa_handler != SIG_IGN));
  if (sig != GC_STOP_SIGNAL || !installs_handler || !RUNNING_ON_VALGRIND) {
    return libc_sigaction(sig, act, old);
  }
  struct sigaction wrapped = *act;
  wrapped.sa_sigaction = stop_handler;
  wrapped.sa_flags |= SA_SIGINFO;
  gc_stop_action = *act;
  return libc_sigaction(sig, &wrapped, old);
}
