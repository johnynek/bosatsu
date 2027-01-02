#ifndef BOSATSU_ALLOC_INTERNAL_H
#define BOSATSU_ALLOC_INTERNAL_H

#include "bosatsu_runtime.h"
#include <gc.h>

// Small, scanned allocations share one set of free lists per thread across
// the runtime and its externals. Each list holds zeroed cells of one width
// in words, linked through the first word. Only the owning thread touches
// the lists, apart from the collector while the world is stopped.
#define BSTS_CELL_LIST_COUNT 17
extern _Thread_local void** bsts_cell_lists;

// Keep refills out of line and let callers inline the free-list pop below.
// On the M3 at 7dfbae842, inlining the fast path gave 4.8% more throughput
// across five Zafu programs at the cost of 38.4% more linked code.
// See docs/design/c-runtime-inlining.md before changing this split.
#if defined(__GNUC__) || defined(__clang__)
__attribute__((noinline, cold))
#endif
void* bsts_alloc_cell_slow(size_t size, size_t words, const char* fn_name);

// Request the full size of the object. Every word that could hold a
// pointer must be inside the requested size even with a collector that
// adds padding and skips the last word when scanning. For a partial word
// we round up, so every cell in a list was requested at its full width.
// Include BSTS_BUFFER_BYTES for variable-length buffers before rounding.
// The cell comes back zeroed, as GC_malloc returns it. Requests outside
// the list sizes go straight to GC_malloc on the slow path.
static inline void* bsts_alloc_cell(size_t size, const char* fn_name) {
    size_t words = size / sizeof(BValue) + (size % sizeof(BValue) != 0);
    void** lists = bsts_cell_lists;
    if (BSTS_LIKELY(lists != NULL) && BSTS_LIKELY(words < BSTS_CELL_LIST_COUNT)) {
        void* cell = lists[words];
        if (BSTS_LIKELY(cell != NULL)) {
            lists[words] = GC_NEXT(cell);
            // the link was the only word that was not zero
            GC_NEXT(cell) = NULL;
            return cell;
        }
    }
    return bsts_alloc_cell_slow(size, words, fn_name);
}

#endif
