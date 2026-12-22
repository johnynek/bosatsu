#ifndef BOSATSU_ARRAY_INTERNAL_H
#define BOSATSU_ARRAY_INTERNAL_H

#include "bosatsu_runtime.h"

#include <gc.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

// A view of `len` values starting at `data + offset`. Slices share `data`,
// which is never written once Bosatsu code can see the array. The offset and
// length are 64-bit, like the Int64 indexes of Bosatsu/Array, so the only
// limit on a length is what the allocator can provide.
typedef struct {
  BValue* data;
  int64_t offset;
  int64_t len;
} BSTS_Array;

// The longest array whose storage, with the collector's padding, has a size
// that fits in ptrdiff_t.
#define BSTS_ARRAY_MAX_LEN ((int64_t)(PTRDIFF_MAX / sizeof(BValue)) - 1)

// A result too long to allocate stops the program, as running out of memory
// does. The message has the shape of the String length report in
// bosatsu_runtime.c. Returning an empty value instead would silently drop
// the caller's data. `operation` is the Bosatsu function being run.
static inline void bsts_abort_length_too_large(const char* operation, int64_t len, int64_t max) {
  fprintf(stderr, "%s: length %lld exceeds supported max (%lld)\n",
          operation, (long long)len, (long long)max);
  abort();
}

static inline void bsts_abort_out_of_memory(const char* operation, int64_t len) {
  fprintf(stderr, "%s: out of memory allocating length %lld\n",
          operation, (long long)len);
  abort();
}

// Storage for `len` values, or NULL when `len` is zero or less.
static inline BValue* bsts_array_alloc_data(const char* operation, int64_t len) {
  if (len <= 0) {
    return NULL;
  }
  if (len > BSTS_ARRAY_MAX_LEN) {
    bsts_abort_length_too_large(operation, len, BSTS_ARRAY_MAX_LEN);
  }

  BValue* data = (BValue*)GC_malloc(BSTS_BUFFER_BYTES(sizeof(BValue) * (size_t)len));
  if (data == NULL) {
    bsts_abort_out_of_memory(operation, len);
  }
  return data;
}

static inline BValue bsts_array_wrap(BValue* data, int64_t offset, int64_t len) {
  BSTS_Array* arr = (BSTS_Array*)GC_malloc(sizeof(BSTS_Array));
  if (arr == NULL) {
    perror("GC_malloc failure in bsts_array_wrap");
    abort();
  }

  arr->data = data;
  arr->offset = offset;
  arr->len = len;
  return BSTS_VALUE_FROM_PTR(arr);
}

// True when 0 <= idx < len. One unsigned compare covers both bounds because
// a negative idx becomes a value above any valid length.
static inline _Bool bsts_index_in_range(int64_t idx, int64_t len) {
  return (uint64_t)idx < (uint64_t)len;
}

// The part of [start, end) inside a view of `len` items, for Array and
// Bytes slices. A negative start counts as zero and an end past `len` counts
// as `len`. Returns 0 for an empty slice, which includes a negative end and
// a start after the end. Otherwise sets the offset and length and returns 1.
static inline _Bool bsts_slice_range(
    int64_t len, int64_t start, int64_t end, int64_t* slice_start, int64_t* slice_len) {
  int64_t start1 = start < 0 ? 0 : start;
  int64_t end1 = end > len ? len : end;
  if (start1 >= end1) {
    return 0;
  }
  *slice_start = start1;
  *slice_len = end1 - start1;
  return 1;
}

#endif
