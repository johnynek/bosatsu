#ifndef BOSATSU_ARRAY_INTERNAL_H
#define BOSATSU_ARRAY_INTERNAL_H

#include "bosatsu_ext_Bosatsu_l_Array.h"

#include <gc.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

// Helpers shared by the Array and Bytes externals.
//
// Two integer types appear in them. A length, or a position inside a value,
// is a size_t: it counts items in memory and is never negative. An index or
// a length that Bosatsu code passed in is an int64_t, the Int64 it was given.
// It may be negative, or larger than any value, so it is compared with a
// length before it is used as a position. size_t is 64 bits here
// (bosatsu_runtime.c asserts it), so a positive int64_t converts to it
// without loss.

// The longest array whose storage, with the collector's padding, has a size
// that fits in ptrdiff_t.
#define BSTS_ARRAY_MAX_LEN ((size_t)(PTRDIFF_MAX / sizeof(BValue)) - 1)

// A result too long to allocate stops the program, as running out of memory
// does. The message has the shape of the String length report in
// bosatsu_runtime.c. Returning an empty value instead would silently drop
// the caller's data. `operation` is the Bosatsu function being run.
static inline void bsts_abort_length_too_large(const char* operation, size_t len, size_t max) {
  fprintf(stderr, "%s: length %zu exceeds supported max (%zu)\n", operation, len, max);
  abort();
}

static inline void bsts_abort_out_of_memory(const char* operation, size_t len) {
  fprintf(stderr, "%s: out of memory allocating length %zu\n", operation, len);
  abort();
}

// Storage for `len` values, or NULL when `len` is zero.
static inline BValue* bsts_array_alloc_data(const char* operation, size_t len) {
  if (len == 0) {
    return NULL;
  }
  if (len > BSTS_ARRAY_MAX_LEN) {
    bsts_abort_length_too_large(operation, len, BSTS_ARRAY_MAX_LEN);
  }

  BValue* data = (BValue*)GC_malloc(BSTS_BUFFER_BYTES(sizeof(BValue) * len));
  if (data == NULL) {
    bsts_abort_out_of_memory(operation, len);
  }
  return data;
}

// An Array of the `len` items at `data`, which must not be written again.
static inline BValue bsts_array_wrap(const BValue* data, size_t len) {
  BSTS_Array* arr = (BSTS_Array*)GC_malloc(sizeof(BSTS_Array));
  if (arr == NULL) {
    perror("GC_malloc failure in bsts_array_wrap");
    abort();
  }

  arr->data = data;
  arr->len = len;
  return BSTS_VALUE_FROM_PTR(arr);
}

// True when 0 <= idx < len. One unsigned compare covers both bounds because
// a negative idx becomes a value above any valid length.
static inline _Bool bsts_index_in_range(int64_t idx, size_t len) {
  return (uint64_t)idx < (uint64_t)len;
}

// The part of [start, end) inside a value of `len` items, for Array and
// Bytes slices. A negative start counts as zero and an end past `len` counts
// as `len`. Returns 0 for an empty slice, which includes a negative end and
// a start after the end. Otherwise sets the first position and the length
// and returns 1.
static inline _Bool bsts_slice_range(
    size_t len, int64_t start, int64_t end, size_t* slice_start, size_t* slice_len) {
  if (end <= 0) {
    return 0;
  }
  size_t start1 = start < 0 ? 0 : (size_t)start;
  size_t end1 = (size_t)end > len ? len : (size_t)end;
  if (start1 >= end1) {
    return 0;
  }
  *slice_start = start1;
  *slice_len = end1 - start1;
  return 1;
}

#endif
