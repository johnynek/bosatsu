#ifndef BOSATSU_EXT_BOSATSU_L_ARRAY_H
#define BOSATSU_EXT_BOSATSU_L_ARRAY_H

#include "bosatsu_runtime.h"

#include <stddef.h>

// The layout of an Array value: `len` items starting at `data`.
//
// This layout is part of the runtime's interface. Generated code and other
// externals may read both fields, so that a loop over an array can be
// compiled to a loop over `data`. They may rely on the following.
//
//   - data[0] through data[len - 1] are the items in index order. They are
//     never written once Bosatsu code can see the array.
//   - When len is zero, data is not read and may be NULL.
//   - A slice is another header whose data points into the same storage.
//     So data is not always the start of an allocation. The collector has
//     to follow a pointer into the middle of one, and what that asks of the
//     runtime and of an external is under "Pointers into the middle of an
//     allocation" in bosatsu_runtime.h.
//
// The header is two words, the collector's smallest cell.
typedef struct {
  const BValue* data;
  size_t len;
} BSTS_Array;

_Static_assert(sizeof(BSTS_Array) == 2 * sizeof(BValue), "an Array header must stay two words");

// The longest array whose storage, with the collector's padding, has a size
// that fits in ptrdiff_t.
#define BSTS_ARRAY_MAX_LEN ((size_t)(PTRDIFF_MAX / sizeof(BValue)) - 1)

// Allocate scanned storage for len BValues, or return NULL for zero.
// An unsupported length or allocation failure aborts with a diagnostic
// naming operation. Initialize every slot before publishing the array.
// For Float64 elements use bsts_float64_from_double and
// bsts_float64_to_double on individual BValues. Accessing these slots
// through a double pointer violates C's aliasing rules.
BValue* bsts_array_alloc_data(const char* operation, size_t len);

// Share len initialized items without copying. Use storage from the
// allocator above, a slice of it or static storage visible to the collector.
// The items must stay alive and immutable for the lifetime of the Array.
// Empty arrays keep no pointer. An invalid length or missing data aborts.
BValue bsts_array_wrap(const BValue* data, size_t len);

BValue bsts_glob_Bosatsu_l_Array_l_empty__Array(void);

BValue bsts_glob_Bosatsu_l_Array_l_oversized__range(BValue n);

BValue bsts_glob_Bosatsu_l_Array_l_tabulate__Array(BValue n, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_list__to__Array(BValue items);

BValue bsts_glob_Bosatsu_l_Array_l_array__to__List(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_length__Array(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_get__map__Array(BValue array, BValue index, BValue default_fn, BValue map_fn);

BValue bsts_glob_Bosatsu_l_Array_l_get__or__Array(BValue array, BValue index, BValue default_fn);

BValue bsts_glob_Bosatsu_l_Array_l_foldl__with__index__Array(BValue array, BValue init, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_foldl__Array(BValue array, BValue init, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_foldr__Array(BValue array, BValue fn, BValue init);

BValue bsts_glob_Bosatsu_l_Array_l_map__Array(BValue array, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_map__with__index__Array(BValue array, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_filter__Array(BValue array, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_flat__map__Array(BValue array, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_zip__map__Array(BValue left, BValue right, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_zip__foldl__Array(BValue left, BValue right, BValue init, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_zip__sumf__Array(BValue left, BValue right, BValue fn);

BValue bsts_glob_Bosatsu_l_Array_l_sumf__Array(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_sumsqf__Array(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_dotf__Array(BValue left, BValue right);

BValue bsts_glob_Bosatsu_l_Array_l_set__or__self__Array(BValue array, BValue index, BValue value);
BValue bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(BValue array, BValue index, BValue item);
BValue bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(BValue array, BValue index);
BValue bsts_glob_Bosatsu_l_Array_l_append__Array(BValue array, BValue item);

BValue bsts_glob_Bosatsu_l_Array_l_sort__Array(BValue array, BValue cmp_fn);

BValue bsts_glob_Bosatsu_l_Array_l_concat__all__Array(BValue arrays);

BValue bsts_glob_Bosatsu_l_Array_l_slice__Array(BValue array, BValue start, BValue end);

BValue bsts_glob_Bosatsu_l_Array_l_char__Array__to__String(BValue array);

#endif
