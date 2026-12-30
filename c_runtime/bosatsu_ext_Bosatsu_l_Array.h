#ifndef BOSATSU_EXT_BOSATSU_L_ARRAY_H
#define BOSATSU_EXT_BOSATSU_L_ARRAY_H

#include "bosatsu_runtime.h"
#include <string.h>

// Generated callers can see these loops and the callback together. The
// runtime also emits an externally linked definition for native callers.
#ifndef BSTS_ARRAY_INLINE
#define BSTS_ARRAY_INLINE static inline
#endif

static inline BSTS_Array* bsts_array_unbox(BValue array) {
  return BSTS_PTR(BSTS_Array, array);
}

static inline BValue bsts_array_empty(void) {
  return bsts_array_wrap(NULL, 0);
}

static inline size_t bsts_min_len(size_t left, size_t right) {
  return left < right ? left : right;
}

BValue bsts_glob_Bosatsu_l_Array_l_empty__Array(void);

BValue bsts_glob_Bosatsu_l_Array_l_oversized__range(BValue n);

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_tabulate__Array(BValue n, BValue fn) {
  int64_t count = bsts_int64_to_int64(n);
  if (count <= 0) {
    return bsts_array_empty();
  }

  size_t len = (size_t)count;
  BValue* data = bsts_array_alloc_data("tabulate_Array", len);
  const BSTS_Call call = bsts_prepare_call(fn);
  for (size_t idx = 0; idx < len; idx++) {
    data[idx] = call_prepared1(call, bsts_int64_from_int64((int64_t)idx));
  }

  return bsts_array_wrap(data, len);
}

BValue bsts_glob_Bosatsu_l_Array_l_list__to__Array(BValue items);

BValue bsts_glob_Bosatsu_l_Array_l_array__to__List(BValue array);

BValue bsts_glob_Bosatsu_l_Array_l_length__Array(BValue array);

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_get__map__Array(BValue array, BValue index, BValue default_fn, BValue map_fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, arr->len)) {
    return call_fn1(map_fn, arr->data[idx]);
  }

  return call_fn1(default_fn, index);
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_get__or__else__Array(BValue array, BValue index, BValue default_fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, arr->len)) {
    return arr->data[idx];
  }

  return call_fn1(default_fn, index);
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_foldl__with__index__Array(BValue array, BValue init, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return init;
  }
  const BSTS_Call call = bsts_prepare_call(fn);
  BValue acc = init;
  for (size_t idx = 0; idx < arr->len; idx++) {
    acc = call_prepared3(
        call,
        acc,
        arr->data[idx],
        bsts_int64_from_int64((int64_t)idx));
  }

  return acc;
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_foldl__Array(BValue array, BValue init, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return init;
  }
  const BSTS_Call call = bsts_prepare_call(fn);
  BValue acc = init;
  for (size_t idx = 0; idx < arr->len; idx++) {
    acc = call_prepared2(call, acc, arr->data[idx]);
  }

  return acc;
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_foldr__Array(BValue array, BValue fn, BValue init) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return init;
  }
  const BSTS_Call call = bsts_prepare_call(fn);
  BValue acc = init;
  for (size_t idx = arr->len; idx > 0; idx--) {
    acc = call_prepared2(call, arr->data[idx - 1], acc);
  }

  return acc;
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_map__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("map_Array", arr->len);
  const BSTS_Call call = bsts_prepare_call(fn);
  for (size_t idx = 0; idx < arr->len; idx++) {
    data[idx] = call_prepared1(call, arr->data[idx]);
  }

  return bsts_array_wrap(data, arr->len);
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_map__with__index__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("map_with_index_Array", arr->len);
  const BSTS_Call call = bsts_prepare_call(fn);
  for (size_t idx = 0; idx < arr->len; idx++) {
    data[idx] = call_prepared2(
        call,
        arr->data[idx],
        bsts_int64_from_int64((int64_t)idx));
  }

  return bsts_array_wrap(data, arr->len);
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_filter__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return bsts_array_empty();
  }

  const BSTS_Call call = bsts_prepare_call(fn);
  size_t idx = 0;
  while (idx < arr->len) {
    BValue item = arr->data[idx];
    BValue keep = call_prepared1(call, item);
    if (!bsts_bool_value(keep)) {
      break;
    }
    idx += 1;
  }

  if (idx >= arr->len) {
    return array;
  }

  size_t max_out = arr->len - 1;
  BValue* data = bsts_array_alloc_data("filter_Array", max_out);
  if (idx > 0) {
    // Items before idx are already known to pass. Copy directly so we don't
    // re-run the predicate and change evaluation count/ordering.
    memcpy(data, arr->data, sizeof(BValue) * idx);
  }

  size_t out = idx;
  idx += 1;
  while (idx < arr->len) {
    BValue item = arr->data[idx];
    BValue keep = call_prepared1(call, item);
    if (bsts_bool_value(keep)) {
      data[out] = item;
      out += 1;
    }
    idx += 1;
  }

  if (out == 0) {
    return bsts_array_empty();
  }

  return bsts_array_wrap(data, out);
}

BValue bsts_glob_Bosatsu_l_Array_l_flat__map__Array(BValue array, BValue fn);

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_zip__map__Array(BValue left, BValue right, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  size_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  if (pair_len == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("zip_map_Array", pair_len);
  const BSTS_Call call = bsts_prepare_call(fn);
  for (size_t idx = 0; idx < pair_len; idx++) {
    data[idx] = call_prepared2(
        call,
        left_arr->data[idx],
        right_arr->data[idx]);
  }

  return bsts_array_wrap(data, pair_len);
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_zip__foldl__Array(BValue left, BValue right, BValue init, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  size_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  if (pair_len == 0) {
    return init;
  }
  const BSTS_Call call = bsts_prepare_call(fn);
  BValue acc = init;
  for (size_t idx = 0; idx < pair_len; idx++) {
    acc = call_prepared3(
        call,
        acc,
        left_arr->data[idx],
        right_arr->data[idx]);
  }

  return acc;
}

BSTS_ARRAY_INLINE BValue bsts_glob_Bosatsu_l_Array_l_zip__sumf__Array(BValue left, BValue right, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  size_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  if (pair_len == 0) {
    return bsts_float64_from_double(0.0);
  }

  const BSTS_Call call = bsts_prepare_call(fn);
  // Seed from the first visible pair so left-to-right reductions preserve
  // sign-sensitive values like -0.0 instead of forcing an initial +0.0.
  double acc = bsts_float64_to_double(call_prepared2(
      call,
      left_arr->data[0],
      right_arr->data[0]));
  for (size_t idx = 1; idx < pair_len; idx++) {
    acc += bsts_float64_to_double(call_prepared2(
        call,
        left_arr->data[idx],
        right_arr->data[idx]));
  }

  return bsts_float64_from_double(acc);
}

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

#undef BSTS_ARRAY_INLINE
#endif
