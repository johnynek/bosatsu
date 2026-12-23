#include "bosatsu_ext_Bosatsu_l_Array.h"
#include "bosatsu_array_internal.h"

#include <gc.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// Storage for `len` values, or NULL when `len` is zero.
BValue* bsts_array_alloc_data(const char* operation, size_t len) {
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
BValue bsts_array_wrap(const BValue* data, size_t len) {
  if (len > BSTS_ARRAY_MAX_LEN) {
    bsts_abort_length_too_large("bsts_array_wrap", len, BSTS_ARRAY_MAX_LEN);
  }
  if (len > 0 && data == NULL) {
    fprintf(stderr, "bsts_array_wrap: non-zero length with NULL data\n");
    abort();
  }
  BSTS_Array* arr = (BSTS_Array*)GC_malloc(sizeof(BSTS_Array));
  if (arr == NULL) {
    perror("GC_malloc failure in bsts_array_wrap");
    abort();
  }

  arr->data = len == 0 ? NULL : data;
  arr->len = len;
  return BSTS_VALUE_FROM_PTR(arr);
}

static BSTS_Array* bsts_array_unbox(BValue array) {
  return BSTS_PTR(BSTS_Array, array);
}

// Scratch space for the arrays a flat_map produces. `len` is the length of
// an existing array and is not zero, so the size cannot overflow.
static BSTS_Array** bsts_array_alloc_parts(size_t len) {
  BSTS_Array** parts = (BSTS_Array**)GC_malloc(BSTS_BUFFER_BYTES(sizeof(BSTS_Array*) * len));
  if (parts == NULL) {
    bsts_abort_out_of_memory("flat_map_Array", len);
  }
  return parts;
}

static BValue bsts_array_empty(void) {
  return bsts_array_wrap(NULL, 0);
}

static int bsts_array_cmp(BValue cmp_fn, BValue left, BValue right) {
  BValue cmp = call_fn2(cmp_fn, left, right);
  ENUM_TAG tag = bsts_tag_of(cmp);

  if (tag == 0) {
    return -1;
  }
  if (tag == 2) {
    return 1;
  }
  return 0;
}

static size_t bsts_min_len(size_t left, size_t right) {
  return left < right ? left : right;
}

static BValue bsts_boxf(double d) {
  return bsts_float64_from_double(d);
}

static double bsts_unboxf(BValue v) {
  return bsts_float64_to_double(v);
}

static void bsts_array_merge_pass(
    BValue* src,
    BValue* dst,
    size_t len,
    size_t width,
    BValue cmp_fn) {
  // len is at most BSTS_ARRAY_MAX_LEN and width is below len, so these sums
  // stay far below SIZE_MAX.
  size_t step = width * 2;

  for (size_t start = 0; start < len; start += step) {
    size_t mid = bsts_min_len(start + width, len);
    size_t end = bsts_min_len(start + step, len);

    size_t i = start;
    size_t j = mid;
    size_t out = start;

    while ((i < mid) && (j < end)) {
      if (bsts_array_cmp(cmp_fn, src[i], src[j]) <= 0) {
        dst[out++] = src[i++];
      }
      else {
        dst[out++] = src[j++];
      }
    }

    while (i < mid) {
      dst[out++] = src[i++];
    }
    while (j < end) {
      dst[out++] = src[j++];
    }
  }
}

static void bsts_array_stable_sort(BValue* data, size_t len, BValue cmp_fn) {
  if (len < 2) {
    return;
  }

  BValue* tmp = bsts_array_alloc_data("sort_Array", len);
  BValue* src = data;
  BValue* dst = tmp;

  for (size_t width = 1; width < len;) {
    bsts_array_merge_pass(src, dst, len, width, cmp_fn);

    BValue* old_src = src;
    src = dst;
    dst = old_src;

    if (width > (len / 2)) {
      width = len;
    }
    else {
      width = width * 2;
    }
  }

  if (src != data) {
    memcpy(data, src, sizeof(BValue) * len);
  }
}

BValue bsts_glob_Bosatsu_l_Array_l_empty__Array(void) {
  return bsts_array_empty();
}

BValue bsts_glob_Bosatsu_l_Array_l_oversized__range(BValue n) {
  BValue length = bsts_integer_to_string(n);
  BSTS_String_View view = bsts_string_view_ref(&length);
  fputs("range_Array: length ", stderr);
  fwrite(view.bytes, 1, view.len, stderr);
  fprintf(stderr, " exceeds supported max (%zu)\n", BSTS_ARRAY_MAX_LEN);
  abort();
}

BValue bsts_glob_Bosatsu_l_Array_l_tabulate__Array(BValue n, BValue fn) {
  int64_t count = bsts_int64_to_int64(n);
  if (count <= 0) {
    return bsts_array_empty();
  }

  size_t len = (size_t)count;
  BValue* data = bsts_array_alloc_data("tabulate_Array", len);
  for (size_t idx = 0; idx < len; idx++) {
    data[idx] = call_fn1(fn, bsts_int64_from_int64((int64_t)idx));
  }

  return bsts_array_wrap(data, len);
}

BValue bsts_glob_Bosatsu_l_Array_l_list__to__Array(BValue items) {
  size_t count = 0;
  BValue current = items;

  while (!bsts_list_is_empty(current)) {
    count += 1;
    current = bsts_list_tail(current);
  }

  if (count == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("list_to_Array", count);
  current = items;

  size_t idx = 0;
  while (!bsts_list_is_empty(current)) {
    data[idx] = bsts_list_head(current);
    idx += 1;
    current = bsts_list_tail(current);
  }

  return bsts_array_wrap(data, count);
}

BValue bsts_glob_Bosatsu_l_Array_l_array__to__List(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);

  BValue result = bsts_list_empty();
  for (size_t idx = arr->len; idx > 0; idx--) {
    result = bsts_list_cons(arr->data[idx - 1], result);
  }

  return result;
}

BValue bsts_glob_Bosatsu_l_Array_l_length__Array(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);
  return bsts_int64_from_int64((int64_t)arr->len);
}

BValue bsts_glob_Bosatsu_l_Array_l_get__map__Array(BValue array, BValue index, BValue default_fn, BValue map_fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, arr->len)) {
    return call_fn1(map_fn, arr->data[idx]);
  }

  return call_fn1(default_fn, index);
}

BValue bsts_glob_Bosatsu_l_Array_l_get__or__Array(BValue array, BValue index, BValue default_fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, arr->len)) {
    return arr->data[idx];
  }

  return call_fn1(default_fn, index);
}

BValue bsts_glob_Bosatsu_l_Array_l_foldl__with__index__Array(BValue array, BValue init, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  BValue acc = init;
  for (size_t idx = 0; idx < arr->len; idx++) {
    acc = call_fn3(
        fn,
        acc,
        arr->data[idx],
        bsts_int64_from_int64((int64_t)idx));
  }

  return acc;
}

BValue bsts_glob_Bosatsu_l_Array_l_foldl__Array(BValue array, BValue init, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  BValue acc = init;
  for (size_t idx = 0; idx < arr->len; idx++) {
    acc = call_fn2(fn, acc, arr->data[idx]);
  }

  return acc;
}

BValue bsts_glob_Bosatsu_l_Array_l_foldr__Array(BValue array, BValue fn, BValue init) {
  BSTS_Array* arr = bsts_array_unbox(array);

  BValue acc = init;
  for (size_t idx = arr->len; idx > 0; idx--) {
    acc = call_fn2(fn, arr->data[idx - 1], acc);
  }

  return acc;
}

BValue bsts_glob_Bosatsu_l_Array_l_map__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("map_Array", arr->len);
  for (size_t idx = 0; idx < arr->len; idx++) {
    data[idx] = call_fn1(fn, arr->data[idx]);
  }

  return bsts_array_wrap(data, arr->len);
}

BValue bsts_glob_Bosatsu_l_Array_l_map__with__index__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("map_with_index_Array", arr->len);
  for (size_t idx = 0; idx < arr->len; idx++) {
    data[idx] = call_fn2(
        fn,
        arr->data[idx],
        bsts_int64_from_int64((int64_t)idx));
  }

  return bsts_array_wrap(data, arr->len);
}

BValue bsts_glob_Bosatsu_l_Array_l_filter__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return bsts_array_empty();
  }

  size_t idx = 0;
  while (idx < arr->len) {
    BValue item = arr->data[idx];
    BValue keep = call_fn1(fn, item);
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
    BValue keep = call_fn1(fn, item);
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

BValue bsts_glob_Bosatsu_l_Array_l_flat__map__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len == 0) {
    return bsts_array_empty();
  }

  BSTS_Array** mapped = bsts_array_alloc_parts(arr->len);
  size_t total = 0;

  for (size_t idx = 0; idx < arr->len; idx++) {
    BValue item = arr->data[idx];
    BSTS_Array* mapped_arr = bsts_array_unbox(call_fn1(fn, item));
    mapped[idx] = mapped_arr;
    // Each length is at most BSTS_ARRAY_MAX_LEN, so checking after every
    // addition keeps the sum far below SIZE_MAX.
    total += mapped_arr->len;
    if (total > BSTS_ARRAY_MAX_LEN) {
      bsts_abort_length_too_large("flat_map_Array", total, BSTS_ARRAY_MAX_LEN);
    }
  }

  if (total == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("flat_map_Array", total);
  size_t write = 0;

  for (size_t idx = 0; idx < arr->len; idx++) {
    BSTS_Array* mapped_arr = mapped[idx];
    if (mapped_arr->len > 0) {
      memcpy(
          data + write,
          mapped_arr->data,
          sizeof(BValue) * mapped_arr->len);
      write += mapped_arr->len;
    }
  }

  return bsts_array_wrap(data, total);
}

BValue bsts_glob_Bosatsu_l_Array_l_zip__map__Array(BValue left, BValue right, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  size_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  if (pair_len == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("zip_map_Array", pair_len);
  for (size_t idx = 0; idx < pair_len; idx++) {
    data[idx] = call_fn2(
        fn,
        left_arr->data[idx],
        right_arr->data[idx]);
  }

  return bsts_array_wrap(data, pair_len);
}

BValue bsts_glob_Bosatsu_l_Array_l_zip__foldl__Array(BValue left, BValue right, BValue init, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  size_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  BValue acc = init;
  for (size_t idx = 0; idx < pair_len; idx++) {
    acc = call_fn3(
        fn,
        acc,
        left_arr->data[idx],
        right_arr->data[idx]);
  }

  return acc;
}

BValue bsts_glob_Bosatsu_l_Array_l_zip__sumf__Array(BValue left, BValue right, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  size_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  if (pair_len == 0) {
    return bsts_boxf(0.0);
  }

  // Seed from the first visible pair so left-to-right reductions preserve
  // sign-sensitive values like -0.0 instead of forcing an initial +0.0.
  double acc = bsts_unboxf(call_fn2(
      fn,
      left_arr->data[0],
      right_arr->data[0]));
  for (size_t idx = 1; idx < pair_len; idx++) {
    acc += bsts_unboxf(call_fn2(
        fn,
        left_arr->data[idx],
        right_arr->data[idx]));
  }

  return bsts_boxf(acc);
}

BValue bsts_glob_Bosatsu_l_Array_l_sumf__Array(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);
  if (arr->len == 0) {
    return bsts_boxf(0.0);
  }

  const BValue* data = arr->data;
  double acc = bsts_float64_to_double(data[0]);
  for (size_t idx = 1; idx < arr->len; idx++) {
    acc += bsts_float64_to_double(data[idx]);
  }

  return bsts_boxf(acc);
}

BValue bsts_glob_Bosatsu_l_Array_l_sumsqf__Array(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);
  if (arr->len == 0) {
    return bsts_boxf(0.0);
  }

  const BValue* data = arr->data;
  double first = bsts_float64_to_double(data[0]);
  double acc = first * first;
  for (size_t idx = 1; idx < arr->len; idx++) {
    double d = bsts_float64_to_double(data[idx]);
    acc += d * d;
  }

  return bsts_boxf(acc);
}

BValue bsts_glob_Bosatsu_l_Array_l_dotf__Array(BValue left, BValue right) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  size_t pair_len = bsts_min_len(left_arr->len, right_arr->len);
  if (pair_len == 0) {
    return bsts_boxf(0.0);
  }

  const BValue* left_data = left_arr->data;
  const BValue* right_data = right_arr->data;
  double acc = bsts_float64_to_double(left_data[0]) * bsts_float64_to_double(right_data[0]);
  for (size_t idx = 1; idx < pair_len; idx++) {
    acc += bsts_float64_to_double(left_data[idx]) * bsts_float64_to_double(right_data[idx]);
  }

  return bsts_boxf(acc);
}

BValue bsts_glob_Bosatsu_l_Array_l_set__or__self__Array(BValue array, BValue index, BValue value) {
  BSTS_Array* arr = bsts_array_unbox(array);

  int64_t idx = bsts_int64_to_int64(index);
  if (!bsts_index_in_range(idx, arr->len)) {
    return array;
  }

  // In range implies the array is not empty.
  BValue* data = bsts_array_alloc_data("set_or_self_Array", arr->len);
  memcpy(data, arr->data, sizeof(BValue) * arr->len);
  data[idx] = value;

  return bsts_array_wrap(data, arr->len);
}

// Copy `arr` with `item` placed before position `at`, for at <= len.
static BValue bsts_array_insert_at(BSTS_Array* arr, size_t at, BValue item, const char* operation) {
  size_t len = arr->len;
  // bsts_array_alloc_data rejects len + 1 when it passes the maximum, and
  // len is at most that maximum, so the addition cannot overflow.
  BValue* data = bsts_array_alloc_data(operation, len + 1);
  const BValue* src = arr->data;

  if (at > 0) {
    memcpy(data, src, sizeof(BValue) * at);
  }
  data[at] = item;
  if (at < len) {
    memcpy(data + at + 1, src + at, sizeof(BValue) * (len - at));
  }

  return bsts_array_wrap(data, len + 1);
}

BValue bsts_glob_Bosatsu_l_Array_l_insert__or__self__Array(BValue array, BValue index, BValue item) {
  BSTS_Array* arr = bsts_array_unbox(array);
  int64_t idx = bsts_int64_to_int64(index);

  // An insert at `len` appends, so its range is one wider than a get's. As
  // in bsts_index_in_range, the unsigned compare also rejects a negative idx.
  if ((uint64_t)idx > (uint64_t)arr->len) {
    return array;
  }

  return bsts_array_insert_at(arr, (size_t)idx, item, "insert_or_self_Array");
}

BValue bsts_glob_Bosatsu_l_Array_l_remove__or__self__Array(BValue array, BValue index) {
  BSTS_Array* arr = bsts_array_unbox(array);
  int64_t idx = bsts_int64_to_int64(index);

  if (!bsts_index_in_range(idx, arr->len)) {
    return array;
  }

  // In range implies the array is not empty.
  size_t at = (size_t)idx;
  size_t len = arr->len - 1;
  if (len == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("remove_or_self_Array", len);
  const BValue* src = arr->data;
  if (at > 0) {
    memcpy(data, src, sizeof(BValue) * at);
  }
  if (at < len) {
    memcpy(data + at, src + at + 1, sizeof(BValue) * (len - at));
  }

  return bsts_array_wrap(data, len);
}

BValue bsts_glob_Bosatsu_l_Array_l_append__Array(BValue array, BValue item) {
  BSTS_Array* arr = bsts_array_unbox(array);
  return bsts_array_insert_at(arr, arr->len, item, "append_Array");
}

BValue bsts_glob_Bosatsu_l_Array_l_sort__Array(BValue array, BValue cmp_fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len < 2) {
    return array;
  }

  BValue* data = bsts_array_alloc_data("sort_Array", arr->len);
  memcpy(data, arr->data, sizeof(BValue) * arr->len);

  bsts_array_stable_sort(data, arr->len, cmp_fn);
  return bsts_array_wrap(data, arr->len);
}

BValue bsts_glob_Bosatsu_l_Array_l_concat__all__Array(BValue arrays) {
  size_t total = 0;
  BValue current = arrays;

  while (!bsts_list_is_empty(current)) {
    BSTS_Array* arr = bsts_array_unbox(bsts_list_head(current));
    // As in flat_map_Array, the check after every addition keeps the sum
    // far below SIZE_MAX.
    total += arr->len;
    if (total > BSTS_ARRAY_MAX_LEN) {
      bsts_abort_length_too_large("concat_all_Array", total, BSTS_ARRAY_MAX_LEN);
    }
    current = bsts_list_tail(current);
  }

  if (total == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("concat_all_Array", total);

  size_t write = 0;
  current = arrays;
  while (!bsts_list_is_empty(current)) {
    BSTS_Array* arr = bsts_array_unbox(bsts_list_head(current));
    if (arr->len > 0) {
      memcpy(data + write, arr->data, sizeof(BValue) * arr->len);
      write += arr->len;
    }
    current = bsts_list_tail(current);
  }

  return bsts_array_wrap(data, total);
}

BValue bsts_glob_Bosatsu_l_Array_l_slice__Array(BValue array, BValue start, BValue end) {
  BSTS_Array* arr = bsts_array_unbox(array);
  size_t slice_start = 0;
  size_t slice_len = 0;

  if (!bsts_slice_range(
          arr->len, bsts_int64_to_int64(start), bsts_int64_to_int64(end),
          &slice_start, &slice_len)) {
    return bsts_array_empty();
  }

  // The slice shares the storage: its data points at its first item.
  return bsts_array_wrap(arr->data + slice_start, slice_len);
}

BValue bsts_glob_Bosatsu_l_Array_l_char__Array__to__String(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);
  if (arr->len == 0) {
    return bsts_string_from_utf8_bytes_static(0, NULL);
  }

  size_t total_len = 0;
  for (size_t idx = 0; idx < arr->len; idx++) {
    BValue ch = arr->data[idx];
    BSTS_String_View view = bsts_string_view_ref(&ch);
    total_len += view.len;
  }

  char* out;
  BValue res = bsts_string_alloc(total_len, &out);
  for (size_t idx = 0; idx < arr->len; idx++) {
    BValue ch = arr->data[idx];
    BSTS_String_View view = bsts_string_view_ref(&ch);
    memcpy(out, view.bytes, view.len);
    out += view.len;
  }

  return res;
}
