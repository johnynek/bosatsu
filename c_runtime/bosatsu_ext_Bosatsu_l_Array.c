#include "bosatsu_runtime.h"
#include "bosatsu_array_internal.h"

#include <gc.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static BSTS_Array* bsts_array_unbox(BValue array) {
  return BSTS_PTR(BSTS_Array, array);
}

// Scratch space for the arrays a flat_map produces. `len` is the length of
// an existing array, so the size cannot overflow.
static BSTS_Array** bsts_array_alloc_parts(int64_t len) {
  if (len <= 0) {
    return NULL;
  }

  BSTS_Array** parts = (BSTS_Array**)GC_malloc(BSTS_BUFFER_BYTES(sizeof(BSTS_Array*) * (size_t)len));
  if (parts == NULL) {
    bsts_abort_out_of_memory("flat_map_Array", len);
  }
  return parts;
}

static BValue bsts_array_empty(void) {
  return bsts_array_wrap(NULL, 0, 0);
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

static int64_t bsts_min_len(int64_t left, int64_t right) {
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
    int64_t len,
    int64_t width,
    BValue cmp_fn) {
  int64_t step = width * 2;

  for (int64_t start = 0; start < len; start += step) {
    int64_t mid = bsts_min_len(start + width, len);
    int64_t end = bsts_min_len(start + step, len);

    int64_t i = start;
    int64_t j = mid;
    int64_t out = start;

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

static void bsts_array_stable_sort(BValue* data, int64_t len, BValue cmp_fn) {
  if (len < 2) {
    return;
  }

  BValue* tmp = bsts_array_alloc_data("sort_Array", len);
  BValue* src = data;
  BValue* dst = tmp;

  for (int64_t width = 1; width < len;) {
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
    memcpy(data, src, sizeof(BValue) * (size_t)len);
  }
}

BValue ___bsts_g_Bosatsu_l_Array_l_empty__Array(void) {
  return bsts_array_empty();
}

BValue ___bsts_g_Bosatsu_l_Array_l_tabulate__Array(BValue n, BValue fn) {
  int64_t len = bsts_int64_to_int64(n);
  if (len <= 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("tabulate_Array", len);
  for (int64_t idx = 0; idx < len; idx++) {
    data[idx] = call_fn1(fn, bsts_int64_from_int64(idx));
  }

  return bsts_array_wrap(data, 0, len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_list__to__Array(BValue items) {
  int64_t count = 0;
  BValue current = items;

  while (!bsts_list_is_empty(current)) {
    count += 1;
    current = bsts_list_tail(current);
  }

  if (count <= 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("list_to_Array", count);
  current = items;

  int64_t idx = 0;
  while (!bsts_list_is_empty(current)) {
    data[idx] = bsts_list_head(current);
    idx += 1;
    current = bsts_list_tail(current);
  }

  return bsts_array_wrap(data, 0, count);
}

BValue ___bsts_g_Bosatsu_l_Array_l_array__to__List(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);

  BValue result = bsts_list_empty();
  for (int64_t idx = arr->len - 1; idx >= 0; idx--) {
    result = bsts_list_cons(arr->data[arr->offset + idx], result);
  }

  return result;
}

BValue ___bsts_g_Bosatsu_l_Array_l_length__Array(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);
  return bsts_int64_from_int64(arr->len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_get__map__Array(BValue array, BValue index, BValue default_fn, BValue map_fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, arr->len)) {
    return call_fn1(map_fn, arr->data[arr->offset + idx]);
  }

  return call_fn1(default_fn, index);
}

BValue ___bsts_g_Bosatsu_l_Array_l_get__or__Array(BValue array, BValue index, BValue default_fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, arr->len)) {
    return arr->data[arr->offset + idx];
  }

  return call_fn1(default_fn, index);
}

BValue ___bsts_g_Bosatsu_l_Array_l_foldl__with__index__Array(BValue array, BValue init, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  BValue acc = init;
  /* Public Array indices are relative to the visible slice, not arr->offset. */
  for (int64_t idx = 0; idx < arr->len; idx++) {
    acc = call_fn3(
        fn,
        acc,
        arr->data[arr->offset + idx],
        bsts_int64_from_int64(idx));
  }

  return acc;
}

BValue ___bsts_g_Bosatsu_l_Array_l_foldl__Array(BValue array, BValue init, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  BValue acc = init;
  for (int64_t idx = 0; idx < arr->len; idx++) {
    acc = call_fn2(fn, acc, arr->data[arr->offset + idx]);
  }

  return acc;
}

BValue ___bsts_g_Bosatsu_l_Array_l_foldr__Array(BValue array, BValue fn, BValue init) {
  BSTS_Array* arr = bsts_array_unbox(array);

  BValue acc = init;
  for (int64_t idx = arr->len - 1; idx >= 0; idx--) {
    acc = call_fn2(fn, arr->data[arr->offset + idx], acc);
  }

  return acc;
}

BValue ___bsts_g_Bosatsu_l_Array_l_map__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len <= 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("map_Array", arr->len);
  for (int64_t idx = 0; idx < arr->len; idx++) {
    data[idx] = call_fn1(fn, arr->data[arr->offset + idx]);
  }

  return bsts_array_wrap(data, 0, arr->len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_map__with__index__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len <= 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("map_with_index_Array", arr->len);
  for (int64_t idx = 0; idx < arr->len; idx++) {
    data[idx] = call_fn2(
        fn,
        arr->data[arr->offset + idx],
        bsts_int64_from_int64(idx));
  }

  return bsts_array_wrap(data, 0, arr->len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_filter__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len <= 0) {
    return bsts_array_empty();
  }

  int64_t idx = 0;
  while (idx < arr->len) {
    BValue item = arr->data[arr->offset + idx];
    BValue keep = call_fn1(fn, item);
    if (!bsts_bool_value(keep)) {
      break;
    }
    idx += 1;
  }

  if (idx >= arr->len) {
    return array;
  }

  int64_t max_out = arr->len - 1;
  BValue* data = bsts_array_alloc_data("filter_Array", max_out);
  if (idx > 0) {
    // Items before idx are already known to pass. Copy directly so we don't
    // re-run the predicate and change evaluation count/ordering.
    memcpy(data, arr->data + arr->offset, sizeof(BValue) * (size_t)idx);
  }

  int64_t out = idx;
  idx += 1;
  while (idx < arr->len) {
    BValue item = arr->data[arr->offset + idx];
    BValue keep = call_fn1(fn, item);
    if (bsts_bool_value(keep)) {
      data[out] = item;
      out += 1;
    }
    idx += 1;
  }

  if (out <= 0) {
    return bsts_array_empty();
  }

  return bsts_array_wrap(data, 0, out);
}

BValue ___bsts_g_Bosatsu_l_Array_l_flat__map__Array(BValue array, BValue fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len <= 0) {
    return bsts_array_empty();
  }

  BSTS_Array** mapped = bsts_array_alloc_parts(arr->len);
  int64_t total = 0;

  for (int64_t idx = 0; idx < arr->len; idx++) {
    BValue item = arr->data[arr->offset + idx];
    BSTS_Array* mapped_arr = bsts_array_unbox(call_fn1(fn, item));
    mapped[idx] = mapped_arr;
    // Each length is at most BSTS_ARRAY_MAX_LEN, so checking after every
    // addition keeps the sum far from overflowing int64_t.
    total += mapped_arr->len;
    if (total > BSTS_ARRAY_MAX_LEN) {
      bsts_abort_length_too_large("flat_map_Array", total, BSTS_ARRAY_MAX_LEN);
    }
  }

  if (total <= 0) {
    return bsts_array_empty();
  }

  int64_t total_len = total;
  BValue* data = bsts_array_alloc_data("flat_map_Array", total_len);
  int64_t write = 0;

  for (int64_t idx = 0; idx < arr->len; idx++) {
    BSTS_Array* mapped_arr = mapped[idx];
    if (mapped_arr->len > 0) {
      memcpy(
          data + write,
          mapped_arr->data + mapped_arr->offset,
          sizeof(BValue) * (size_t)mapped_arr->len);
      write += mapped_arr->len;
    }
  }

  return bsts_array_wrap(data, 0, total_len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_zip__map__Array(BValue left, BValue right, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  int64_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  if (pair_len <= 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("zip_map_Array", pair_len);
  for (int64_t idx = 0; idx < pair_len; idx++) {
    data[idx] = call_fn2(
        fn,
        left_arr->data[left_arr->offset + idx],
        right_arr->data[right_arr->offset + idx]);
  }

  return bsts_array_wrap(data, 0, pair_len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_zip__foldl__Array(BValue left, BValue right, BValue init, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  int64_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  BValue acc = init;
  for (int64_t idx = 0; idx < pair_len; idx++) {
    acc = call_fn3(
        fn,
        acc,
        left_arr->data[left_arr->offset + idx],
        right_arr->data[right_arr->offset + idx]);
  }

  return acc;
}

BValue ___bsts_g_Bosatsu_l_Array_l_zip__sumf__Array(BValue left, BValue right, BValue fn) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  int64_t pair_len = bsts_min_len(left_arr->len, right_arr->len);

  if (pair_len <= 0) {
    return bsts_boxf(0.0);
  }

  // Seed from the first visible pair so left-to-right reductions preserve
  // sign-sensitive values like -0.0 instead of forcing an initial +0.0.
  double acc = bsts_unboxf(call_fn2(
      fn,
      left_arr->data[left_arr->offset],
      right_arr->data[right_arr->offset]));
  for (int64_t idx = 1; idx < pair_len; idx++) {
    acc += bsts_unboxf(call_fn2(
        fn,
        left_arr->data[left_arr->offset + idx],
        right_arr->data[right_arr->offset + idx]));
  }

  return bsts_boxf(acc);
}

BValue ___bsts_g_Bosatsu_l_Array_l_sumf__Array(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);
  if (arr->len <= 0) {
    return bsts_boxf(0.0);
  }

  // Arrays carrying Float64 data are laid out in pointer-sized slots as the
  // raw IEEE-754 bit pattern; this avoids the per-element unboxing overhead in
  // this hot reduction path.
  const double* data = (const double*)(const void*)(arr->data + arr->offset);
  double acc = data[0];
  for (int64_t idx = 1; idx < arr->len; idx++) {
    acc += data[idx];
  }

  return bsts_boxf(acc);
}

BValue ___bsts_g_Bosatsu_l_Array_l_sumsqf__Array(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);
  if (arr->len <= 0) {
    return bsts_boxf(0.0);
  }

  const double* data = (const double*)(const void*)(arr->data + arr->offset);
  double acc = data[0] * data[0];
  for (int64_t idx = 1; idx < arr->len; idx++) {
    acc += data[idx] * data[idx];
  }

  return bsts_boxf(acc);
}

BValue ___bsts_g_Bosatsu_l_Array_l_dotf__Array(BValue left, BValue right) {
  BSTS_Array* left_arr = bsts_array_unbox(left);
  BSTS_Array* right_arr = bsts_array_unbox(right);
  int64_t pair_len = bsts_min_len(left_arr->len, right_arr->len);
  if (pair_len <= 0) {
    return bsts_boxf(0.0);
  }

  const double* left_data = (const double*)(const void*)(left_arr->data + left_arr->offset);
  const double* right_data = (const double*)(const void*)(right_arr->data + right_arr->offset);
  double acc = left_data[0] * right_data[0];
  for (int64_t idx = 1; idx < pair_len; idx++) {
    acc += left_data[idx] * right_data[idx];
  }

  return bsts_boxf(acc);
}

BValue ___bsts_g_Bosatsu_l_Array_l_set__or__self__Array(BValue array, BValue index, BValue value) {
  BSTS_Array* arr = bsts_array_unbox(array);

  int64_t idx = bsts_int64_to_int64(index);
  if (!bsts_index_in_range(idx, arr->len)) {
    return array;
  }

  // In range implies the array is not empty.
  BValue* data = bsts_array_alloc_data("set_or_self_Array", arr->len);
  memcpy(data, arr->data + arr->offset, sizeof(BValue) * (size_t)arr->len);
  data[idx] = value;

  return bsts_array_wrap(data, 0, arr->len);
}

// Copy `arr` with `item` placed before index `at`, for 0 <= at <= len.
static BValue bsts_array_insert_at(BSTS_Array* arr, int64_t at, BValue item, const char* operation) {
  int64_t len = arr->len;
  // bsts_array_alloc_data rejects len + 1 when it passes the maximum, and
  // len is at most that maximum, so the addition cannot overflow.
  BValue* data = bsts_array_alloc_data(operation, len + 1);
  BValue* src = arr->data + arr->offset;

  if (at > 0) {
    memcpy(data, src, sizeof(BValue) * (size_t)at);
  }
  data[at] = item;
  if (at < len) {
    memcpy(data + at + 1, src + at, sizeof(BValue) * (size_t)(len - at));
  }

  return bsts_array_wrap(data, 0, len + 1);
}

BValue ___bsts_g_Bosatsu_l_Array_l_insert__or__self__Array(BValue array, BValue index, BValue item) {
  BSTS_Array* arr = bsts_array_unbox(array);
  int64_t idx = bsts_int64_to_int64(index);

  // An insert at `len` appends, so its range is one wider than a get's.
  if ((idx < 0) || (idx > arr->len)) {
    return array;
  }

  return bsts_array_insert_at(arr, idx, item, "insert_or_self_Array");
}

BValue ___bsts_g_Bosatsu_l_Array_l_remove__or__self__Array(BValue array, BValue index) {
  BSTS_Array* arr = bsts_array_unbox(array);
  int64_t idx = bsts_int64_to_int64(index);

  if (!bsts_index_in_range(idx, arr->len)) {
    return array;
  }

  int64_t len = arr->len - 1;
  if (len == 0) {
    return bsts_array_empty();
  }

  BValue* data = bsts_array_alloc_data("remove_or_self_Array", len);
  BValue* src = arr->data + arr->offset;
  if (idx > 0) {
    memcpy(data, src, sizeof(BValue) * (size_t)idx);
  }
  if (idx < len) {
    memcpy(data + idx, src + idx + 1, sizeof(BValue) * (size_t)(len - idx));
  }

  return bsts_array_wrap(data, 0, len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_append__Array(BValue array, BValue item) {
  BSTS_Array* arr = bsts_array_unbox(array);
  return bsts_array_insert_at(arr, arr->len, item, "append_Array");
}

BValue ___bsts_g_Bosatsu_l_Array_l_sort__Array(BValue array, BValue cmp_fn) {
  BSTS_Array* arr = bsts_array_unbox(array);

  if (arr->len < 2) {
    return array;
  }

  BValue* data = bsts_array_alloc_data("sort_Array", arr->len);
  memcpy(data, arr->data + arr->offset, sizeof(BValue) * (size_t)arr->len);

  bsts_array_stable_sort(data, arr->len, cmp_fn);
  return bsts_array_wrap(data, 0, arr->len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_concat__all__Array(BValue arrays) {
  int64_t total = 0;
  BValue current = arrays;

  while (!bsts_list_is_empty(current)) {
    BSTS_Array* arr = bsts_array_unbox(bsts_list_head(current));
    // As in flat_map_Array, the check after every addition rules out
    // overflowing int64_t.
    total += arr->len;
    if (total > BSTS_ARRAY_MAX_LEN) {
      bsts_abort_length_too_large("concat_all_Array", total, BSTS_ARRAY_MAX_LEN);
    }
    current = bsts_list_tail(current);
  }

  if (total <= 0) {
    return bsts_array_empty();
  }

  int64_t total_len = total;
  BValue* data = bsts_array_alloc_data("concat_all_Array", total_len);

  int64_t write = 0;
  current = arrays;
  while (!bsts_list_is_empty(current)) {
    BSTS_Array* arr = bsts_array_unbox(bsts_list_head(current));
    if (arr->len > 0) {
      memcpy(data + write, arr->data + arr->offset, sizeof(BValue) * (size_t)arr->len);
      write += arr->len;
    }
    current = bsts_list_tail(current);
  }

  return bsts_array_wrap(data, 0, total_len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_slice__Array(BValue array, BValue start, BValue end) {
  BSTS_Array* arr = bsts_array_unbox(array);
  int64_t slice_start = 0;
  int64_t slice_len = 0;

  if (!bsts_slice_range(
          arr->len, bsts_int64_to_int64(start), bsts_int64_to_int64(end),
          &slice_start, &slice_len)) {
    return bsts_array_empty();
  }

  return bsts_array_wrap(arr->data, arr->offset + slice_start, slice_len);
}

BValue ___bsts_g_Bosatsu_l_Array_l_char__Array__to__String(BValue array) {
  BSTS_Array* arr = bsts_array_unbox(array);
  if (arr->len <= 0) {
    return bsts_string_from_utf8_bytes_static(0, NULL);
  }

  size_t total_len = 0;
  for (int64_t idx = 0; idx < arr->len; idx++) {
    BValue ch = arr->data[arr->offset + idx];
    BSTS_String_View view = bsts_string_view_ref(&ch);
    total_len += view.len;
  }

  BValue res = bsts_string_mut(total_len);
  char* out = bsts_string_utf8_bytes_mut(res);
  for (int64_t idx = 0; idx < arr->len; idx++) {
    BValue ch = arr->data[arr->offset + idx];
    BSTS_String_View view = bsts_string_view_ref(&ch);
    memcpy(out, view.bytes, view.len);
    out += view.len;
  }

  return res;
}
