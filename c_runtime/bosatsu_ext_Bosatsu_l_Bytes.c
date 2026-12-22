#include "bosatsu_ext_Bosatsu_l_Bytes.h"
#include "bosatsu_array_internal.h"

#include <gc.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

BSTS_Bytes *bsts_bytes_unbox(BValue bytes)
{
  return BSTS_PTR(BSTS_Bytes, bytes);
}

// The longest Bytes whose storage, with the collector's padding, has a size
// that fits in ptrdiff_t.
#define BSTS_BYTES_MAX_LEN ((int64_t)PTRDIFF_MAX - 1)

// `operation` names the Bosatsu function in the message if this aborts.
static uint8_t *bsts_bytes_alloc_for(const char *operation, int64_t len)
{
  if (len <= 0)
  {
    return NULL;
  }
  if (len > BSTS_BYTES_MAX_LEN)
  {
    bsts_abort_length_too_large(operation, len, BSTS_BYTES_MAX_LEN);
  }

  uint8_t *data = (uint8_t *)GC_malloc_atomic(BSTS_BUFFER_BYTES(len));
  if (data == NULL)
  {
    bsts_abort_out_of_memory(operation, len);
  }
  return data;
}

uint8_t *bsts_bytes_alloc_data(int64_t len)
{
  return bsts_bytes_alloc_for("Bytes", len);
}

BValue bsts_bytes_wrap(uint8_t *data, int64_t offset, int64_t len)
{
  BSTS_Bytes *bytes = (BSTS_Bytes *)GC_malloc(sizeof(BSTS_Bytes));
  if (bytes == NULL)
  {
    perror("GC_malloc failure in bsts_bytes_wrap");
    abort();
  }

  bytes->data = data;
  bytes->offset = offset;
  bytes->len = len;
  return BSTS_VALUE_FROM_PTR(bytes);
}

BValue bsts_bytes_empty(void)
{
  return bsts_bytes_wrap(NULL, 0, 0);
}

static uint8_t bsts_byte_from_int(BValue value)
{
  uint64_t low = bsts_integer_to_low_uint64(value);
  return (uint8_t)(low & 0xffULL);
}

// A byte read from Bytes is an Int64 from 0 through 255.
static BValue bsts_byte_to_int64(uint8_t byte)
{
  return bsts_int64_from_int64((int64_t)byte);
}

static _Bool bsts_decode_utf8_code_point(
    const uint8_t *data,
    int64_t len,
    int64_t idx,
    int *code_point,
    int *width)
{
  if (idx < 0 || idx >= len)
  {
    return 0;
  }

  int b0 = (int)data[idx];
  if (b0 <= 0x7f)
  {
    *code_point = b0;
    *width = 1;
    return 1;
  }

  if ((b0 & 0xe0) == 0xc0)
  {
    if (idx + 2 > len)
    {
      return 0;
    }
    int b1 = (int)data[idx + 1];
    if ((b1 & 0xc0) != 0x80)
    {
      return 0;
    }
    int cp = ((b0 & 0x1f) << 6) | (b1 & 0x3f);
    if (cp < 0x80)
    {
      return 0;
    }
    *code_point = cp;
    *width = 2;
    return 1;
  }

  if ((b0 & 0xf0) == 0xe0)
  {
    if (idx + 3 > len)
    {
      return 0;
    }
    int b1 = (int)data[idx + 1];
    int b2 = (int)data[idx + 2];
    if ((b1 & 0xc0) != 0x80 || (b2 & 0xc0) != 0x80)
    {
      return 0;
    }
    int cp = ((b0 & 0x0f) << 12) | ((b1 & 0x3f) << 6) | (b2 & 0x3f);
    if (cp < 0x800 || (cp >= 0xd800 && cp <= 0xdfff))
    {
      return 0;
    }
    *code_point = cp;
    *width = 3;
    return 1;
  }

  if ((b0 & 0xf8) == 0xf0)
  {
    if (idx + 4 > len)
    {
      return 0;
    }
    int b1 = (int)data[idx + 1];
    int b2 = (int)data[idx + 2];
    int b3 = (int)data[idx + 3];
    if ((b1 & 0xc0) != 0x80 || (b2 & 0xc0) != 0x80 || (b3 & 0xc0) != 0x80)
    {
      return 0;
    }
    int cp = ((b0 & 0x07) << 18) |
             ((b1 & 0x3f) << 12) |
             ((b2 & 0x3f) << 6) |
             (b3 & 0x3f);
    if (cp < 0x10000 || cp > 0x10ffff)
    {
      return 0;
    }
    *code_point = cp;
    *width = 4;
    return 1;
  }

  return 0;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_empty__Bytes(void)
{
  return bsts_bytes_empty();
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_tabulate__Bytes(BValue n, BValue fn)
{
  int64_t len = bsts_int64_to_int64(n);
  if (len <= 0)
  {
    return bsts_bytes_empty();
  }

  uint8_t *data = bsts_bytes_alloc_for("tabulate_Bytes", len);
  for (int64_t idx = 0; idx < len; idx++)
  {
    // Narrowing keeps the low eight bits, like int_List_to_Bytes.
    data[idx] = (uint8_t)bsts_int64_to_bits(call_fn1(fn, bsts_int64_from_int64(idx)));
  }

  return bsts_bytes_wrap(data, 0, len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_int__List__to__Bytes(BValue ints)
{
  int64_t count = 0;
  BValue current = ints;

  while (!bsts_list_is_empty(current))
  {
    count += 1;
    current = bsts_list_tail(current);
  }

  if (count <= 0)
  {
    return bsts_bytes_empty();
  }

  uint8_t *data = bsts_bytes_alloc_for("int_List_to_Bytes", count);
  current = ints;
  int64_t idx = 0;
  while (!bsts_list_is_empty(current))
  {
    data[idx] = bsts_byte_from_int(bsts_list_head(current));
    idx += 1;
    current = bsts_list_tail(current);
  }

  return bsts_bytes_wrap(data, 0, count);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_int__Array__to__Bytes(BValue ints)
{
  BSTS_Array *arr = BSTS_PTR(BSTS_Array, ints);
  if (arr->len <= 0)
  {
    return bsts_bytes_empty();
  }

  uint8_t *data = bsts_bytes_alloc_for("int_Array_to_Bytes", arr->len);
  for (int64_t idx = 0; idx < arr->len; idx++)
  {
    data[idx] = bsts_byte_from_int(arr->data[arr->offset + idx]);
  }

  return bsts_bytes_wrap(data, 0, arr->len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__Int__List(BValue bytes)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);

  BValue result = bsts_list_empty();
  for (int64_t idx = b->len - 1; idx >= 0; idx--)
  {
    int value = (int)b->data[b->offset + idx];
    result = bsts_list_cons(bsts_integer_from_int(value), result);
  }

  return result;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__Int__Array(BValue bytes)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);
  if (b->len <= 0)
  {
    return bsts_array_wrap(NULL, 0, 0);
  }

  BValue *data = bsts_array_alloc_data("bytes_to_Int_Array", b->len);
  for (int64_t idx = 0; idx < b->len; idx++)
  {
    int value = (int)b->data[b->offset + idx];
    data[idx] = bsts_integer_from_int(value);
  }

  return bsts_array_wrap(data, 0, b->len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_cmp__Bytes(BValue left, BValue right)
{
  BSTS_Bytes *a = bsts_bytes_unbox(left);
  BSTS_Bytes *b = bsts_bytes_unbox(right);
  int64_t len = a->len < b->len ? a->len : b->len;
  // Empty slices may have NULL data. memcmp returns a sign, not an enum tag.
  int cmp = len ? memcmp(a->data + a->offset, b->data + b->offset, (size_t)len) : 0;
  if (cmp == 0)
  {
    // Compare the lengths without narrowing their 64-bit difference.
    cmp = (a->len > b->len) - (a->len < b->len);
  }
  return bsts_tag_value(cmp < 0 ? 0 : cmp > 0 ? 2 : 1);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_length__Bytes(BValue bytes)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);
  return bsts_int64_from_int64(b->len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__hex__String(BValue bytes)
{
  static const char digits[] = "0123456789abcdef";
  BSTS_Bytes *src = bsts_bytes_unbox(bytes);
  size_t len = (size_t)src->len;
  BValue result = bsts_string_mut(2 * len);
  char *out = bsts_string_utf8_bytes_mut(result);
  for (size_t i = 0; i < len; ++i)
  {
    uint8_t byte = src->data[src->offset + i];
    out[2 * i] = digits[byte >> 4];
    out[2 * i + 1] = digits[byte & 15];
  }
  return result;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_get__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, b->len))
  {
    return call_fn1(map_fn, bsts_byte_to_int64(b->data[b->offset + idx]));
  }

  return call_fn1(default_fn, index);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_get__or__Bytes(BValue bytes, BValue index, BValue default_fn)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, b->len))
  {
    return bsts_byte_to_int64(b->data[b->offset + idx]);
  }

  return call_fn1(default_fn, index);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_foldl__Bytes(BValue bytes, BValue init, BValue fn)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);

  BValue acc = init;
  for (int64_t idx = 0; idx < b->len; idx++)
  {
    acc = call_fn2(fn, acc, bsts_byte_to_int64(b->data[b->offset + idx]));
  }

  return acc;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_concat__all__Bytes(BValue chunks)
{
  int64_t total = 0;
  BValue current = chunks;

  while (!bsts_list_is_empty(current))
  {
    BSTS_Bytes *b = bsts_bytes_unbox(bsts_list_head(current));
    // Subtract before adding: both lengths are at most BSTS_BYTES_MAX_LEN,
    // which is close enough to INT64_MAX that their sum could overflow.
    if (b->len > BSTS_BYTES_MAX_LEN - total)
    {
      // Report the largest length a message can hold when the true sum
      // does not fit.
      int64_t sum = (b->len > INT64_MAX - total) ? INT64_MAX : total + b->len;
      bsts_abort_length_too_large("concat_all_Bytes", sum, BSTS_BYTES_MAX_LEN);
    }
    total += b->len;
    current = bsts_list_tail(current);
  }

  if (total <= 0)
  {
    return bsts_bytes_empty();
  }

  int64_t total_len = total;
  uint8_t *data = bsts_bytes_alloc_for("concat_all_Bytes", total_len);
  int64_t write = 0;
  current = chunks;
  while (!bsts_list_is_empty(current))
  {
    BSTS_Bytes *b = bsts_bytes_unbox(bsts_list_head(current));
    if (b->len > 0)
    {
      memcpy(data + write, b->data + b->offset, (size_t)b->len);
      write += b->len;
    }
    current = bsts_list_tail(current);
  }

  return bsts_bytes_wrap(data, 0, total_len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_slice__Bytes(BValue bytes, BValue start, BValue end)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);
  int64_t slice_start = 0;
  int64_t slice_len = 0;

  if (!bsts_slice_range(
          b->len, bsts_int64_to_int64(start), bsts_int64_to_int64(end),
          &slice_start, &slice_len))
  {
    return bsts_bytes_empty();
  }

  return bsts_bytes_wrap(b->data, b->offset + slice_start, slice_len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_starts__with__Bytes(BValue bytes, BValue prefix)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);
  BSTS_Bytes *p = bsts_bytes_unbox(prefix);

  if (p->len > b->len)
  {
    return bsts_bool(0);
  }
  if (p->len == 0)
  {
    return bsts_bool(1);
  }

  _Bool equal = memcmp(
                    b->data + b->offset,
                    p->data + p->offset,
                    (size_t)p->len) == 0;
  return bsts_bool(equal);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_ends__with__Bytes(BValue bytes, BValue suffix)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);
  BSTS_Bytes *s = bsts_bytes_unbox(suffix);

  if (s->len > b->len)
  {
    return bsts_bool(0);
  }
  if (s->len == 0)
  {
    return bsts_bool(1);
  }

  int64_t start = b->len - s->len;
  _Bool equal = memcmp(
                    b->data + b->offset + start,
                    s->data + s->offset,
                    (size_t)s->len) == 0;
  return bsts_bool(equal);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_index__of__Bytes(BValue bytes, BValue needle, BValue start)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);
  BSTS_Bytes *n = bsts_bytes_unbox(needle);

  int64_t start_idx = bsts_int64_to_int64(start);
  if (start_idx < 0)
  {
    start_idx = 0;
  }
  else if (start_idx > b->len)
  {
    start_idx = b->len;
  }

  if (n->len == 0)
  {
    return bsts_option_some(bsts_int64_from_int64(start_idx));
  }

  int64_t max_start = b->len - n->len;
  if (start_idx > max_start)
  {
    return bsts_option_none();
  }

  const uint8_t *haystack = b->data + b->offset;
  const uint8_t *needle_data = n->data + n->offset;

  for (int64_t idx = start_idx; idx <= max_start; idx++)
  {
    if (memcmp(haystack + idx, needle_data, (size_t)n->len) == 0)
    {
      return bsts_option_some(bsts_int64_from_int64(idx));
    }
  }

  return bsts_option_none();
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_string__to__utf8__Bytes(BValue str)
{
  // Tiny strings (<= 5 bytes) are immediate values and their byte view points
  // into the current stack slot, so we must copy those bytes.
  size_t raw_len = bsts_string_utf8_len_ref(&str);
  if (raw_len == 0)
  {
    return bsts_bytes_empty();
  }

  // A String is at most BSTS_STRING_MAX_LEN bytes, which fits in int64_t.
  int64_t len = (int64_t)raw_len;
  const char *src = bsts_string_utf8_bytes_ref(&str);
  if (raw_len <= (size_t)BSTS_TINY_STRING_MAX_LEN)
  {
    uint8_t *data = bsts_bytes_alloc_for("string_to_utf8_Bytes", len);
    memcpy(data, src, (size_t)len);
    return bsts_bytes_wrap(data, 0, len);
  }

  // For non-tiny strings we can share the UTF-8 storage without copying.
  return bsts_bytes_wrap((uint8_t *)src, 0, len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_utf8__Bytes__to__String(BValue bytes)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);
  if (b->len == 0)
  {
    return bsts_option_some(bsts_string_from_utf8_bytes_static(0, NULL));
  }

  const uint8_t *data = b->data + b->offset;
  if (!bsts_utf8_is_valid((const char *)data, (size_t)b->len))
  {
    return bsts_option_none();
  }

  // This constructor shares storage for long strings and only copies for
  // small inline string representations.
  return bsts_option_some(bsts_string_from_utf8_bytes_static((size_t)b->len, (const char *)data));
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_utf8__Char__at(BValue bytes, BValue index)
{
  BSTS_Bytes *b = bsts_bytes_unbox(bytes);
  int64_t idx = bsts_int64_to_int64(index);
  if (!bsts_index_in_range(idx, b->len))
  {
    return bsts_option_none();
  }

  int cp = 0;
  int width = 0;
  if (!bsts_decode_utf8_code_point(b->data + b->offset, b->len, idx, &cp, &width))
  {
    return bsts_option_none();
  }

  return bsts_option_some(bsts_char_from_code_point(cp));
}
