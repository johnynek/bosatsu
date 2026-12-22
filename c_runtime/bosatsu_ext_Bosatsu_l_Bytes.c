#include "bosatsu_ext_Bosatsu_l_Bytes.h"
#include "bosatsu_array_internal.h"

#include <gc.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// The longest Bytes whose storage, with the collector's padding, has a size
// that fits in ptrdiff_t.
#define BSTS_BYTES_MAX_LEN ((size_t)PTRDIFF_MAX - 1)

// `operation` names the Bosatsu function in the message if this aborts.
static uint8_t *bsts_bytes_alloc_for(const char *operation, size_t len)
{
  if (len == 0)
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

uint8_t *bsts_bytes_alloc_data(size_t len)
{
  return bsts_bytes_alloc_for("Bytes", len);
}

// Where to write a new value of `len` bytes: `small`, which has room for
// BSTS_TINY_BYTES_MAX_LEN, when they fit an immediate (bsts_bytes_wrap then
// copies them into one), else storage from the collector. `operation` names
// the Bosatsu function in the message if this aborts.
static uint8_t *bsts_bytes_build(const char *operation, size_t len, uint8_t *small)
{
  return (len <= BSTS_TINY_BYTES_MAX_LEN) ? small : bsts_bytes_alloc_for(operation, len);
}

BValue bsts_bytes_wrap(const uint8_t *data, size_t len)
{
  if (len <= BSTS_TINY_BYTES_MAX_LEN)
  {
    return bsts_tiny_string_from_bytes(len, (const char *)data);
  }

  BSTS_Bytes *bytes = (BSTS_Bytes *)GC_malloc(sizeof(BSTS_Bytes));
  if (bytes == NULL)
  {
    perror("GC_malloc failure in bsts_bytes_wrap");
    abort();
  }

  bytes->data = data;
  bytes->len = len;
  return BSTS_VALUE_FROM_PTR(bytes);
}

BValue bsts_bytes_empty(void)
{
  return bsts_bytes_wrap(NULL, 0);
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

// Decodes the code point that starts at position `idx`, which is below
// `len`.
static _Bool bsts_decode_utf8_code_point(
    const uint8_t *data,
    size_t len,
    size_t idx,
    int *code_point,
    int *width)
{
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
  int64_t count = bsts_int64_to_int64(n);
  if (count <= 0)
  {
    return bsts_bytes_empty();
  }

  size_t len = (size_t)count;
  uint8_t small[BSTS_TINY_BYTES_MAX_LEN];
  uint8_t *data = bsts_bytes_build("tabulate_Bytes", len, small);
  for (size_t idx = 0; idx < len; idx++)
  {
    // Narrowing keeps the low eight bits, like int_List_to_Bytes.
    data[idx] = (uint8_t)bsts_int64_to_bits(call_fn1(fn, bsts_int64_from_int64((int64_t)idx)));
  }

  return bsts_bytes_wrap(data, len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_int__List__to__Bytes(BValue ints)
{
  size_t count = 0;
  BValue current = ints;

  while (!bsts_list_is_empty(current))
  {
    count += 1;
    current = bsts_list_tail(current);
  }

  if (count == 0)
  {
    return bsts_bytes_empty();
  }

  uint8_t small[BSTS_TINY_BYTES_MAX_LEN];
  uint8_t *data = bsts_bytes_build("int_List_to_Bytes", count, small);
  current = ints;
  size_t idx = 0;
  while (!bsts_list_is_empty(current))
  {
    data[idx] = bsts_byte_from_int(bsts_list_head(current));
    idx += 1;
    current = bsts_list_tail(current);
  }

  return bsts_bytes_wrap(data, count);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_int__Array__to__Bytes(BValue ints)
{
  BSTS_Array *arr = BSTS_PTR(BSTS_Array, ints);
  if (arr->len == 0)
  {
    return bsts_bytes_empty();
  }

  uint8_t small[BSTS_TINY_BYTES_MAX_LEN];
  uint8_t *data = bsts_bytes_build("int_Array_to_Bytes", arr->len, small);
  for (size_t idx = 0; idx < arr->len; idx++)
  {
    data[idx] = bsts_byte_from_int(arr->data[idx]);
  }

  return bsts_bytes_wrap(data, arr->len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__Int__List(BValue bytes)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  BValue result = bsts_list_empty();
  for (size_t idx = b.len; idx > 0; idx--)
  {
    int value = (int)b.data[idx - 1];
    result = bsts_list_cons(bsts_integer_from_int(value), result);
  }

  return result;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__Int__Array(BValue bytes)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  if (b.len == 0)
  {
    return bsts_array_wrap(NULL, 0);
  }

  BValue *data = bsts_array_alloc_data("bytes_to_Int_Array", b.len);
  for (size_t idx = 0; idx < b.len; idx++)
  {
    int value = (int)b.data[idx];
    data[idx] = bsts_integer_from_int(value);
  }

  return bsts_array_wrap(data, b.len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_cmp__Bytes(BValue left, BValue right)
{
  BSTS_Bytes a = bsts_bytes_view(&left);
  BSTS_Bytes b = bsts_bytes_view(&right);
  size_t len = a.len < b.len ? a.len : b.len;
  // Empty slices may have NULL data. memcmp returns a sign, not an enum tag.
  int cmp = len ? memcmp(a.data, b.data, len) : 0;
  if (cmp == 0)
  {
    // Compare the lengths rather than narrowing their difference to an int.
    cmp = (a.len > b.len) - (a.len < b.len);
  }
  return bsts_tag_value(cmp < 0 ? 0 : cmp > 0 ? 2 : 1);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_length__Bytes(BValue bytes)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  return bsts_int64_from_int64((int64_t)b.len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__hex__String(BValue bytes)
{
  static const char digits[] = "0123456789abcdef";
  BSTS_Bytes src = bsts_bytes_view(&bytes);
  size_t len = src.len;
  BValue result = bsts_string_mut(2 * len);
  char *out = bsts_string_utf8_bytes_mut(result);
  for (size_t i = 0; i < len; ++i)
  {
    uint8_t byte = src.data[i];
    out[2 * i] = digits[byte >> 4];
    out[2 * i + 1] = digits[byte & 15];
  }
  return result;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_get__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, b.len))
  {
    return call_fn1(map_fn, bsts_byte_to_int64(b.data[idx]));
  }

  return call_fn1(default_fn, index);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_get__or__Bytes(BValue bytes, BValue index, BValue default_fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, b.len))
  {
    return bsts_byte_to_int64(b.data[idx]);
  }

  return call_fn1(default_fn, index);
}

// Whether the `width` bytes that start at `idx` are all among `len` bytes.
// Written so that nothing overflows for any idx.
static inline _Bool bsts_width_in_range(int64_t idx, size_t len, size_t width)
{
  return idx >= 0 && len >= width && (uint64_t)idx <= (uint64_t)(len - width);
}

// The bytes at `p` as one number. Each is written as shifts of single
// bytes, which does not depend on the byte order or the alignment rules of
// the machine, and which compilers turn into one load, with a byte swap
// where the orders differ.
static inline uint32_t bsts_load_le32(const uint8_t *p)
{
  return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

static inline uint32_t bsts_load_be32(const uint8_t *p)
{
  return (uint32_t)p[3] | ((uint32_t)p[2] << 8) | ((uint32_t)p[1] << 16) | ((uint32_t)p[0] << 24);
}

static inline uint64_t bsts_load_le64(const uint8_t *p)
{
  return (uint64_t)bsts_load_le32(p) | ((uint64_t)bsts_load_le32(p + 4) << 32);
}

static inline uint64_t bsts_load_be64(const uint8_t *p)
{
  return (uint64_t)bsts_load_be32(p + 4) | ((uint64_t)bsts_load_be32(p) << 32);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_get__le32__or__Bytes(BValue bytes, BValue index, BValue default_value)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_width_in_range(idx, b.len, 4))
  {
    return bsts_int64_from_bits((uint64_t)bsts_load_le32(b.data + idx));
  }
  return default_value;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_get__be32__or__Bytes(BValue bytes, BValue index, BValue default_value)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_width_in_range(idx, b.len, 4))
  {
    return bsts_int64_from_bits((uint64_t)bsts_load_be32(b.data + idx));
  }
  return default_value;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_get__le64__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_width_in_range(idx, b.len, 8))
  {
    return call_fn1(map_fn, bsts_int64_from_bits(bsts_load_le64(b.data + idx)));
  }
  return call_fn1(default_fn, bsts_unit_value());
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_get__be64__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_width_in_range(idx, b.len, 8))
  {
    return call_fn1(map_fn, bsts_int64_from_bits(bsts_load_be64(b.data + idx)));
  }
  return call_fn1(default_fn, bsts_unit_value());
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_foldl__Bytes(BValue bytes, BValue init, BValue fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  BValue acc = init;
  for (size_t idx = 0; idx < b.len; idx++)
  {
    acc = call_fn2(fn, acc, bsts_byte_to_int64(b.data[idx]));
  }

  return acc;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_foldr__Bytes(BValue bytes, BValue fn, BValue init)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  BValue acc = init;
  for (size_t idx = b.len; idx > 0; idx--)
  {
    acc = call_fn2(fn, bsts_byte_to_int64(b.data[idx - 1]), acc);
  }

  return acc;
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_concat__all__Bytes(BValue chunks)
{
  size_t total = 0;
  BValue current = chunks;

  while (!bsts_list_is_empty(current))
  {
    BValue chunk = bsts_list_head(current);
    BSTS_Bytes b = bsts_bytes_view(&chunk);
    // Both lengths are at most BSTS_BYTES_MAX_LEN, which is below half of
    // SIZE_MAX, so checking after every addition keeps the sum from wrapping.
    total += b.len;
    if (total > BSTS_BYTES_MAX_LEN)
    {
      bsts_abort_length_too_large("concat_all_Bytes", total, BSTS_BYTES_MAX_LEN);
    }
    current = bsts_list_tail(current);
  }

  if (total == 0)
  {
    return bsts_bytes_empty();
  }

  uint8_t small[BSTS_TINY_BYTES_MAX_LEN];
  uint8_t *data = bsts_bytes_build("concat_all_Bytes", total, small);
  size_t write = 0;
  current = chunks;
  while (!bsts_list_is_empty(current))
  {
    BValue chunk = bsts_list_head(current);
    BSTS_Bytes b = bsts_bytes_view(&chunk);
    if (b.len > 0)
    {
      memcpy(data + write, b.data, b.len);
      write += b.len;
    }
    current = bsts_list_tail(current);
  }

  return bsts_bytes_wrap(data, total);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_slice__Bytes(BValue bytes, BValue start, BValue end)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  size_t slice_start = 0;
  size_t slice_len = 0;

  if (!bsts_slice_range(
          b.len, bsts_int64_to_int64(start), bsts_int64_to_int64(end),
          &slice_start, &slice_len))
  {
    return bsts_bytes_empty();
  }

  // A short slice is copied into an immediate. A longer one shares the
  // storage, with its data pointing at its first byte. That storage is never
  // the word of `bytes`: an immediate has no slice that long.
  return bsts_bytes_wrap(b.data + slice_start, slice_len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_starts__with__Bytes(BValue bytes, BValue prefix)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  BSTS_Bytes p = bsts_bytes_view(&prefix);

  if (p.len > b.len)
  {
    return bsts_bool(0);
  }
  if (p.len == 0)
  {
    return bsts_bool(1);
  }

  _Bool equal = memcmp(
                    b.data,
                    p.data,
                    p.len) == 0;
  return bsts_bool(equal);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_ends__with__Bytes(BValue bytes, BValue suffix)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  BSTS_Bytes s = bsts_bytes_view(&suffix);

  if (s.len > b.len)
  {
    return bsts_bool(0);
  }
  if (s.len == 0)
  {
    return bsts_bool(1);
  }

  size_t start = b.len - s.len;
  _Bool equal = memcmp(
                    b.data + start,
                    s.data,
                    s.len) == 0;
  return bsts_bool(equal);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_index__of__Bytes(BValue bytes, BValue needle, BValue start)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  BSTS_Bytes n = bsts_bytes_view(&needle);

  // The search starts at `start` clamped into the value.
  int64_t start_arg = bsts_int64_to_int64(start);
  size_t start_idx = 0;
  if (start_arg > 0)
  {
    start_idx = (uint64_t)start_arg > (uint64_t)b.len ? b.len : (size_t)start_arg;
  }

  if (n.len == 0)
  {
    return bsts_option_some(bsts_int64_from_int64((int64_t)start_idx));
  }

  // Compare the lengths first: the subtraction below must not wrap.
  if (n.len > b.len)
  {
    return bsts_option_none();
  }
  size_t max_start = b.len - n.len;

  const uint8_t *haystack = b.data;
  const uint8_t *needle_data = n.data;

  for (size_t idx = start_idx; idx <= max_start; idx++)
  {
    if (memcmp(haystack + idx, needle_data, n.len) == 0)
    {
      return bsts_option_some(bsts_int64_from_int64((int64_t)idx));
    }
  }

  return bsts_option_none();
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_string__to__utf8__Bytes(BValue str)
{
  BSTS_String_View view = bsts_string_view_ref(&str);
  // A short String becomes an immediate, which is the String's own word when
  // it is an immediate already. A longer one shares its bytes: they are never
  // in the word of `str`, which holds at most BSTS_TINY_BYTES_MAX_LEN.
  return bsts_bytes_wrap((const uint8_t *)view.bytes, view.len);
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_utf8__Bytes__to__String(BValue bytes)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  if (b.len == 0)
  {
    return bsts_option_some(bsts_string_from_utf8_bytes_static(0, NULL));
  }

  const uint8_t *data = b.data;
  if (!bsts_utf8_is_valid((const char *)data, b.len))
  {
    return bsts_option_none();
  }

  // This constructor shares the storage of a long String and copies a
  // short one.
  return bsts_option_some(bsts_string_from_utf8_bytes_static(b.len, (const char *)data));
}

BValue ___bsts_g_Bosatsu_l_Bytes_l_utf8__Char__at(BValue bytes, BValue index)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  int64_t idx = bsts_int64_to_int64(index);
  if (!bsts_index_in_range(idx, b.len))
  {
    return bsts_option_none();
  }

  int cp = 0;
  int width = 0;
  if (!bsts_decode_utf8_code_point(b.data, b.len, (size_t)idx, &cp, &width))
  {
    return bsts_option_none();
  }

  return bsts_option_some(bsts_char_from_code_point(cp));
}
