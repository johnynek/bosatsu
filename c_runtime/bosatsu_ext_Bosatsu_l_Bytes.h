#ifndef BOSATSU_EXT_BOSATSU_L_BYTES_H
#define BOSATSU_EXT_BOSATSU_L_BYTES_H

#include "bosatsu_runtime.h"

// Generated callers can see these loops and the callback together. The
// runtime also emits an externally linked definition for native callers.
#ifndef BSTS_BYTES_INLINE
#define BSTS_BYTES_INLINE static inline
#endif

// A byte read from Bytes is an Int64 from 0 through 255.
static inline BValue bsts_byte_to_int64(uint8_t byte)
{
  return bsts_int64_from_int64((int64_t)byte);
}

// Where to write a new value of `len` bytes: `small`, which has room for
// BSTS_TINY_BYTES_MAX_LEN, when they fit an immediate (bsts_bytes_wrap then
// copies them into one), else storage from the collector. `operation` names
// the Bosatsu function in the message if this aborts.
uint8_t *bsts_bytes_build(const char *operation, size_t len, uint8_t *small);

BValue bsts_glob_Bosatsu_l_Bytes_l_empty__Bytes(void);

BSTS_BYTES_INLINE BValue bsts_glob_Bosatsu_l_Bytes_l_tabulate__Bytes(BValue n, BValue fn)
{
  int64_t count = bsts_int64_to_int64(n);
  if (count <= 0)
  {
    return bsts_bytes_empty();
  }

  size_t len = (size_t)count;
  uint8_t small[BSTS_TINY_BYTES_MAX_LEN];
  uint8_t *data = bsts_bytes_build("tabulate_Bytes", len, small);
  const BSTS_Call call = bsts_prepare_call(fn);
  for (size_t idx = 0; idx < len; idx++)
  {
    // Narrowing keeps the low eight bits, like int_List_to_Bytes.
    data[idx] = (uint8_t)bsts_int64_to_bits(call_prepared1(call, bsts_int64_from_int64((int64_t)idx)));
  }

  return bsts_bytes_wrap(data, len);
}

BValue bsts_glob_Bosatsu_l_Bytes_l_int__List__to__Bytes(BValue ints);
BValue bsts_glob_Bosatsu_l_Bytes_l_int__Array__to__Bytes(BValue ints);
BValue bsts_glob_Bosatsu_l_Bytes_l_bytes__to__Int__List(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_bytes__to__Int__Array(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_cmp__Bytes(BValue left, BValue right);
BValue bsts_glob_Bosatsu_l_Bytes_l_length__Bytes(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_bytes__to__hex__String(BValue bytes);

BSTS_BYTES_INLINE BValue bsts_glob_Bosatsu_l_Bytes_l_get__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, b.len))
  {
    return call_fn1(map_fn, bsts_byte_to_int64(b.data[idx]));
  }

  return call_fn1(default_fn, index);
}

BSTS_BYTES_INLINE BValue bsts_glob_Bosatsu_l_Bytes_l_get__or__else__Bytes(BValue bytes, BValue index, BValue default_fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_index_in_range(idx, b.len))
  {
    return bsts_byte_to_int64(b.data[idx]);
  }

  return call_fn1(default_fn, index);
}

// The 2, 4 or 8 bytes that start at the index, read as one number with the
// first byte the least significant (le) or the most significant (be).
// Two and four bytes give unsigned values, so a negative default_value
// always distinguishes a miss from a successful read.
BValue bsts_glob_Bosatsu_l_Bytes_l_get__le16__or__Bytes(BValue bytes, BValue index, BValue default_value);
BValue bsts_glob_Bosatsu_l_Bytes_l_get__be16__or__Bytes(BValue bytes, BValue index, BValue default_value);
BValue bsts_glob_Bosatsu_l_Bytes_l_get__le32__or__Bytes(BValue bytes, BValue index, BValue default_value);
BValue bsts_glob_Bosatsu_l_Bytes_l_get__be32__or__Bytes(BValue bytes, BValue index, BValue default_value);
// (Bytes, Int64, Int64 -> a, Int64 -> a) -> a: 8 bytes give the bits of an
// Int64, so no Int64 is left over to mean that they are not all in range.
// The result is map_fn of the number, or default_fn(index) on a miss.
BSTS_BYTES_INLINE BValue bsts_glob_Bosatsu_l_Bytes_l_get__le64__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_width_in_range(idx, b.len, 8))
  {
    return call_fn1(map_fn, bsts_int64_from_bits(bsts_load_le64(b.data + idx)));
  }
  return call_fn1(default_fn, index);
}

BSTS_BYTES_INLINE BValue bsts_glob_Bosatsu_l_Bytes_l_get__be64__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);
  int64_t idx = bsts_int64_to_int64(index);
  if (bsts_width_in_range(idx, b.len, 8))
  {
    return call_fn1(map_fn, bsts_int64_from_bits(bsts_load_be64(b.data + idx)));
  }
  return call_fn1(default_fn, index);
}

BSTS_BYTES_INLINE BValue bsts_glob_Bosatsu_l_Bytes_l_foldl__Bytes(BValue bytes, BValue init, BValue fn)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  if (b.len == 0)
  {
    return init;
  }
  const BSTS_Call call = bsts_prepare_call(fn);
  BValue acc = init;
  for (size_t idx = 0; idx < b.len; idx++)
  {
    acc = call_prepared2(call, acc, bsts_byte_to_int64(b.data[idx]));
  }

  return acc;
}

BSTS_BYTES_INLINE BValue bsts_glob_Bosatsu_l_Bytes_l_foldr__Bytes(BValue bytes, BValue fn, BValue init)
{
  BSTS_Bytes b = bsts_bytes_view(&bytes);

  if (b.len == 0)
  {
    return init;
  }
  const BSTS_Call call = bsts_prepare_call(fn);
  BValue acc = init;
  for (size_t idx = b.len; idx > 0; idx--)
  {
    acc = call_prepared2(call, bsts_byte_to_int64(b.data[idx - 1]), acc);
  }

  return acc;
}

BValue bsts_glob_Bosatsu_l_Bytes_l_get64__array__Bytes(BValue bytes, BValue offset, BValue max_words, BValue big_endian);
BValue bsts_glob_Bosatsu_l_Bytes_l_concat__all__Bytes(BValue chunks);
BValue bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(BValue bytes, BValue start, BValue end);
BValue bsts_glob_Bosatsu_l_Bytes_l_starts__with__Bytes(BValue bytes, BValue prefix);
BValue bsts_glob_Bosatsu_l_Bytes_l_ends__with__Bytes(BValue bytes, BValue suffix);
BValue bsts_glob_Bosatsu_l_Bytes_l_index__of__Bytes(BValue bytes, BValue needle, BValue start);
BValue bsts_glob_Bosatsu_l_Bytes_l_string__to__utf8__Bytes(BValue str);
BValue bsts_glob_Bosatsu_l_Bytes_l_utf8__Bytes__to__String(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_get__utf8__Char__Bytes(BValue bytes, BValue index);

#undef BSTS_BYTES_INLINE
#endif
