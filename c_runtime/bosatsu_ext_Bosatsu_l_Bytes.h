#ifndef BOSATSU_EXT_BOSATSU_L_BYTES_H
#define BOSATSU_EXT_BOSATSU_L_BYTES_H

#include "bosatsu_runtime.h"

#include <stddef.h>
#include <stdint.h>

// A Bytes value has one of two forms.
//
//   - An immediate, for at most BSTS_TINY_BYTES_MAX_LEN bytes. It has the
//     encoding of a tiny String (BSTS_TINY_STRING_LITERAL in
//     bosatsu_runtime.h): the low byte holds the tag and the length, and
//     the bytes follow in memory order. A few bytes read from a file or
//     sliced out of a buffer therefore cost no allocation, and a short
//     String and its UTF-8 bytes are the same word.
//   - A pointer to a BSTS_Bytes: `len` bytes starting at `data`. This is the
//     layout of an Array with one-byte items (BSTS_Array in
//     bosatsu_ext_Bosatsu_l_Array.h), and what is said there holds here:
//     the bytes are never written once Bosatsu code can see the value, data
//     may be NULL when len is zero, and a slice points into the storage of
//     the value it came from. A Bytes made from a String points into that
//     String's storage.
//
// Both forms are part of the runtime's interface. Every Bytes the runtime
// builds that fits an immediate is one. A reader does not rely on that,
// since a BSTS_Bytes written by hand can be any length: it takes the bytes
// with bsts_bytes_view, or tests bsts_is_immediate as that does.
#define BSTS_TINY_BYTES_MAX_LEN BSTS_TINY_STRING_MAX_LEN

typedef struct
{
  const uint8_t *data;
  size_t len;
} BSTS_Bytes;

_Static_assert(sizeof(BSTS_Bytes) == 2 * sizeof(BValue), "a Bytes header must stay two words");

// The bytes of a value in either form. For an immediate, data points into
// the word at `value_ref`. It is good only while that word stays where it is
// and unchanged, so it must not be kept in anything that outlives the
// variable: copy the bytes, or keep the BValue and take the view again.
static inline BSTS_Bytes bsts_bytes_view(const BValue *value_ref)
{
  BValue value = *value_ref;
  if (bsts_is_immediate(value))
  {
    BSTS_Bytes view;
    view.data = (const uint8_t *)bsts_tiny_string_data_ptr(value_ref);
    view.len = bsts_tiny_string_len(value);
    return view;
  }
  return *BSTS_CONST_PTR(BSTS_Bytes, value);
}

// Whether the `width` bytes that start at `idx` are all among `len` bytes.
// Written so that nothing overflows for any idx.
static inline _Bool bsts_width_in_range(int64_t idx, size_t len, size_t width)
{
  return idx >= 0 && len >= width && (uint64_t)idx <= (uint64_t)(len - width);
}

// These loads require 4 or 8 readable bytes. Check the visible length
// with bsts_width_in_range before forming the pointer into a Bytes view.
// Shifting individual bytes works at any alignment on either byte order.
// Compilers can use one load with a byte swap when the orders differ.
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

// Storage for `len` bytes, or NULL when `len` is zero. A length the address
// space cannot hold, or a failed allocation, prints a message and aborts.
uint8_t *bsts_bytes_alloc_data(size_t len);
// A Bytes of the `len` bytes at `data`. At most BSTS_TINY_BYTES_MAX_LEN
// bytes are copied into an immediate. More are shared: `data` must stay
// valid, where the collector can see it or in static data, and must not be
// written again.
BValue bsts_bytes_wrap(const uint8_t *data, size_t len);
BValue bsts_bytes_empty(void);

BValue ___bsts_g_Bosatsu_l_Bytes_l_empty__Bytes(void);
BValue ___bsts_g_Bosatsu_l_Bytes_l_tabulate__Bytes(BValue n, BValue fn);
BValue ___bsts_g_Bosatsu_l_Bytes_l_int__List__to__Bytes(BValue ints);
BValue ___bsts_g_Bosatsu_l_Bytes_l_int__Array__to__Bytes(BValue ints);
BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__Int__List(BValue bytes);
BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__Int__Array(BValue bytes);
BValue ___bsts_g_Bosatsu_l_Bytes_l_cmp__Bytes(BValue left, BValue right);
BValue ___bsts_g_Bosatsu_l_Bytes_l_length__Bytes(BValue bytes);
BValue ___bsts_g_Bosatsu_l_Bytes_l_bytes__to__hex__String(BValue bytes);
BValue ___bsts_g_Bosatsu_l_Bytes_l_get__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn);
BValue ___bsts_g_Bosatsu_l_Bytes_l_get__or__Bytes(BValue bytes, BValue index, BValue default_fn);
// The 4 or 8 bytes that start at the index, read as one number with the
// first byte the least significant (le) or the most significant (be).
// (Bytes, Int64, Int64) -> Int64: 4 bytes give 0 through 0xFFFFFFFF. If
// they are not all in range the result is default_value, which a caller
// can tell from a read by passing a value outside that range.
BValue ___bsts_g_Bosatsu_l_Bytes_l_get__le32__or__Bytes(BValue bytes, BValue index, BValue default_value);
BValue ___bsts_g_Bosatsu_l_Bytes_l_get__be32__or__Bytes(BValue bytes, BValue index, BValue default_value);
// (Bytes, Int64, Int64 -> a, Int64 -> a) -> a: 8 bytes give the bits of an
// Int64, so no Int64 is left over to mean that they are not all in range.
// The result is map_fn of the number, or default_fn(index) on a miss.
BValue ___bsts_g_Bosatsu_l_Bytes_l_get__le64__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn);
BValue ___bsts_g_Bosatsu_l_Bytes_l_get__be64__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn);
BValue ___bsts_g_Bosatsu_l_Bytes_l_foldl__Bytes(BValue bytes, BValue init, BValue fn);
BValue ___bsts_g_Bosatsu_l_Bytes_l_foldr__Bytes(BValue bytes, BValue fn, BValue init);
BValue ___bsts_g_Bosatsu_l_Bytes_l_concat__all__Bytes(BValue chunks);
BValue ___bsts_g_Bosatsu_l_Bytes_l_slice__Bytes(BValue bytes, BValue start, BValue end);
BValue ___bsts_g_Bosatsu_l_Bytes_l_starts__with__Bytes(BValue bytes, BValue prefix);
BValue ___bsts_g_Bosatsu_l_Bytes_l_ends__with__Bytes(BValue bytes, BValue suffix);
BValue ___bsts_g_Bosatsu_l_Bytes_l_index__of__Bytes(BValue bytes, BValue needle, BValue start);
BValue ___bsts_g_Bosatsu_l_Bytes_l_string__to__utf8__Bytes(BValue str);
BValue ___bsts_g_Bosatsu_l_Bytes_l_utf8__Bytes__to__String(BValue bytes);
BValue ___bsts_g_Bosatsu_l_Bytes_l_utf8__Char__at(BValue bytes, BValue index);

#endif
