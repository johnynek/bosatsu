#ifndef BOSATSU_EXT_BOSATSU_L_BYTES_H
#define BOSATSU_EXT_BOSATSU_L_BYTES_H

#include "bosatsu_runtime.h"

#include <stddef.h>
#include <stdint.h>

// The layout of a Bytes value: `len` bytes starting at `data`. It is the
// layout of an Array with one-byte items (BSTS_Array in
// bosatsu_ext_Bosatsu_l_Array.h), and what is said there holds here: the
// layout is part of the runtime's interface, the bytes are never written
// once Bosatsu code can see the value, data may be NULL when len is zero,
// and a slice points into the storage of the value it came from. A Bytes
// made from a String points into that String's storage.
typedef struct
{
  const uint8_t *data;
  size_t len;
} BSTS_Bytes;

_Static_assert(sizeof(BSTS_Bytes) == 2 * sizeof(BValue), "a Bytes header must stay two words");

BSTS_Bytes *bsts_bytes_unbox(BValue bytes);
// Storage for `len` bytes, or NULL when `len` is zero. A length the address
// space cannot hold, or a failed allocation, prints a message and aborts.
uint8_t *bsts_bytes_alloc_data(size_t len);
// A Bytes of the `len` bytes at `data`, which must not be written again.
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
