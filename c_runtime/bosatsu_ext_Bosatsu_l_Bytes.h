#ifndef BOSATSU_EXT_BOSATSU_L_BYTES_H
#define BOSATSU_EXT_BOSATSU_L_BYTES_H

#include "bosatsu_runtime.h"

BValue bsts_glob_Bosatsu_l_Bytes_l_empty__Bytes(void);
BValue bsts_glob_Bosatsu_l_Bytes_l_tabulate__Bytes(BValue n, BValue fn);
BValue bsts_glob_Bosatsu_l_Bytes_l_int__List__to__Bytes(BValue ints);
BValue bsts_glob_Bosatsu_l_Bytes_l_int__Array__to__Bytes(BValue ints);
BValue bsts_glob_Bosatsu_l_Bytes_l_bytes__to__Int__List(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_bytes__to__Int__Array(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_cmp__Bytes(BValue left, BValue right);
BValue bsts_glob_Bosatsu_l_Bytes_l_length__Bytes(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_bytes__to__hex__String(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_get__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn);
BValue bsts_glob_Bosatsu_l_Bytes_l_get__or__Bytes(BValue bytes, BValue index, BValue default_fn);
// The 4 or 8 bytes that start at the index, read as one number with the
// first byte the least significant (le) or the most significant (be).
// (Bytes, Int64, Int64) -> Int64: 4 bytes give 0 through 0xFFFFFFFF. If
// they are not all in range the result is default_value, which a caller
// can tell from a read by passing a value outside that range.
BValue bsts_glob_Bosatsu_l_Bytes_l_get__le32__or__Bytes(BValue bytes, BValue index, BValue default_value);
BValue bsts_glob_Bosatsu_l_Bytes_l_get__be32__or__Bytes(BValue bytes, BValue index, BValue default_value);
// (Bytes, Int64, Int64 -> a, Int64 -> a) -> a: 8 bytes give the bits of an
// Int64, so no Int64 is left over to mean that they are not all in range.
// The result is map_fn of the number, or default_fn(index) on a miss.
BValue bsts_glob_Bosatsu_l_Bytes_l_get__le64__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn);
BValue bsts_glob_Bosatsu_l_Bytes_l_get__be64__map__Bytes(BValue bytes, BValue index, BValue default_fn, BValue map_fn);
BValue bsts_glob_Bosatsu_l_Bytes_l_foldl__Bytes(BValue bytes, BValue init, BValue fn);
BValue bsts_glob_Bosatsu_l_Bytes_l_foldr__Bytes(BValue bytes, BValue fn, BValue init);
BValue bsts_glob_Bosatsu_l_Bytes_l_concat__all__Bytes(BValue chunks);
BValue bsts_glob_Bosatsu_l_Bytes_l_slice__Bytes(BValue bytes, BValue start, BValue end);
BValue bsts_glob_Bosatsu_l_Bytes_l_starts__with__Bytes(BValue bytes, BValue prefix);
BValue bsts_glob_Bosatsu_l_Bytes_l_ends__with__Bytes(BValue bytes, BValue suffix);
BValue bsts_glob_Bosatsu_l_Bytes_l_index__of__Bytes(BValue bytes, BValue needle, BValue start);
BValue bsts_glob_Bosatsu_l_Bytes_l_string__to__utf8__Bytes(BValue str);
BValue bsts_glob_Bosatsu_l_Bytes_l_utf8__Bytes__to__String(BValue bytes);
BValue bsts_glob_Bosatsu_l_Bytes_l_utf8__Char__at(BValue bytes, BValue index);

#endif
