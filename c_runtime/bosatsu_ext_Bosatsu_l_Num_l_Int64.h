#ifndef BOSATSU_EXT_BOSATSU_L_NUM_L_INT64_H
#define BOSATSU_EXT_BOSATSU_L_NUM_L_INT64_H

#include "bosatsu_runtime.h"

// The externals of Bosatsu/Num/Int64. An Int64 is its 64 bits, so most of
// these are one instruction: they are defined here so that generated code
// can inline them.

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_min__value__Int64(void) {
  return bsts_int64_from_int64(INT64_MIN);
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_max__value__Int64(void) {
  return bsts_int64_from_int64(INT64_MAX);
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_int__to__Int64(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_int__low__bits__to__Int64(BValue a) {
  return bsts_int64_from_bits(bsts_integer_to_low_uint64(a));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_int64__to__Int(BValue a) {
  return bsts_integer_from_int64(bsts_int64_to_int64(a));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_int64__to__Float64(BValue a) {
  return bsts_float64_from_double((double)bsts_int64_to_int64(a));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_add__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(bsts_int64_to_bits(a) + bsts_int64_to_bits(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_sub__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(bsts_int64_to_bits(a) - bsts_int64_to_bits(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_mul__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(bsts_int64_to_bits(a) * bsts_int64_to_bits(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_div__Int64(BValue a, BValue b) {
  int64_t lhs = bsts_int64_to_int64(a);
  int64_t rhs = bsts_int64_to_int64(b);
  if (rhs == 0) return bsts_int64_from_int64(0);
  if ((lhs == INT64_MIN) && (rhs == -1)) {
    return bsts_int64_from_int64(INT64_MIN);
  }

  int64_t quot = lhs / rhs;
  int64_t rem = lhs % rhs;
  if ((rem != 0) && ((lhs < 0) != (rhs < 0))) {
    quot -= 1;
  }
  return bsts_int64_from_int64(quot);
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_mod__Int64(BValue a, BValue b) {
  int64_t lhs = bsts_int64_to_int64(a);
  int64_t rhs = bsts_int64_to_int64(b);
  if (rhs == 0) return bsts_int64_from_int64(lhs);
  if ((lhs == INT64_MIN) && (rhs == -1)) {
    return bsts_int64_from_int64(0);
  }

  int64_t rem = lhs % rhs;
  if ((rem != 0) && ((lhs < 0) != (rhs < 0))) {
    rem += rhs;
  }
  return bsts_int64_from_int64(rem);
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_and__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(bsts_int64_to_bits(a) & bsts_int64_to_bits(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_or__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(bsts_int64_to_bits(a) | bsts_int64_to_bits(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_xor__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(bsts_int64_to_bits(a) ^ bsts_int64_to_bits(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_not__Int64(BValue a) {
  return bsts_int64_from_bits(~bsts_int64_to_bits(a));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(BValue a, BValue b);

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(BValue a, BValue b);

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(BValue a, BValue b);

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_popcount__Int64(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_eq__Int64(BValue a, BValue b) {
  return bsts_bool(bsts_int64_to_bits(a) == bsts_int64_to_bits(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_cmp__Int64(BValue a, BValue b) {
  int64_t lhs = bsts_int64_to_int64(a);
  int64_t rhs = bsts_int64_to_int64(b);
  // -1, 0, 1, but we map to 0, 1, 2 which are the adt tags for LT, EQ, GT
  return bsts_tag_value((ENUM_TAG)((lhs > rhs) - (lhs < rhs) + 1));
}

#endif
