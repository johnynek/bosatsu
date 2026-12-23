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

// An Int64 and a Float64 are both the raw 64 bits of a BValue, so these
// two only change how the word is read.
static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_int64__bits__to__Float64(BValue a) {
  return bsts_float64_from_bits(bsts_int64_to_bits(a));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_float64__bits__to__Int64(BValue a) {
  return bsts_int64_from_bits(bsts_float64_to_bits(a));
}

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

// All ones for a negative value and zero otherwise.
static inline uint64_t bsts_int64_sign_fill_bits(uint64_t bits) {
  return UINT64_C(0) - (bits >> 63);
}

// Arithmetic right shift for 0 <= shift <= 63. Shifting a negative signed
// value right is implementation-defined in C, so fill the sign bits by hand.
// The fill is shifted in two steps because a shift by 64 is undefined.
static inline uint64_t bsts_int64_arithmetic_shift_right_bits(uint64_t bits, unsigned shift) {
  return (bits >> shift) | ((bsts_int64_sign_fill_bits(bits) << (63U - shift)) << 1);
}

// The three shifts share one contract. The count is an Int64. A count of 64
// or more shifts out every bit, and a negative count shifts the other way.
// Each compares with -64 before negating, so INT64_MIN needs no special
// case, and narrows the count only once it is known to be below 64.
static inline uint64_t bsts_int64_shift_left_bits(uint64_t bits, int64_t count) {
  if (count >= 0) return (count >= 64) ? UINT64_C(0) : (bits << (unsigned)count);
  if (count <= -64) return bsts_int64_sign_fill_bits(bits);
  return bsts_int64_arithmetic_shift_right_bits(bits, (unsigned)(-count));
}

static inline uint64_t bsts_int64_shift_right_bits(uint64_t bits, int64_t count) {
  if (count >= 0) {
    return (count >= 64)
        ? bsts_int64_sign_fill_bits(bits)
        : bsts_int64_arithmetic_shift_right_bits(bits, (unsigned)count);
  }
  return (count <= -64) ? UINT64_C(0) : (bits << (unsigned)(-count));
}

static inline uint64_t bsts_int64_shift_right_unsigned_bits(uint64_t bits, int64_t count) {
  if (count >= 0) return (count >= 64) ? UINT64_C(0) : (bits >> (unsigned)count);
  return (count <= -64) ? UINT64_C(0) : (bits << (unsigned)(-count));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(
      bsts_int64_shift_left_bits(bsts_int64_to_bits(a), bsts_int64_to_int64(b)));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(
      bsts_int64_shift_right_bits(bsts_int64_to_bits(a), bsts_int64_to_int64(b)));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(BValue a, BValue b) {
  return bsts_int64_from_bits(
      bsts_int64_shift_right_unsigned_bits(bsts_int64_to_bits(a), bsts_int64_to_int64(b)));
}

static inline uint32_t bsts_int64_popcount_bits(uint64_t bits) {
#if defined(__clang__) || defined(__GNUC__)
  return (uint32_t)__builtin_popcountll(bits);
#else
  uint32_t total = 0U;
  while (bits != 0U) {
    bits &= (bits - UINT64_C(1));
    total += 1U;
  }
  return total;
#endif
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_popcount__Int64(BValue a) {
  return bsts_int64_from_int64((int64_t)bsts_int64_popcount_bits(bsts_int64_to_bits(a)));
}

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
