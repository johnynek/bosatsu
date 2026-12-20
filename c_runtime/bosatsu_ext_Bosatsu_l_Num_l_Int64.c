#include "bosatsu_ext_Bosatsu_l_Num_l_Int64.h"
#include <limits.h>
#include <math.h>

static BValue bsts_none(void) {
  return bsts_option_none();
}

static BValue bsts_some(BValue value) {
  return bsts_option_some(value);
}

static BValue bsts_i64_min_bound_cons(void) {
  return bsts_integer_from_int64(INT64_MIN);
}

static BValue bsts_i64_max_bound_cons(void) {
  return bsts_integer_from_int64(INT64_MAX);
}

static _Atomic BValue bsts_i64_min_bound_value = BSTS_TOP_LEVEL_UNINIT;
static _Atomic BValue bsts_i64_max_bound_value = BSTS_TOP_LEVEL_UNINIT;

static BValue bsts_i64_min_bound(void) {
  return bsts_read_or_build(&bsts_i64_min_bound_value, bsts_i64_min_bound_cons);
}

static BValue bsts_i64_max_bound(void) {
  return bsts_read_or_build(&bsts_i64_max_bound_value, bsts_i64_max_bound_cons);
}

static uint64_t bsts_int64_arithmetic_shift_right_bits(uint64_t bits, uint32_t shift) {
  if (shift == 0U) return bits;
  if (shift >= 64U) {
    return (bits & UINT64_C(0x8000000000000000)) ? UINT64_MAX : UINT64_C(0);
  }

  uint64_t logical = bits >> shift;
  if ((bits & UINT64_C(0x8000000000000000)) == 0U) {
    return logical;
  }

  uint64_t fill = UINT64_MAX << (64U - shift);
  return logical | fill;
}

static uint64_t bsts_int64_logical_shift_right_bits(uint64_t bits, uint32_t shift) {
  if (shift == 0U) return bits;
  if (shift >= 64U) return UINT64_C(0);
  return bits >> shift;
}

static uint32_t bsts_int64_popcount_bits(uint64_t bits) {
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

static BValue bsts_int64_sign_fill(uint64_t bits) {
  return bsts_int64_from_bits(
      (bits & UINT64_C(0x8000000000000000)) ? UINT64_MAX : UINT64_C(0));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_int__to__Int64(BValue a) {
  if (bsts_integer_cmp(a, bsts_i64_min_bound()) < 0) return bsts_none();
  if (bsts_integer_cmp(a, bsts_i64_max_bound()) > 0) return bsts_none();
  return bsts_some(bsts_int64_from_bits(bsts_integer_to_low_uint64(a)));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_float64__to__Int64(BValue a) {
  double value = bsts_float64_to_double(a);
  if (isnan(value) || isinf(value)) {
    return bsts_none();
  }

  double rounded = bsts_round_ties_even(value);
  if (!((rounded >= -0x1p63) && (rounded < 0x1p63))) {
    return bsts_none();
  }

  return bsts_some(bsts_int64_from_int64((int64_t)rounded));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__left__Int64(BValue a, BValue b) {
  if (bsts_integer_is_small(b)) {
    int64_t shift = bsts_integer_small_value(b);
    if (shift == 0) return a;

    uint64_t bits = bsts_int64_to_bits(a);
    if (shift > 0) {
      if (shift >= 64) return bsts_int64_from_int64(0);
      return bsts_int64_from_bits(bits << (uint32_t)shift);
    }

    // Range-check before narrowing: small counts reach -2^61, so the 32-bit
    // cast alone would wrap a huge count into an ordinary one.
    if (shift <= -64) return bsts_int64_sign_fill(bits);
    uint32_t shift_count = (uint32_t)(-shift);
    return bsts_int64_from_bits(
        bsts_int64_arithmetic_shift_right_bits(bits, shift_count));
  }

  int shift_vs_zero = bsts_integer_cmp_zero(b);
  if (shift_vs_zero == 0) return a;

  // Canonical integers use the small encoding for every value in [-2^61, 2^61 - 1].
  // If a shift count isn't small, its magnitude is already > 63 and the Int64
  // shift saturates immediately.
  if (shift_vs_zero > 0) return bsts_int64_from_int64(0);
  return bsts_int64_sign_fill(bsts_int64_to_bits(a));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__right__Int64(BValue a, BValue b) {
  if (bsts_integer_is_small(b)) {
    int64_t shift = bsts_integer_small_value(b);
    if (shift == 0) return a;

    uint64_t bits = bsts_int64_to_bits(a);
    if (shift > 0) {
      if (shift >= 64) return bsts_int64_sign_fill(bits);
      return bsts_int64_from_bits(
          bsts_int64_arithmetic_shift_right_bits(bits, (uint32_t)shift));
    }

    // Range-check before narrowing: small counts reach -2^61, so the 32-bit
    // cast alone would wrap a huge count into an ordinary one.
    if (shift <= -64) return bsts_int64_from_int64(0);
    uint32_t shift_count = (uint32_t)(-shift);
    return bsts_int64_from_bits(bits << shift_count);
  }

  int shift_vs_zero = bsts_integer_cmp_zero(b);
  if (shift_vs_zero == 0) return a;
  if (shift_vs_zero > 0) {
    return bsts_int64_sign_fill(bsts_int64_to_bits(a));
  }
  return bsts_int64_from_int64(0);
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_shift__right__unsigned__Int64(BValue a, BValue b) {
  if (bsts_integer_is_small(b)) {
    int64_t shift = bsts_integer_small_value(b);
    if (shift == 0) return a;

    uint64_t bits = bsts_int64_to_bits(a);
    if (shift > 0) {
      if (shift >= 64) return bsts_int64_from_int64(0);
      return bsts_int64_from_bits(
          bsts_int64_logical_shift_right_bits(bits, (uint32_t)shift));
    }

    // Range-check before narrowing: small counts reach -2^61, so the 32-bit
    // cast alone would wrap a huge count into an ordinary one.
    if (shift <= -64) return bsts_int64_from_int64(0);
    uint32_t shift_count = (uint32_t)(-shift);
    return bsts_int64_from_bits(bits << shift_count);
  }

  if (bsts_integer_cmp_zero(b) == 0) return a;
  return bsts_int64_from_int64(0);
}

BValue ___bsts_g_Bosatsu_l_Num_l_Int64_l_popcount__Int64(BValue a) {
  return bsts_integer_from_int((int)bsts_int64_popcount_bits(bsts_int64_to_bits(a)));
}

