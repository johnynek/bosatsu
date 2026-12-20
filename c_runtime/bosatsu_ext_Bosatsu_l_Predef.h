#ifndef BOSATSU_EXT_BOSATSU_L_PREDEF_H
#define BOSATSU_EXT_BOSATSU_L_PREDEF_H

#include "bosatsu_runtime.h"

// The externals of Bosatsu/Predef. The ones that are a few instructions, or
// only forward to the runtime, are defined here so that generated code can
// inline them: arithmetic and comparison are most of what a loop does.

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_add(BValue a, BValue b) {
  return bsts_integer_add(a, b);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_addf(BValue a, BValue b) {
  return bsts_float64_from_double(bsts_float64_to_double(a) + bsts_float64_to_double(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_and__Int(BValue a, BValue b) {
  return bsts_integer_and(a, b);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_char__to__String(BValue a) {
  // Char and tiny String share the same runtime representation.
  return a;
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_char__to__Int(BValue a) {
  int codepoint = bsts_char_code_point_from_value(a);
  return bsts_integer_from_int(codepoint);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_cmp__Char(BValue a, BValue b) {
  int left = bsts_char_code_point_from_value(a);
  int right = bsts_char_code_point_from_value(b);
  int result = (left < right) ? -1 : ((left > right) ? 1 : 0);
  return bsts_comparison_from_int(result);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_eq__Char(BValue a, BValue b) {
  // each code point has exactly one Char value
  return bsts_bool(a == b);
}

BValue ___bsts_g_Bosatsu_l_Predef_l_char__List__to__String(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_cmp__Int(BValue a, BValue b) {
  int result = bsts_integer_cmp(a, b);
  // -1, 0, 1, but we map to 0, 1, 2 which are the adt tags for LT, EQ, GT
  return bsts_comparison_from_int(result);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_cmp__Float64(BValue a, BValue b) {
  int result = bsts_float64_cmp_total(a, b);
  return bsts_comparison_from_int(result);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_eq__Float64(BValue a, BValue b) {
  return bsts_bool(bsts_float64_equals(a, b));
}

BValue ___bsts_g_Bosatsu_l_Predef_l_concat__String(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_div(BValue a, BValue b) {
  return bsts_integer_div(a, b);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_div__mod(BValue a, BValue b) {
  return bsts_integer_div_mod(a, b);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_divf(BValue a, BValue b) {
  return bsts_float64_from_double(bsts_float64_to_double(a) / bsts_float64_to_double(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_eq__Int(BValue a, BValue b) {
  return bsts_bool(bsts_integer_equals(a, b));
}

BValue ___bsts_g_Bosatsu_l_Predef_l_gcd__Int(BValue a, BValue b);

BValue ___bsts_g_Bosatsu_l_Predef_l_int__to__Char(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_int__to__String(BValue a) {
  return bsts_integer_to_string(a);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_mod__Int(BValue a, BValue b) {
  return bsts_integer_mod(a, b);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_not__Int(BValue a) {
  return bsts_integer_not(a);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_popcount__Int(BValue a) {
  return bsts_integer_popcount(a);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_or__Int(BValue a, BValue b) {
  return bsts_integer_or(a, b);
}

BValue ___bsts_g_Bosatsu_l_Predef_l_partition__String(BValue a, BValue b);

BValue ___bsts_g_Bosatsu_l_Predef_l_rpartition__String(BValue a, BValue b);

BValue ___bsts_g_Bosatsu_l_Predef_l_uncons__String(BValue a);

BValue ___bsts_g_Bosatsu_l_Predef_l_tail__or__empty__String(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_shift__left__Int(BValue a, BValue b) {
  return bsts_integer_shift_left(a, b);
}

BValue ___bsts_g_Bosatsu_l_Predef_l_shift__right__Int(BValue a, BValue b);

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_cmp__String(BValue a, BValue b) {
  int result = bsts_string_cmp(a, b);
  // -1, 0, 1, but we map to 0, 1, 2 which are the adt tags for LT, EQ, GT
  return bsts_comparison_from_int(result);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_string__to__Int(BValue a) {
  return bsts_string_to_integer(a);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_sub(BValue a, BValue b) {
  return bsts_integer_sub(a, b);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_subf(BValue a, BValue b) {
  return bsts_float64_from_double(bsts_float64_to_double(a) - bsts_float64_to_double(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_mul(BValue a, BValue b) {
  return bsts_integer_times(a, b);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_times(BValue a, BValue b) {
  // compatibility alias for previously exported predef name
  return ___bsts_g_Bosatsu_l_Predef_l_mul(a, b);
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_mulf(BValue a, BValue b) {
  return bsts_float64_from_double(bsts_float64_to_double(a) * bsts_float64_to_double(b));
}

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_timesf(BValue a, BValue b) {
  // compatibility alias for previously exported predef name
  return ___bsts_g_Bosatsu_l_Predef_l_mulf(a, b);
}

BValue ___bsts_g_Bosatsu_l_Predef_l_trace(BValue a, BValue b);

static inline BValue ___bsts_g_Bosatsu_l_Predef_l_xor__Int(BValue a, BValue b) {
  return bsts_integer_xor(a, b);
}

#endif
