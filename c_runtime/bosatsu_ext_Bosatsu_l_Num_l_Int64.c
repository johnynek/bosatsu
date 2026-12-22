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
