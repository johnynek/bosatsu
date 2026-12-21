#ifndef BOSATSU_EXT_BOSATSU_L_NUM_L_FLOAT64_H
#define BOSATSU_EXT_BOSATSU_L_NUM_L_FLOAT64_H

#include "bosatsu_runtime.h"
#include <math.h>

// The externals of Bosatsu/Num/Float64. A Float64 is its 64 bits. The
// functions that compilers turn into an instruction or two are defined here
// so that generated code can inline them.

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_abs(BValue a) {
  return bsts_float64_from_double(fabs(bsts_float64_to_double(a)));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_acos(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_asin(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_atan(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_atan2(BValue a, BValue b);

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_ceil(BValue a) {
  return bsts_float64_from_double(ceil(bsts_float64_to_double(a)));
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_copy__sign(BValue a, BValue b) {
  return bsts_float64_from_double(copysign(bsts_float64_to_double(a), bsts_float64_to_double(b)));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_cos(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_cosh(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_exp(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_floor(BValue a) {
  return bsts_float64_from_double(floor(bsts_float64_to_double(a)));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_hypot(BValue a, BValue b);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_int__bits__to__Float64(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_is__infinite(BValue a) {
  return bsts_bool(isinf(bsts_float64_to_double(a)) != 0);
}

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_is__nan(BValue a) {
  return bsts_bool(isnan(bsts_float64_to_double(a)) != 0);
}

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_string__to__Float64(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_float64__bits__to__Int(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_float32__bits__to__Float64(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_float64__to__float32__bits(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_float64__to__Int(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_float64__to__String(BValue a);

// An Int that is not a small one is rounded by bsts_integer_to_double.
static inline BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_int__to__Float64(BValue a) {
  if (BSTS_LIKELY(bsts_integer_is_small(a))) {
    return bsts_float64_from_double((double)bsts_integer_small_value(a));
  }
  return bsts_float64_from_double(bsts_integer_to_double(a));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_log(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_log10(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_pow(BValue a, BValue b);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_sin(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_sinh(BValue a);

static inline BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_sqrt(BValue a) {
  return bsts_float64_from_double(sqrt(bsts_float64_to_double(a)));
}

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_tan(BValue a);

BValue ___bsts_g_Bosatsu_l_Num_l_Float64_l_tanh(BValue a);

#endif
