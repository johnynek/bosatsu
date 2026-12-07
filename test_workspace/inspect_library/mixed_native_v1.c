#include "native_api.h"

BValue mixed_native_v1(BValue value) {
  (void)value;
  return bsts_integer_from_int(11);
}
