#include "native_api.h"

BValue mixed_native_v2(BValue value) {
  (void)value;
  return bsts_integer_from_int(22);
}
