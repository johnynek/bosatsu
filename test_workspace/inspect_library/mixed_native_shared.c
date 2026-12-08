#include "native_api.h"

BValue mixed_native_shared(BValue value) {
  (void)value;
  return bsts_integer_from_int(10);
}
