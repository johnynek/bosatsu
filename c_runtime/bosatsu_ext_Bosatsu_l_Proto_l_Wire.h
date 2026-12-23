#ifndef BOSATSU_EXT_BOSATSU_L_PROTO_L_WIRE_H
#define BOSATSU_EXT_BOSATSU_L_PROTO_L_WIRE_H

#include "bosatsu_runtime.h"
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>

// Only the failure path is external. Wire checks its format limit before
// allocating the output and passes the same limit used by the decoder.
static inline BValue bsts_glob_Bosatsu_l_Proto_l_Wire_l_oversized__payload(BValue size, BValue limit) {
  fprintf(stderr, "field_length_delimited: length %" PRId64 " exceeds supported max (%" PRId64 ")\n",
          bsts_int64_to_int64(size), bsts_int64_to_int64(limit));
  abort();
}

#endif
