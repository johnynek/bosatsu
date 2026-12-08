#ifndef BOSATSU_UTF8_INTERNAL_H
#define BOSATSU_UTF8_INTERNAL_H

#include <stdint.h>

/*
A UTF-8 validator as a shift-based DFA, with the 32-bit table Orson Peters
found with an SMT solver: https://orlp.net/blog/utf8-dfa/

A state is a bit offset in 0..31. The table word for a byte holds, at the
offset of each live state, the 5-bit offset of the state that byte leads to,
so a step is `table[byte] >> state`. A step keeps the bits it shifts down, so
only the low 5 bits of a state value are the state, and the shift is by
`state & 31`. x86-64 and ARM64 shift by the low 5 bits of the amount, so the
mask costs no instruction there. The fields of different states overlap,
which is how 12 states fit in 32 bits.

12 offsets are live: ACCEPT, between code points and the start state; SYNC,
described below; and ten states inside a code point, which record how many of
its bytes a run has read and, after e0, ed, f0 or f4, the narrower range its
next byte must be in. The other 20 offsets are errors. Every error offset steps only to error offsets, so once a run reaches
an error it stays in one, and a run can check for errors once, at its end.

SYNC is ACCEPT, except that it steps to itself on a continuation byte. A run
started at SYNC on valid input skips the rest of the code point it starts in,
then follows the input as a run at ACCEPT would.

test.c checks that, from ACCEPT and from SYNC, this table makes exactly the
transitions of the UTF-8 automaton of Unicode Table 3-7, so the constants
need no other review.
*/

enum {
  BSTS_UTF8_DFA_ACCEPT = 2,
  BSTS_UTF8_DFA_SYNC = 16
};

// bit k is set when offset k is a live state
#define BSTS_UTF8_DFA_LIVE_STATES 0x4459a285u

// One word per class of bytes. Bytes in a class step every state the same way.
#define BSTS_UTF8_DFA_ASCII 0xcae2bb8au /* 00..7f */
#define BSTS_UTF8_DFA_CONT8 0xaef05f22u /* 80..8f */
#define BSTS_UTF8_DFA_CONT9 0xbff05f22u /* 90..9f */
#define BSTS_UTF8_DFA_CONTA 0xbf905f22u /* a0..bf */
#define BSTS_UTF8_DFA_NEVER 0xc6318cbbu /* c0, c1, f5..ff */
#define BSTS_UTF8_DFA_LEAD2 0xcb8dc637u /* c2..df */
#define BSTS_UTF8_DFA_LE0 0xc6565dd9u   /* e0 */
#define BSTS_UTF8_DFA_LEAD3 0xc8c7771du /* e1..ec, ee, ef */
#define BSTS_UTF8_DFA_LED 0xc63318ccu   /* ed */
#define BSTS_UTF8_DFA_LF0 0xcbbaeeebu   /* f0 */
#define BSTS_UTF8_DFA_LEAD4 0xc8c97725u /* f1..f3 */
#define BSTS_UTF8_DFA_LF4 0xc6546551u   /* f4 */

#define BSTS_UTF8_DFA_ROW(w) w, w, w, w, w, w, w, w, w, w, w, w, w, w, w, w

static const uint32_t bsts_utf8_dfa_table[256] = {
  // 00..7f
  BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_ASCII), BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_ASCII),
  BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_ASCII), BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_ASCII),
  BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_ASCII), BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_ASCII),
  BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_ASCII), BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_ASCII),
  // 80..bf
  BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_CONT8), BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_CONT9),
  BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_CONTA), BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_CONTA),
  // c0..cf
  BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2,
  BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2,
  BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2,
  BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2, BSTS_UTF8_DFA_LEAD2,
  // d0..df
  BSTS_UTF8_DFA_ROW(BSTS_UTF8_DFA_LEAD2),
  // e0..ef
  BSTS_UTF8_DFA_LE0, BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3,
  BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3,
  BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3,
  BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LED, BSTS_UTF8_DFA_LEAD3, BSTS_UTF8_DFA_LEAD3,
  // f0..ff
  BSTS_UTF8_DFA_LF0, BSTS_UTF8_DFA_LEAD4, BSTS_UTF8_DFA_LEAD4, BSTS_UTF8_DFA_LEAD4,
  BSTS_UTF8_DFA_LF4, BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER,
  BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER,
  BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER, BSTS_UTF8_DFA_NEVER,
};

#undef BSTS_UTF8_DFA_ROW

static inline uint32_t bsts_utf8_dfa_step(uint32_t state, unsigned char byte) {
  return bsts_utf8_dfa_table[byte] >> (state & 31);
}

static inline _Bool bsts_utf8_dfa_is_error(uint32_t state) {
  return ((BSTS_UTF8_DFA_LIVE_STATES >> (state & 31)) & 1u) == 0;
}

#endif
