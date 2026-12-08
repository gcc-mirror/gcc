/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1" } */

/* Test that BB SLP updates a full sixteen-byte group correctly and
   preserves the adjacent bytes.  */
#define ELEMENT_TYPE uint8_t
#define N 16
#include "bb-slp-partial-inc-run.h"
