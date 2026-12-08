/* Straight-line increment pattern from the SVE slp_pred runtime tests.
   The number and type of elements determine which vector modes can hold
   the group.  */

#include <stdint.h>

void __attribute__ ((noipa))
f (ELEMENT_TYPE *x)
{
  x[0] += 1;
  x[1] += 2;
  x[2] += 1;
  x[3] += 2;
  x[4] += 1;
  x[5] += 2;
  x[6] += 1;
#if N > 7
  x[7] += 2;
  x[8] += 1;
  x[9] += 2;
  x[10] += 1;
  x[11] += 2;
  x[12] += 1;
  x[13] += 2;
  x[14] += 1;
#endif
#if N > 15
  x[15] += 2;
#endif
#if N > 16
  x[16] += 1;
#endif
#if N > 17
  x[17] += 2;
  x[18] += 1;
  x[19] += 2;
  x[20] += 1;
  x[21] += 2;
  x[22] += 1;
#endif
}
