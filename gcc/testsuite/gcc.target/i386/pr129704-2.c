/* PR target/129704 */
/* { dg-do run { target bmi } } */
/* { dg-options "-O2 -mno-stv -mbmi" } */

#include "bmi-check.h"

#ifdef __x86_64__
typedef unsigned __int128 W;
#else
typedef unsigned long long W;
#endif

#define HI ((~(W) 0 / 3 * 2) << (sizeof (W) * 4))

/* The low half of the result is the offset of a[2], and the high
   halves of a[1] and a[2] differ.  */
W a[4] = { 0, 2 * sizeof (W), -1, -1 };
W b = HI | sizeof (W);

#define MEM (*(W *) ((char *) a + (unsigned long) b))

__attribute__((noipa)) W f_andn (void) { return ~b & MEM; }

static void
bmi_test (void)
{
  W m = a[1];

  if (f_andn () != (~b & m))
    abort ();
}
