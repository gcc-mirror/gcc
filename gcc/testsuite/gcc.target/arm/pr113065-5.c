/* PR target/113065: a switch on poly128_t compares the index range by
   parts.  */
/* { dg-do compile } */
/* { dg-require-effective-target arm_neon_ok } */
/* { dg-options "-O2" } */
/* { dg-add-options arm_neon } */

#include <arm_neon.h>

poly128_t a;
int r;

void
f (void)
{
  switch (a)
    {
    case 1: r = 4; break;
    case 2: r = 9; break;
    case 3: r = 1; break;
    case 4: r = 7; break;
    default: r = 0;
    }
}
