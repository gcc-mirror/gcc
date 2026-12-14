/* PR tree-optimization/128131 */
/* { dg-do run } */
/* { dg-options "-O2 -Wno-stringop-overread" } */
/* { dg-additional-options "-DSKIP_STRNDUP" { target { ! strndup } } } */

#include "builtin-object-size-common.h"

char b[4] = "abcd";

void
test (void)
{
#ifndef SKIP_STRNDUP
  /* B has no terminating NUL, so strndup (b, 4) allocates 5 bytes.  */
  char *p = strndup (b, 4);
  if (__builtin_object_size (p, 0) != 5)
    FAIL ();
  free (p);

  /* The bound N + 1 must not wrap around to zero.  */
  p = strndup ("hello", __SIZE_MAX__);
  if (!p)
    FAIL ();
  if (__builtin_object_size (p, 0) != 6)
    FAIL ();
  free (p);
#endif
}

int
main (void)
{
  test ();
  DONE ();
}
