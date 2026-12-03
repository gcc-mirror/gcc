/* A pointer that has moved past the end of its object, or before its start,
   must not get bytes back from a later negative offset.  The two steps are
   kept apart by a second use of the intermediate pointer.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

#include "builtin-object-size-common.h"

#define KEEP(x) __asm__ volatile ("" : : "g" (x) : "memory")

static char pool[256];

__attribute__ ((noipa, alloc_size (1), returns_nonnull)) static char *
obj (size_t n)
{
  KEEP (n);
  return pool + 64;
}

__attribute__ ((noipa)) static size_t
step_back (size_t n, long off1, long k)
{
  char *p = obj (n);
  char *q = p + off1;
  KEEP (q);
  return __builtin_dynamic_object_size (q - k, 0);
}

__attribute__ ((noipa)) static size_t
step_back_phi (size_t n, long off1, long k, int c)
{
  char *p = obj (n);
  char *q = c ? p + off1 : p + 1;
  return __builtin_dynamic_object_size (q - k, 0);
}

int
main (void)
{
  /* Valid pointers.  */
  EXPECT (step_back (100, 50, 10), 60);
  EXPECT (step_back (100, 100, 10), 10);
  EXPECT (step_back_phi (100, 100, 10, 1), 10);
  /* Out of the object, then back by less than the distance out.  */
  EXPECT (step_back (100, 500, 100), 0);
  EXPECT (step_back (100, 104, 4), 0);
  EXPECT (step_back (100, -50, 100), 0);
  EXPECT (step_back_phi (100, 500, 100, 1), 0);
  EXPECT (step_back_phi (100, -50, 100, 1), 0);

  DONE ();
}
