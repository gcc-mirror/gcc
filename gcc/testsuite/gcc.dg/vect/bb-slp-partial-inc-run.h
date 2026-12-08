/* Run the increment kernel and compare its result and the two adjacent
   elements against a scalar reference.  */

#include "bb-slp-partial-inc.h"
#include "tree-vect.h"

int __attribute__ ((optimize ("O1", "no-tree-vectorize")))
main (void)
{
  ELEMENT_TYPE a[N + 2];
  ELEMENT_TYPE b[N + 2];

  check_vect ();

  for (unsigned int i = 0; i < N + 2; ++i)
    {
      a[i] = i * 2 + i % 5;
      b[i] = a[i];
      asm volatile ("" ::: "memory");
    }

  f (a + 1);

  for (unsigned int i = 0; i < N; ++i)
    b[i + 1] += 1 + i % 2;

  /* Check the two untouched elements as well as the updated group.  */
  for (unsigned int i = 0; i < N + 2; ++i)
    {
      if (a[i] != b[i])
	__builtin_abort ();
      asm volatile ("" ::: "memory");
    }

  return 0;
}
