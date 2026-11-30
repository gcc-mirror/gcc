/* { dg-do run } */
/* { dg-additional-options -std=c++23 } */
/* Unit-test the alloc cache DS.  */
#include <assert.h>
#include <stdint.h>

#include "alloc_cache.h"

int
main ()
{
  alloc_cache<void> cache;

  /* Empty cache.  Should return NULL.  */
  assert (cache.try_find (16) == NULL);
  assert (cache.try_find (0) == NULL);

  /* Populating it a bit.  */
  {
    for (int i = 0; i < 5; i++)
      {
	uintptr_t x = 1 << i;
	auto n = cache.add_taken_node ((void *) x, x);
	assert (n);
	assert (n->allocation == (void *)x);
	n->release ();
      }
  }

  /* Taking five things, each of size 1, should return the whole cache.  */
  {
    alloc_cache<void>::node *n[5];
    uint32_t gotten_nodes = 0;
    for (int i = 0; i < 5; i++)
      {
	auto node = n[i] = cache.try_find (1);
	uintptr_t x = (uintptr_t) node->allocation;
	gotten_nodes |= x;
	assert (x == 1
		|| x == 2
		|| x == 4
		|| x == 8
		|| x == 16);
      }
    assert (gotten_nodes == 0b11111);

    /* ... and the cache should remain empty.  */
    assert (cache.try_find (0) == NULL);

    for (int i = 0; i < 5; i++)
      n[i]->release ();
  }

  /* Taking 16 twice should fail the second time.  */
  {
    auto n = cache.try_find (16);
    assert (n != NULL && ((uintptr_t) n->allocation) == 16);
    assert (cache.try_find (16) == NULL);
    n->release ();
  }
}
