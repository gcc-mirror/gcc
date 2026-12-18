/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcv -mabi=lp64d -mno-autovec-segment -fdump-tree-vect-details" } */

/* PR tree-optimization/129130: Verify that when get_load_store_type clears
   overrun_p via half-vector shortening on fixed-length RVV modes, it disables
   partial vectors so no unpeeled .MASK_LEN_LOAD reads past the array end,
   while still vectorizing the unmasked loop.  */

typedef unsigned int uint32_t;

struct S
{
  uint32_t a[72];
};

uint32_t
f (struct S *q, uint32_t lo, uint32_t hi)
{
  uint32_t s = 0;
  for (uint32_t i = lo; i < hi; i++)
    {
      uint32_t x = q->a[i * 3] ^ 0xff;
      uint32_t y = q->a[i * 3 + 1];
      uint32_t z = q->a[i * 3 + 2] ^ 0xff;
      s += (x * 3 + y * 5 + z * 7) ^ (x >> 3);
    }
  return s;
}

/* { dg-final { scan-tree-dump "can't operate on partial vectors because only unmasked loads handle access shortening required because of gaps at the end of the access" "vect" } } */
/* { dg-final { scan-tree-dump-not "add new stmt: \[^\n\]* = \\.MASK_LEN_LOAD \\(" "vect" } } */
/* { dg-final { scan-tree-dump "vectorized 1 loops in function" "vect" } } */
