/* Because of an comparison issue in print_decu, this function used to print
   1 byte past the buf2 when printing 10^19, which made the compiler to crash
   when ASan is enabled or when built with -D_FORTIFY_SOURCE=2.  This test
   exposes this problem.  */

/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-evrp-details" } */

void sink (unsigned long long);

void
f (void)
{
  for (unsigned long long i = 0; i < 10000000000000000000ULL; i++)
    sink (i);
}

/* { dg-final { scan-tree-dump "bounded by 10000000000000000000\\s" "evrp" } } */
