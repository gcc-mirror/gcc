/* Verify that folding sprintf calls whose return value is used does not
   create a POINTER_DIFF_EXPR with mismatched precisions when ptrdiff_t is
   narrower than a pointer (-mshort makes int 16-bit on m68k-linux).
   { dg-do compile }
   { dg-options "-O2 -mshort" } */

int f (char *d, int x)
{
  return __builtin_sprintf (d, "a%db", x);
}

int g (char *d, unsigned x)
{
  return __builtin_sprintf (d, "%ub", x);
}
