/* Verify that --param=sprintf-fold-ltoa=0 prevents folding sprintf calls
   with %d and %u directives with unknown arguments into calls to __gcc_ltoa
   and __gcc_ultoa, while directives with known arguments are still folded.
   { dg-do compile }
   { dg-options "-O2 -Wno-format -fno-printf-return-value --param=sprintf-fold-ltoa=0 -fdump-tree-optimized" } */

#define sprintf(...) __builtin_sprintf (__VA_ARGS__)

void f_d (char *d, int i)
{
  sprintf (d, "%d", i);
}

void f_u (char *d, unsigned u)
{
  sprintf (d, "a%u", u);
}

void f_known (char *d)
{
  sprintf (d, "%d", 123);
}

/* { dg-final { scan-tree-dump-times "sprintf \\(" 2 "optimized" } } */
/* { dg-final { scan-tree-dump-not "__gcc_u?ltoa" "optimized" } } */
/* { dg-final { scan-assembler-not "__gcc_u?ltoa" } } */
