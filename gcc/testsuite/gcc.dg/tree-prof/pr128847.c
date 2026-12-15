/* PR target/128847 */
/* { dg-options "-O2 -fdump-rtl-loop2_unroll" } */
/* { dg-skip-if "" { ! { i?86-*-* x86_64-*-* } } } */

/* -fprofile-use enables -funroll-loops.  The x86 small-loop unrolling
   restriction must not apply to that, just like it does not apply to an
   explicit -funroll-loops.  */

int a[512];

int
main (void)
{
  int i;

  a[0] = 1;
  for (i = 1; i < 128; i++)
    {
      a[i] = i * 3 + 1;
      a[i] ^= i;
      a[i] += a[i - 1];
      a[i] <<= 1;
    }
  return 0;
}

/* { dg-final-use-not-autofdo { scan-rtl-dump "Unrolled loop" "loop2_unroll" } } */
