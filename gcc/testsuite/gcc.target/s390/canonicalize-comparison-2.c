/* { dg-do run } */
/* { dg-require-effective-target s390_vx } */
/* { dg-options "-O2 -march=z13" } */

/* The result of vtm is a condition code in 0..3.  An unsigned comparison
   <= 2 must be true for CC0, CC1, and CC2 but not for CC3.  */

typedef unsigned char v16qi __attribute__ ((vector_size (16)));

int called;

void __attribute__ ((noipa))
foo (void)
{
  called = 1;
}

void __attribute__ ((noipa))
leu2 (v16qi a, v16qi b)
{
  if ((unsigned) __builtin_s390_vtm (a, b) <= 2)
    foo ();
}

int
main (void)
{
  v16qi zero = { 0 };
  v16qi ones = ~zero;
  v16qi mixed = { 0xff };

  /* CC0.  */
  leu2 (zero, ones);
  if (!called)
    __builtin_abort ();

  /* CC1.  */
  called = 0;
  leu2 (mixed, ones);
  if (!called)
    __builtin_abort ();

  /* CC3.  */
  called = 0;
  leu2 (ones, ones);
  if (called)
    __builtin_abort ();

  return 0;
}
