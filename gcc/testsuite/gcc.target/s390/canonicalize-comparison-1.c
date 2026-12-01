/* { dg-do run } */
/* { dg-require-effective-target s390_vx } */
/* { dg-options "-O2 -march=z13" } */

/* The result of vtm is a condition code in 0..3.  Comparing it
   against a constant outside of this range must not reinterpret the
   constant as a condition code mask.  */

typedef unsigned char v16qi __attribute__ ((vector_size (16)));

/* Produced wrong code.  */
void __attribute__ ((noipa))
eq5 (v16qi a, v16qi b)
{
  if (__builtin_s390_vtm (a, b) == 5)
    __builtin_abort ();
}

/* Used to ICE.  */
void __attribute__ ((noipa))
eq15 (v16qi a, v16qi b)
{
  if (__builtin_s390_vtm (a, b) == 15)
    __builtin_abort ();
}

int
main (void)
{
  v16qi zero = { 0 };
  v16qi ones = ~zero;
  eq5 (ones, ones);
  eq15 (ones, ones);
  return 0;
}
