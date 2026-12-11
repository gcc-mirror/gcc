/* PR tree-optimization/129430 */
/* { dg-do run { target bitint } } */
/* { dg-options "-O2 -std=c23" } */

/* Test that switch on a narrow _BitInt type with power-of-2 cases is not
   miscompiled by the exponential index transform in switch conversion.
   The transform calls IFN_FFS and must compute in a wide-enough type so
   that VRP does not wrap the range bound [0,32] into the narrow type and
   fold the switch index to 0.  */

#if __BITINT_MAXWIDTH__ >= 5
__attribute__((noipa)) int
f (_BitInt(5) v)
{
  switch (v)
    {
    case 2: return 8;
    case 4: return 7;
    case 8: return 6;
    }
  return 9;
}

int
main (void)
{
  if (f ((_BitInt(5)) 2) != 8) __builtin_abort ();
  if (f ((_BitInt(5)) 4) != 7) __builtin_abort ();
  if (f ((_BitInt(5)) 8) != 6) __builtin_abort ();
  if (f ((_BitInt(5)) 1) != 9) __builtin_abort ();
  return 0;
}
#else
int main (void) { return 0; }
#endif
