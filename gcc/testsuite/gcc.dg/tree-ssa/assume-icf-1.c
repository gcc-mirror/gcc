/* PR ipa/109112 */
/* ICF merges assume bodies whose parameter types differ but are
   compatible; the assumptions must still be used.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-icf-optimized -fdump-tree-optimized" } */

static inline int hl (long x) { return x >= 3 && x <= 5; }
static inline int hll (long long x) { return x >= 3 && x <= 5; }
static inline int hi (int x) { return x >= 3 && x <= 5; }

long
f1 (long x)
{
  __attribute__((assume (hl (x))));
  return x > 10 ? 1 : x == 3 ? 2 : 3;
}

long long
f2 (long long x)
{
  __attribute__((assume (hll (x))));
  return x > 10 ? 1 : x == 3 ? 2 : 3;
}

int
f3 (int x)
{
  __attribute__((assume (hi (x))));
  return x > 10 ? 1 : x == 3 ? 2 : 3;
}

/* { dg-final { scan-tree-dump-not {[<>]=? 10\)} "optimized" } } */
/* { dg-final { scan-ipa-dump "Unified; Function body was removed" "icf" { target { ! int16 } } } } */
