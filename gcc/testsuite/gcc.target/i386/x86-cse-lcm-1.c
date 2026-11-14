/* PR target/128483 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -march=x86-64-v4 -fdump-rtl-x86_cse" } */

/* Partial redundancy: the broadcast runs in the then-arm and again
   after the join.  LCM should insert on the edge that skips the then
   arm rather than placing at the nearest common dominator.  */

typedef long long v8di __attribute__ ((vector_size (64)));

void
foo (v8di *a, int c)
{
  if (c)
    a[0] += (v8di) {} + 7;
  a[1] += (v8di) {} + 7;
}

/* { dg-final { scan-rtl-dump "LCM insert: broadcast on edge" "x86_cse" } } */
