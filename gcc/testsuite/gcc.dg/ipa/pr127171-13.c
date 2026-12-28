/* { dg-do compile } */
/* { dg-options "-O2 -fno-early-inlining -fno-partial-inlining -fdump-ipa-cp -fdump-ipa-fnsummary" } */

/* Verify that unmodified-argument-returning calls (__builtin_assume_aligned,
   __builtin_memcpy, __builtin_expect) are unwrapped cleanly in jump functions
   and function summaries while preserving agg_preserved accuracy.  */

struct S
{
  int x;
  int y;
};

__attribute__ ((noinline)) int
callee_ptr (struct S *p)
{
  return p->x + p->y;
}

__attribute__ ((noinline)) int
callee_int (int n)
{
  return n + 1;
}

int
pass_assume_aligned (struct S *p)
{
  struct S *q = (struct S *) __builtin_assume_aligned (p, 16);
  return callee_ptr (q) + q->x;
}

int
pass_memcpy (struct S *p, struct S *src, __SIZE_TYPE__ n)
{
  struct S *q = (struct S *) __builtin_memcpy (p, src, n);
  return callee_ptr (q);
}

int
pass_expect (int n)
{
  return callee_int (__builtin_expect (n, 1));
}

int
load_field_assume_aligned (struct S *p)
{
  struct S *q = (struct S *) __builtin_assume_aligned (p, 16);
  if (q->x == 42)
    return 100;
  return 0;
}

/* { dg-final { scan-ipa-dump "callsite\[ \]+pass_assume_aligned/\[^\n\]*-> callee_ptr/\[^\n\]*\n\[ \]*param 0: PASS THROUGH: 0, op nop_expr, agg_preserved" "cp" } } */
/* { dg-final { scan-ipa-dump "callsite\[ \]+pass_memcpy/\[^\n\]*-> callee_ptr/\[^\n\]*\n\[ \]*param 0: PASS THROUGH: 0, op nop_expr\n" "cp" } } */
/* { dg-final { scan-ipa-dump "callsite\[ \]+pass_expect/\[^\n\]*-> callee_int/\[^\n\]*\n\[ \]*param 0: PASS THROUGH: 0, op nop_expr" "cp" } } */
/* { dg-final { scan-ipa-dump "nonconst if:\\(op0\\\[ref offset: 0\\\] changed\\)" "fnsummary" } } */
