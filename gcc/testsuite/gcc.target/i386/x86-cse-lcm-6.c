/* PR target/128483 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -march=x86-64-v4 -masm=att -fdump-rtl-x86_cse" } */

/* x86-cse-lcm-1.c followed by a loop with a call before the copies.
   LCM inserts a broadcast on the edge that skips the then-arm.  The
   loop keeps its own broadcast, which must be placed after the call,
   not at entry of the loop body, where it would be live across the
   call and spilled.  */

typedef long long v8di __attribute__ ((vector_size (64)));
typedef long long v4di __attribute__ ((vector_size (32)));

extern void bar (void);

void
foo (v8di *a, v4di *b, int n, int c)
{
  if (c)
    a[0] += (v8di) {} + 7;
  a[1] += (v8di) {} + 7;
  for (int i = 2; i < n; i++)
    {
      bar ();
      a[i] += (v8di) {} + 7;
      b[i] += (v4di) {} + 7;
    }
}

/* { dg-final { scan-rtl-dump "LCM insert: broadcast on edge" "x86_cse" } } */
/* { dg-final { scan-assembler-not "\\(%rsp\\)" } } */
