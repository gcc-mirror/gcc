/* PR target/128483 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -march=x86-64-v4 -masm=att -fdump-rtl-x86_cse" } */

/* A broadcast in a loop with a call.  The 512-bit and the 256-bit add
   share it, which makes it an x86_cse candidate.  LCM would move it out
   of the loop, where it would be live across the call and spilled
   (PR target/120941).  It must stay inside the loop: nothing is inserted
   on the loop entry edge, and there is one broadcast and no spill.  */

typedef long long v8di __attribute__ ((vector_size (64)));
typedef long long v4di __attribute__ ((vector_size (32)));

extern void bar (void);

void
foo (v8di *a, v4di *b, int n)
{
  for (int i = 0; i < n; i++)
    {
      a[i] += (v8di) {} + 7;
      b[i] += (v4di) {} + 7;
      bar ();
    }
}

/* { dg-final { scan-rtl-dump-not "LCM insert: broadcast on edge" "x86_cse" } } */
/* { dg-final { scan-assembler-times "vpbroadcastq" 1 } } */
/* { dg-final { scan-assembler-not "\\(%rsp\\)" } } */
