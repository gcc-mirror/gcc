/* PR target/128483 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -march=x86-64-v4 -masm=att -fdump-rtl-x86_cse" } */

/* x86-cse-lcm-1.c with a branch which calls bar and then has a 256-bit
   broadcast of the same constant.  The 256-bit broadcast isn't redundant
   and no redundant broadcast uses it, so it must be left unchanged, not
   replaced by the 512-bit broadcast.  */

typedef long long v8di __attribute__ ((vector_size (64)));
typedef long long v4di __attribute__ ((vector_size (32)));

extern void bar (void);

void
foo (v8di *a, v4di *b, int c, int d)
{
  if (d)
    {
      bar ();
      b[2] += (v4di) {} + 7;
      return;
    }
  if (c)
    a[0] += (v8di) {} + 7;
  a[1] += (v8di) {} + 7;
}

/* { dg-final { scan-rtl-dump "LCM insert: broadcast on edge" "x86_cse" } } */
/* { dg-final { scan-assembler-times "vpbroadcastq\[ \\t\]+%r\[a-z0-9\]+, %ymm\[0-9\]+" 1 } } */
