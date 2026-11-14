/* PR target/128483 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -march=x86-64-v3 -masm=att -fdump-rtl-x86_cse" } */

/* Same as x86-cse-lcm-1.c, but without AVX512 vpbroadcastq can't read
   a general register.  Each broadcast placed by LCM must set its own
   scalar so that the constant is loaded from the constant pool, not
   stored to and broadcast from the stack.  */

typedef long long v8di __attribute__ ((vector_size (64)));

void
foo (v8di *a, int c)
{
  if (c)
    a[0] += (v8di) {} + 7;
  a[1] += (v8di) {} + 7;
}

/* { dg-final { scan-rtl-dump "LCM insert: broadcast on edge" "x86_cse" } } */
/* { dg-final { scan-assembler {vpbroadcastq[ \t]+\.?[Ll]C[0-9]+\(%rip\)} } } */
/* { dg-final { scan-assembler-not "\\(%rsp\\)" } } */
