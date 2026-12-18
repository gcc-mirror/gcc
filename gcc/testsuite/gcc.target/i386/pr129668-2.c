/* PR target/129668 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fno-pie -mtls-direct-seg-refs -masm=att" } */

_Thread_local long b;

long
foo (void)
{
  return *(long *) (0x7ffffffff + (char *) &b);
}

/* { dg-final { scan-assembler "fs movabsq\[ \t\]+b@tpoff\\+34359738367, %rax" { target { lp64 && nonpic } } } } */
