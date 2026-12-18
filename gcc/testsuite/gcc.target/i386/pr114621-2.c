/* PR target/114621 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target tls_native } */
/* { dg-require-effective-target fpic } */
/* { dg-require-visibility "" } */
/* { dg-options "-O -fpic -ftls-model=local-dynamic -masm=att" } */

char a;
__attribute__((visibility ("hidden"))) _Thread_local char b;

int
foo (void)
{
  return __builtin_memcmp (0x7ffffffff + &b, &a, 1);
}

/* { dg-final { scan-assembler-not "34359738367\\+b@dtpoff" } } */
