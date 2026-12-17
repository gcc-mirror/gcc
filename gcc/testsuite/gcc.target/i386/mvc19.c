/* { dg-do compile } */
/* { dg-require-ifunc "" } */

/* { dg-final { scan-assembler "foo\.avx10_3\[,@\]" } } */

__attribute__((target_clones("avx10.3","default")))
int foo ();

int main()
{
  return foo();
}
