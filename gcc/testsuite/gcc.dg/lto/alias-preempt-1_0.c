/* An alias preempted by a definition outside the IR no longer denotes
   its alias target.  */
/* { dg-lto-do run } */
/* { dg-lto-options { { -O2 -flto -flto-partition=none } { -O2 -flto } } } */
/* { dg-require-alias "" } */
/* { dg-require-weak-override "" } */
/* { dg-require-linker-plugin "" } */
/* { dg-extra-ld-options "-fuse-linker-plugin" } */

int ext_var = 1;
extern int y;

__attribute__((noipa)) void
f (int k)
{
  int *p = k ? &y : 0;
  ext_var = 10;
  *p = 20;
}

int
main (void)
{
  f (1);
  if (ext_var != 10 || y != 20)
    __builtin_abort ();
  return 0;
}
