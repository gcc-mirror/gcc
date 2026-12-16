/* PR target/129617 */
/* { dg-do compile { target lp64 } } */
/* { dg-options "-O2 -fomit-frame-pointer -mno-mmx -mno-80387 -mno-avx" } */

extern void bar (char *);

__attribute__((no_caller_saved_registers)) void
foo (void)
{
  char buf[0x90000000L];
  bar (buf);
}
