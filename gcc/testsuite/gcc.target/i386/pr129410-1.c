/* PR target/129410 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -fstack-clash-protection -ffixed-r11 -masm=att" } */

void g (char *);

void
f (void)
{
  char buf[200000];
  g (buf);
}

/* { dg-final { scan-assembler-not "%r11" } } */
