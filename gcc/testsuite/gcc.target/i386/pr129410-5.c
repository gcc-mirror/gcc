/* PR target/129410 */
/* { dg-do compile { target lp64 } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -fstack-clash-protection -ffixed-r11 -ffixed-rax -masm=att" } */

void g (char *);

void
f (long off, void *handler)
{
  char buf[200000];
  g (buf);
  if (off)
    __builtin_eh_return (off, handler);
}

/* { dg-final { scan-assembler-not "cmpq\t%rax, %rsp" } } */
