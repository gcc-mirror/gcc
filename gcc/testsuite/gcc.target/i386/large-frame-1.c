/* { dg-do compile { target ia32 } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -maccumulate-outgoing-args -fstack-clash-protection" } */

/* The outgoing arguments make the frame larger than 2GB.  Check that
   the stack clash protection probe loop uses valid constants.  */

struct big { char c[0x10000000]; };

extern struct big g;
extern void bar (struct big);

void
foo (void)
{
  char buf[0x7ff00000];
  asm volatile ("" : : "m" (buf));
  bar (g);
}
