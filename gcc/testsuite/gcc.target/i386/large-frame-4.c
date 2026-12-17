/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target maybe_x32 } */
/* { dg-options "-O2 -mx32 -maccumulate-outgoing-args" } */

/* The outgoing arguments make the frame larger than 2GB.  Check that
   the stack adjustment uses valid constants for x32.  */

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
