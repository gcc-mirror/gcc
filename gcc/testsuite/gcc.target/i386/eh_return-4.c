/* { dg-do compile { target { ia32 && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-options "-O2 -fomit-frame-pointer -maccumulate-outgoing-args" } */

/* The outgoing arguments make the frame larger than 2GB.  The epilogue
   restores the registers with moves because of __builtin_eh_return, so
   the register save area has to be addressable from the stack pointer.
   mingw and cygwin targets allocate the frame with a stack probe call.  */

struct big { char c[0x10000000]; };

extern struct big g;
extern void bar (struct big);

void
foo (long off, void *handler)
{
  char buf[0x7ff00000];
  asm volatile ("" : : "m" (buf));
  bar (g);
  __builtin_eh_return (off, handler);
}
