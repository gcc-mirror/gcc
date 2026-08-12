/* { dg-do compile } */
/* { dg-options "-O2 -msse2 -mtune=generic -mno-stackrealign" } */

extern char *dst, *src;

void
foo (void)
{
  __builtin_memcpy (dst, src, 15);
}

/* dst and src are extern char *, so on a target where an extern global is reached
   through the GOT -- Darwin, always PIC for 64-bit -- each pointer costs two loads: the
   address from the GOT, then the pointer value.  The GOT load does not match this
   pattern (it has a symbol before the paren) but the two value loads do, giving 3
   rather than 1.  The memcpy expansion itself is the same everywhere, and the second
   scan below passes unchanged.  */
/* { dg-final { scan-assembler-times "movq\[\\t \]+\\(%\[\^,\]+\\)," 1 { target { { ! *-*-darwin* } || ia32 } } } } */
/* { dg-final { scan-assembler-times "movq\[\\t \]+\\(%\[\^,\]+\\)," 3 { target { *-*-darwin* && lp64 } } } } */
/* { dg-final { scan-assembler-times "movq\[\\t \]+7\\(%\[\^,\]+\\)," 1 } } */
