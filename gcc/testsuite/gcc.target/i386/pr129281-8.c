/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { { ! ia32 } && bitint } } } } */
/* { dg-options "-O2" } */

/* S is passed in %rdi and %rsi, as in GCC 16, where the _BitInt member
   straddling the eightbytes was classified as INTEGER.  There is no ABI
   change and no note.  */

#pragma pack(push, 2)
struct P { _BitInt(64) x : 64; };
#pragma pack(pop)
struct S { char c; struct P p; };

char f (struct S s) { return s.c; } /* { dg-bogus "the ABI of passing" } */

/* { dg-final { scan-assembler-not "\\(%\[er\]sp\\)" } } */
