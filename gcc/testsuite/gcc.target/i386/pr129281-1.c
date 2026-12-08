/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The bit-field x has the width of its type, so DECL_BIT_FIELD is
   cleared for it.  It is a bit-field nevertheless and is classified as
   INTEGER, so S is passed in %rdi, not in memory.  */

#pragma pack(push, 2)
struct P { int x : 32; };
#pragma pack(pop)
struct S { char c; struct P p; };

char f (struct S s) { return s.c; } /* { dg-note "the ABI of passing structures with bit-fields has changed in GCC 17.1" } */

/* { dg-final { scan-assembler-not "\\(%\[er\]sp\\)" } } */
