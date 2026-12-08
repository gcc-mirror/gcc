/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* Only the misaligned member a of U changes the classification of S, the
   bit-field x does not, so only the note about the unaligned member is
   emitted.  */

struct A { int a : 31; };
union __attribute__((packed)) U { char x : 7; struct A a; };
struct S { char c; union U u; };

char f (struct S s) { return s.c; } /* { dg-note "the ABI of passing structures and unions with unaligned members has changed in GCC 17.1" } */

/* { dg-final { scan-assembler "\\(%\[er\]sp\\)" } } */
