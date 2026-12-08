/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { { ! ia32 } && bitint } } } } */
/* { dg-options "-O2" } */

/* Only the bit-field of U changes the classification of S, the aligned
   _BitInt bit-field of P does not, so only the note about the union is
   emitted.  */

#pragma pack(push, 2)
struct P { _BitInt(64) x : 64; };
union U { int y : 31; };
#pragma pack(pop)
struct S { char c; struct P p; union U u; };

char f (struct S s) { return s.c; } /* { dg-note "the ABI of passing unions with bit-fields has changed in GCC 17.1" } */
