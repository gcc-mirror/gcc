/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { { ! ia32 } && bitint } } } } */
/* { dg-options "-O2" } */

/* Only the bit-field of P changes the classification of S, the aligned
   _BitInt bit-field of U does not, so only the note about the bit-field
   of the struct is emitted.  */

#pragma pack(push, 2)
union U { _BitInt(64) x : 64; };
struct P { int y : 32; };
#pragma pack(pop)
struct S { char c; union U u; struct P p; };

char f (struct S s) { return s.c; } /* { dg-note "the ABI of passing structures with bit-fields has changed in GCC 17.1" } */
