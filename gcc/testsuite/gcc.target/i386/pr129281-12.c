/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* Only the zero-width bit-field of U2 changes the classification of S,
   the aligned bit-field of U1 does not, so only the note about the
   zero-width bit-field is emitted.  */

union U1 { int x : 31; };
union U2 { double d; int : 0; };
struct S { union U1 u1; union U2 u2; };

double f (struct S s) { return s.u2.d; } /* { dg-note "the ABI of passing unions with zero-width bit-fields has changed in GCC 17.1" } */
