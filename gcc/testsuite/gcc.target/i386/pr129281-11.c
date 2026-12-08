/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* Only the zero-width bit-field of the union changes the classification
   of S, the aligned bit-field x does not, so only the note about the
   union is emitted.  */

struct S { int x : 32; int pad; union { float f; int : 0; } u; };

int f (struct S s) { return s.x; } /* { dg-note "the ABI of passing unions with zero-width bit-fields has changed in GCC 17.1" } */
