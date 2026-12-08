/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The change for the zero-width bit-field of U2 is diagnosed for g.
   Only this change changes the classification of S, the aligned
   bit-field of U1 does not, so there is no note for f.  The change for
   the bit-field of U3 is still diagnosed for h.  */

union U1 { int x : 31; };
union U2 { double d; int : 0; };
struct S { union U1 u1; union U2 u2; };

#pragma pack(push, 2)
union U3 { int x : 31; };
#pragma pack(pop)
struct T { char c; union U3 u; };

double g (union U2 u) { return u.d; } /* { dg-note "the ABI of passing unions with zero-width bit-fields has changed in GCC 17.1" } */
double f (struct S s) { return s.u2.d; } /* { dg-bogus "the ABI of passing" } */
char h (struct T t) { return t.c; } /* { dg-note "the ABI of passing unions with bit-fields has changed in GCC 17.1" } */
