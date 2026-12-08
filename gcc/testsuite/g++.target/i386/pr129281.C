/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

#pragma pack(push, 2)
struct P { long long x : 64; };
#pragma pack(pop)
struct S { char c; P p; };

char f (S s) { return s.c; } /* { dg-note "the ABI of passing structures with bit-fields has changed in GCC 17.1" } */

/* { dg-final { scan-assembler-not "\\(%\[er\]sp\\)" } } */
