/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

#pragma pack(push, 2)
union U { long long x : 40; };
#pragma pack(pop)
struct S { char c; U u; };

char f (S s) { return s.c; } /* { dg-note "the ABI of passing unions with bit-fields has changed in GCC 17.1" } */

/* { dg-final { scan-assembler-not "\\(%\[er\]sp\\)" } } */
