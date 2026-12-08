/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* Same as pr129281-4.c, but with a bit-field of the width of its type,
   for which DECL_BIT_FIELD is cleared.  */

#pragma pack(push, 2)
union U { int x : 32; };
#pragma pack(pop)
struct S { char c; union U u; };

char f (struct S s) { return s.c; } /* { dg-note "the ABI of passing unions with bit-fields has changed in GCC 17.1" } */

/* { dg-final { scan-assembler-not "\\(%\[er\]sp\\)" } } */
