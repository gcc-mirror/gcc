/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The bit-field of the union is classified as INTEGER without the
   alignment check of its type, like a bit-field of a struct, so S is
   passed in %rdi, not in memory.  */

#pragma pack(push, 2)
union U { int x : 31; };
#pragma pack(pop)
struct S { char c; union U u; };

char f (struct S s) { return s.c; } /* { dg-note "the ABI of passing unions with bit-fields has changed in GCC 17.1" } */

/* { dg-final { scan-assembler-not "\\(%\[er\]sp\\)" } } */
