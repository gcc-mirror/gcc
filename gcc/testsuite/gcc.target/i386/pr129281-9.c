/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The bit-field x is narrower than its type, but its size is the size of
   an integer mode, so DECL_BIT_FIELD is cleared for it, like in
   pr129281-1.c.  */

#pragma pack(push, 2)
struct P { long long x : 32; };
#pragma pack(pop)
struct S { char c; struct P p; };

char f (struct S s) { return s.c; } /* { dg-note "the ABI of passing structures with bit-fields has changed in GCC 17.1" } */

/* { dg-final { scan-assembler-not "\\(%\[er\]sp\\)" } } */
