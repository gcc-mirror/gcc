/* PR target/129347 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-require-effective-target c++11 } */
/* { dg-options "-O2" } */

/* The base B occupies one byte of D, but its type has 64 bytes, so at
   byte 1 of D it spans 9 eightbytes.  It must be classified as memory
   without writing past the classes array, so D is passed in memory.  */

struct E { };
struct alignas(64) B : E { char b; };
struct A { char a; };
#pragma pack(push, 1)
struct D : A, B { };
#pragma pack(pop)

int f (D d) { return d.a + d.b; } /* { dg-bogus "the ABI of passing" } */

/* { dg-final { scan-assembler "\\(%\[er\]sp\\)" } } */
