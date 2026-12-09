/* PR target/129347 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The alignment of the members of the base B is still checked.  The
   member q of B is misaligned in D, so D is passed in memory.  */

struct A { char c; };
struct Q { int x : 31; };
struct B { Q q; };
#pragma pack(push, 1)
struct D : A, B { };
#pragma pack(pop)

int f (D d) { return d.q.x; } /* { dg-note "the ABI of passing structures and unions with unaligned members has changed in GCC 17.1" } */

/* { dg-final { scan-assembler "\\(%\[er\]sp\\)" } } */
