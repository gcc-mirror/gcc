/* PR target/129347 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The alignment of the base B is not checked, like in GCC 16, so D is
   passed in %rdi, not in memory.  There is no ABI change and no note.  */

struct A { char c; };
struct B { int x : 31; };
#pragma pack(push, 1)
struct D : A, B { };
#pragma pack(pop)

int f (D d) { return d.x; } /* { dg-bogus "the ABI of passing" } */

/* { dg-final { scan-assembler-not "\\(%\[er\]sp\\)" } } */
