/* { dg-do compile { target { c++20 && { i?86-*-* x86_64-*-* } } } } */
/* { dg-require-effective-target fstack_protector } */
/* { dg-options "-O2 -fstack-protector -fno-pie" } */

extern void use (void *);
enum class byte : unsigned char {};
struct S { int i; byte b[16]; };

void f1 () { char8_t b[64]; use (b); }
void f2 () { byte b[64]; use (b); }
void f3 () { bool b[64]; use (b); }
void f4 () { char b[4][16]; use (b); }
void f5 () { S s[2]; use (s); }
void f6 () { short b[64]; use (b); }

/* Only f1 and f4 have arrays of an INTEGER_TYPE of char precision.  */
/* { dg-final { scan-assembler-times "stack_chk_fail" 2 } } */
