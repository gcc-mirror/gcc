/* { dg-do compile { target i?86-*-* x86_64-*-* } } */
/* { dg-require-effective-target bitint } */
/* { dg-require-effective-target fstack_protector } */
/* { dg-options "-O2 -fstack-protector -fno-pie" } */

extern void use (void *);

void f1 (void) { _BitInt(8) b[64]; use (b); }
void f2 (void) { unsigned _BitInt(8) b[64]; use (b); }
void f3 (void) { _BitInt(7) b[64]; use (b); }
void f4 (void) { _Bool b[64]; use (b); }

/* _BitInt and _Bool are not INTEGER_TYPEs, so none of these is a character
   array.  */
/* { dg-final { scan-assembler-not "stack_chk_fail" } } */
