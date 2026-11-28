/* { dg-lto-do link } */
/* { dg-require-effective-target fstack_protector } */
/* { dg-lto-options { { -O2 -flto -fstack-protector -save-temps } } } */

__attribute__ ((noipa)) void use (void *p) { (void) p; }
int main (void) { char b[64]; use (b); return 0; }

/* { dg-final { scan-lto-assembler "stack_chk_fail" } } */
