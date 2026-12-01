/* PR target/102024 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

union U { float f; int : 0; };

U f (float v) { U u = { v }; return u; } /* { dg-message "the ABI of passing unions with zero-width bit-fields has changed in GCC 17.1" } */

/* { dg-final { scan-assembler-not "%eax" } } */
