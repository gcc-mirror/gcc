/* PR target/102024 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The zero-width bit-field of the union occupies no storage, so the
   union must be returned in %xmm0, not in %eax.  */

union U { float f; int : 0; };

union U f (float v) { union U u = { v }; return u; } /* { dg-message "the ABI of passing unions with zero-width bit-fields has changed in GCC 17.1" } */

/* { dg-final { scan-assembler-not "%eax" } } */
