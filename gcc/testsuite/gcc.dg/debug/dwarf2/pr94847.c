/* PR debug/94847 */
/* With type units, the qualifiers of "const volatile char" are added in
   order to "char", using the DIEs of "const char" and "volatile char"
   that exist already.  After "const char" is used, the volatile DIE must
   be one for "const char", not the one for "char".  */

/* { dg-do compile } */
/* { dg-options "-gdwarf-4 -dA -fdebug-types-section" } */

int
main (void)
{
  const char laconic = 'A';
  volatile char vox = 'X';
  const volatile char victor = 'Y';

  return 0;
}

/* { dg-final { scan-assembler-times "DIE \\(0x\[0-9a-f\]+\\) DW_TAG_volatile_type" 2 } } */
/* { dg-final { scan-assembler-times "DIE \\(0x\[0-9a-f\]+\\) DW_TAG_const_type" 1 } } */
/* { dg-final { scan-assembler "\\(DIE \\(0x(\[0-9a-f\]+)\\) DW_TAG_const_type\\).*\\(DIE \\(0x\[0-9a-f\]+\\) DW_TAG_volatile_type\\)\[\\r\\n\]+\[^#/!@;\\|x\]*x\\1\[ \\t\]*\[#/!@;\\|\]+ +DW_AT_type" } } */
