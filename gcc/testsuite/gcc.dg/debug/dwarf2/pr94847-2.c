/* PR debug/94847 */
/* Without type units.  "int *const" and "int *volatile" have DIEs, made
   for a and b, but no tree type.  So the qualifiers of c are added to
   "int *", using those DIEs.  After "int *const" is used, the volatile
   DIE must be one for "int *const", not the one for "int *".  */

/* { dg-do compile } */
/* { dg-options "-gdwarf-4 -dA" } */

int *const restrict a;
int *volatile restrict b;
int *const volatile c;

/* { dg-final { scan-assembler-times "DIE \\(0x\[0-9a-f\]+\\) DW_TAG_volatile_type" 2 } } */
/* { dg-final { scan-assembler-times "DIE \\(0x\[0-9a-f\]+\\) DW_TAG_const_type" 1 } } */
/* { dg-final { scan-assembler "\\(DIE \\(0x(\[0-9a-f\]+)\\) DW_TAG_const_type\\).*\\(DIE \\(0x\[0-9a-f\]+\\) DW_TAG_volatile_type\\)\[\\r\\n\]+\[^#/!@;\\|x\]*x\\1\[ \\t\]*\[#/!@;\\|\]+ +DW_AT_type" } } */
