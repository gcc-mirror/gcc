/* { dg-do compile } */
/* { dg-options "-gdwarf-4 -dA -gno-as-loc-support" } */
/* { dg-final { scan-assembler {"\\303\\251\\0"[^\n]*DW_AT_name} } } */
/* { dg-final { scan-assembler {"\\0017\.c\\0"} } } */

struct \u00e9 { int i; } s;
#line 1 "\0017.c"
int i;
