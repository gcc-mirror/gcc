/* PR middle-end/79619 */
/* As pr79619-1.c, but the 0 reaches points-to analysis as an integer,
   and becomes a pointer only at the conversion.  */
/* { dg-do compile } */
/* { dg-options "-O -fno-tree-ccp -fno-tree-forwprop -masm=att" } */

void
store_through_fs0 (void)
{
  __UINTPTR_TYPE__ ptr = 0;
  *(*(char * __seg_fs *) ptr) = 1;
}

/* { dg-final { scan-assembler "movb\[ \t\]+\\\$1, \\(%" } } */
