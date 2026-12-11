/* PR middle-end/79619 */
/* Address 0 is valid in __seg_fs.  The pointer loaded from %fs:0 may
   point to an object, so the store through it must stay.  */
/* { dg-do compile } */
/* { dg-options "-O2 -masm=att" } */

void
store_through_fs0 (void)
{
  *(*(char * __seg_fs *) 0) = 1;
}

/* { dg-final { scan-assembler "movb\[ \t\]+\\\$1, \\(%" } } */
