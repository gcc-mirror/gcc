/* PR middle-end/79619 */
/* When c is 0, p is %gs:0, not segobj, so the store of 1 through p does
   not kill segobj = 5.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

extern __seg_gs int segobj;

void
null_or_obj (int c)
{
  int __seg_gs *p = c ? &segobj : (int __seg_gs *) 0;
  segobj = 5;
  *p = 1;
}

/* { dg-final { scan-tree-dump "segobj = 5;" "optimized" } } */
