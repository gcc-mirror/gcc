/* { dg-do compile } */
/* { dg-options "-fgimple -O -Wuninitialized" } */

/* Read uninitialized allocated memory.  Both the C front end and the
   GIMPLE parser must preserve source locations so these reads warn.  */
int
from_c (void)
{
  int *p = __builtin_malloc (sizeof *p);
  return *p; /* { dg-warning "is used uninitialized" } */
}

int __GIMPLE (ssa)
from_gimple (void)
{
  int *p;
  int value;

  __BB(2):
  p_1 = __builtin_malloc (_Literal (__SIZE_TYPE__) __SIZEOF_INT__);
  value_2 = __MEM <int> (p_1); /* { dg-warning "is used uninitialized" } */
  return value_2;
}
