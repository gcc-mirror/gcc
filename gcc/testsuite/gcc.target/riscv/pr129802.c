/* PR target/129802 */
/* { dg-do assemble { target { rv32 } } } */
/* { dg-options "-O2 -march=rv32gc_xtheadmemidx_xtheadfmemidx -mabi=ilp32d" } */

/* Splitting a doubleword zero store must not try to add a displacement
   to an indexed address.  */

void
store_zero (double *p, unsigned int i)
{
  p[i] = 0.0;
}
