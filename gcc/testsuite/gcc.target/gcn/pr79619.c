/* PR middle-end/79619 */
/* Address 0 is valid in LDS, and the conversion to flat maps it to the
   start of the LDS aperture.  The store through the converted null
   pointer must stay.  */
/* { dg-do compile } */
/* { dg-options "-O2" } */

void
store_if_null (int __lds *p)
{
  if (!p)
    *(int *) p = 1;
}

/* { dg-final { scan-assembler "flat_store_dword" } } */
