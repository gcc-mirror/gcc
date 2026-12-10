/* { dg-do run } */
/* PR rtl-optimization/129428 */
/* phiopt turned IVOPTs TARGET_MEM_REFs into MEM_REFs, whose base points
   before a[], and sched2 then moved the loads above the aliasing stores.  */

int c, d;
short a[64];
long x;

int
main ()
{
  for (int j = 17; j != 13; j--)
    {
      for (int i = 17; i >= 6; i--)
	{
	  a[i + 32] = 5 ^ a[i + 3 * j - 6];
	  if (c)
	    d = 0;
	}
      for (unsigned k = 0; k < 50; k++)
	x += x;
    }
  long h = 0;
  for (int i = 0; i < 64; i++)
    h ^= a[i];
  if (h != 0)
    __builtin_abort ();
  return 0;
}
