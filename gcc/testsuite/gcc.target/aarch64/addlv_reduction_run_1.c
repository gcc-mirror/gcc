/* { dg-do run } */
/* { dg-options "-O3" } */

#include "addlv_reduction_1.c"

#define N 61

signed char sa[N], sb[N];
unsigned char ua[N], ub[N];

int
main ()
{
  for (int i = 0; i < N; i++)
    {
      sa[i] = i * 37 - 128;
      sb[i] = 127 - i * 29;
      ua[i] = i * 53 + 7;
      ub[i] = 255 - i * 11;
      asm volatile ("" ::: "memory");
    }
  for (int n = N; n > 0; n -= 9)
    {
      long long es = 3, eu = 3, eds = 3, edu = 3;
#pragma GCC novector
      for (int i = 0; i < n; i++)
	{
	  es += sa[i];
	  eu += ua[i];
	  eds += (long long) sa[i] * sb[i];
	  edu += (long long) ua[i] * ub[i];
	}
      if (sum_s8 (sa, sb, n) != es
	  || sum_u8 (ua, ub, n) != eu
	  || dot_s8 (sa, sb, n) != eds
	  || dot_u8 (ua, ub, n) != edu)
	__builtin_abort ();
    }
  return 0;
}
