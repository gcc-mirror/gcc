/* PR tree-optimization/129130 */
/* { dg-require-effective-target mmap } */
/* { dg-require-effective-target sysconf } */
/* { dg-additional-options "--param vect-partial-vector-usage=2" } */

/* Verify that grouped loads with trailing gaps do not read across a PROT_NONE
   guard page under partial vectors, covering the original PR129130 stride-3
   pattern, trailing vector omission, half-vector narrowing, and alignment
   exemption with and without sufficient per-iteration step alignment.  */

#include "tree-vect.h"

#include <stdlib.h>
#include <sys/mman.h>
#include <unistd.h>
#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif
#ifndef MAP_ANON
#define MAP_ANON 0
#endif
#ifndef MAP_FAILED
#define MAP_FAILED ((void *)-1)
#endif

struct S
{
  unsigned int a[72];
};

__attribute__ ((noipa))
static unsigned int
f_pr129130 (struct S *q, unsigned int lo, unsigned int hi)
{
  unsigned int s = 0;
  for (unsigned int i = lo; i < hi; i++)
    {
      unsigned int x = q->a[i * 3] ^ 0xff;
      unsigned int y = q->a[i * 3 + 1];
      unsigned int z = q->a[i * 3 + 2] ^ 0xff;
      s += (x * 3 + y * 5 + z * 7) ^ (x >> 3);
    }
  return s;
}

__attribute__ ((noipa))
static void
case1_omit (const double * __restrict src, double * __restrict dst, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 16 + 0] + src[i * 16 + 1] + src[i * 16 + 2]
	   + src[i * 16 + 3] + src[i * 16 + 4] + src[i * 16 + 5]
	   + src[i * 16 + 6] + src[i * 16 + 7];
}

__attribute__ ((noipa))
static void
case2_half (const double * __restrict src, double * __restrict dst, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 8 + 1] + src[i * 8 + 2]
	   + src[i * 8 + 3] + src[i * 8 + 4];
}

__attribute__ ((noipa))
static void
case3_align (const double * __restrict src_in, double * __restrict dst, int n)
{
  const double *src = (const double *) __builtin_assume_aligned (src_in, 64);
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 3 + 0] + src[i * 3 + 1];
}

__attribute__ ((noipa))
static void
case4_align_safe (const double * __restrict src_in, double * __restrict dst,
		  int n)
{
  const double *src = (const double *) __builtin_assume_aligned (src_in, 64);
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 4 + 0] + src[i * 4 + 1] + src[i * 4 + 2];
}

int
main (void)
{
  check_vect ();

  long page = sysconf (_SC_PAGESIZE);
  char *memory = mmap (0, 2 * page, PROT_READ | PROT_WRITE,
		       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (memory == MAP_FAILED
      || mprotect (memory + page, page, PROT_NONE))
    return 0;

  char *end = memory + page;
  double dst[16];

  struct S *q = (struct S *) (end - sizeof (struct S));
  unsigned int exp_s = 0;
  for (unsigned int i = 0; i < 72; ++i)
    q->a[i] = i + 1;
  for (unsigned int i = 0; i < 24; ++i)
    {
      unsigned int x = (i * 3 + 1) ^ 0xff;
      unsigned int y = i * 3 + 2;
      unsigned int z = (i * 3 + 3) ^ 0xff;
      exp_s += (x * 3 + y * 5 + z * 7) ^ (x >> 3);
    }
  if (f_pr129130 (q, 0, 24) != exp_s)
    abort ();

  double *src1 = (double *) (end - 8 * sizeof (double));
  for (int i = 0; i < 8; ++i)
    src1[i] = (double) (i + 1);
  case1_omit (src1, dst, 1);
  if (dst[0] != 36.0)
    abort ();

  double *src2 = (double *) (end - 5 * sizeof (double));
  for (int i = 0; i < 5; ++i)
    src2[i] = (double) (i + 1);
  case2_half (src2, dst, 1);
  if (dst[0] != 14.0)
    abort ();

  double *src3 = (double *) (end - 64);
  for (int i = 0; i < 8; ++i)
    src3[i] = (double) (i + 1);
  case3_align (src3, dst, 3);
  if (dst[0] != 3.0 || dst[1] != 9.0 || dst[2] != 15.0)
    abort ();

  case4_align_safe (src3, dst, 2);
  if (dst[0] != 6.0 || dst[1] != 18.0)
    abort ();

  munmap (memory, 2 * page);
  return 0;
}
