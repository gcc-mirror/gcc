/* PR tree-optimization/129130 */
/* { dg-do run { target *-*-linux* *-*-gnu* *-*-uclinux* } } */
/* { dg-require-effective-target avx512f } */
/* { dg-options "-O3 -mavx512f -mprefer-vector-width=512 --param vect-partial-vector-usage=2" } */

/* Verify that get_load_store_type does not allow partial-vector grouped loads
   to read trailing gap elements across a PROT_NONE guard page when overrun_p
   is cleared via trailing vector omission (case1_omit), half-vector shortening
   (case2_half), or alignment exemption with insufficient per-iteration step
   alignment (case3_align), while keeping safe aligned partial vectors working
   (case4_align_safe).  */

#include "avx512f-check.h"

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

static void
test_case1 (char *end, int n)
{
  size_t elems = (size_t) (n - 1) * 16 + 8;
  double *src = (double *) (end - elems * sizeof (double));
  double dst[16];
  for (size_t j = 0; j < elems; ++j)
    src[j] = (double) (j + 1);
  case1_omit (src, dst, n);
  for (int i = 0; i < n; ++i)
    {
      double exp = 0.0;
      for (int k = 0; k < 8; ++k)
	exp += (double) (i * 16 + k + 1);
      if (dst[i] != exp)
	abort ();
    }
}

static void
test_case2 (char *end, int n)
{
  size_t elems = (size_t) (n - 1) * 8 + 5;
  double *src = (double *) (end - elems * sizeof (double));
  double dst[16];
  for (size_t j = 0; j < elems; ++j)
    src[j] = (double) (j + 1);
  case2_half (src, dst, n);
  for (int i = 0; i < n; ++i)
    {
      double exp = 0.0;
      for (int k = 1; k <= 4; ++k)
	exp += (double) (i * 8 + k + 1);
      if (dst[i] != exp)
	abort ();
    }
}

static void
test_case3 (char *end, int n, size_t bytes_back)
{
  size_t elems = bytes_back / sizeof (double);
  double *src = (double *) (end - bytes_back);
  double dst[16];
  for (size_t j = 0; j < elems; ++j)
    src[j] = (double) (j + 1);
  case3_align (src, dst, n);
  for (int i = 0; i < n; ++i)
    {
      double exp = (double) (i * 3 + 1) + (double) (i * 3 + 2);
      if (dst[i] != exp)
	abort ();
    }
}

static void
test_case4 (char *end, int n, size_t bytes_back)
{
  size_t elems = bytes_back / sizeof (double);
  double *src = (double *) (end - bytes_back);
  double dst[16];
  for (size_t j = 0; j < elems; ++j)
    src[j] = (double) (j + 1);
  case4_align_safe (src, dst, n);
  for (int i = 0; i < n; ++i)
    {
      double exp = (double) (i * 4 + 1) + (double) (i * 4 + 2)
		 + (double) (i * 4 + 3);
      if (dst[i] != exp)
	abort ();
    }
}

static void
avx512f_test (void)
{
  long page = sysconf (_SC_PAGESIZE);
  char *memory = mmap (0, 2 * page, PROT_READ | PROT_WRITE,
		       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (memory == MAP_FAILED
      || mprotect (memory + page, page, PROT_NONE))
    return;

  char *end = memory + page;
  test_case1 (end, 1);
  test_case1 (end, 8);
  test_case1 (end, 9);
  test_case2 (end, 1);
  test_case2 (end, 8);
  test_case2 (end, 9);
  test_case3 (end, 3, 64);
  test_case3 (end, 8, 192);
  test_case3 (end, 11, 256);
  test_case4 (end, 2, 64);
  test_case4 (end, 10, 320);

  munmap (memory, 2 * page);
}
