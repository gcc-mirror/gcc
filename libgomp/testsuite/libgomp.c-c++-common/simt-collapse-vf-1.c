/* SIMT loops whose iteration type is not unsigned int: the conversion of
   .GOMP_SIMT_VF () that scales the step must not be shared between the
   loop increment and the adjustment after the loop, or the adjustment reads
   a temporary that is not set when the loop has no iterations; the ssa dump
   shows it as an anonymous default definition.  Sizes stay below the
   thread count; simt-collapse-3.c covers larger ones.  */

/* { dg-do run } */
/* { dg-additional-options "-O2 -fdump-tree-ssa" } */
/* { dg-skip-if "--param=offload-gpu-mode=simt-directed needs the amdgcn SIMT series" { offload_target_amdgcn } } */
/* { dg-additional-options "--param=offload-gpu-mode=simt-directed" { target offload_target_amdgcn } } */
/* { dg-additional-options "-foffload-options=-fdump-tree-optimized" { target { offload_target_amdgcn || offload_target_nvptx } } } */

#include <stdlib.h>

#define PAD 64
#define MAXN 1200

int buf[MAXN + 2 * PAD];

static void
clear (void)
{
  for (int x = 0; x < MAXN + 2 * PAD; x++)
    buf[x] = -1;
}

/* BUF[PAD + X] must be X * 7 + 3 for the X in [0, TOTAL) with
   (X % M) % S == 0, and -1 elsewhere.  */

static void
check (long total, long m, long s)
{
  for (long x = -PAD; x < MAXN + PAD; x++)
    {
      int want = (x >= 0 && x < total && (x % m) % s == 0) ? x * 7 + 3 : -1;
      if (buf[PAD + x] != want)
	abort ();
    }
}

static void
comp_long (long n, long m)
{
  clear ();
#pragma omp target teams distribute parallel for simd collapse(2) \
	map(tofrom: buf) firstprivate(n, m)
  for (long i = 0; i < n; i++)
    for (long j = 0; j < m; j++)
      buf[PAD + i * m + j] = (i * m + j) * 7 + 3;
  check (n * m, m, 1);
}

/* I and J are declared outside the nest, so they are lastprivate.  */

static void
comp_long_lp (long n, long m)
{
  long i = -1, j = -1;
  clear ();
#pragma omp target teams distribute parallel for simd collapse(2) \
	map(tofrom: buf) firstprivate(n, m) map(from: i, j)
  for (i = 0; i < n; i++)
    for (j = 0; j < m; j++)
      buf[PAD + i * m + j] = (i * m + j) * 7 + 3;
  check (n * m, m, 1);
  if (n > 0 && m > 0 && (i != n || j != m))
    abort ();
}

static void
comp_ulong (unsigned long n, unsigned long m)
{
  clear ();
#pragma omp target teams distribute parallel for simd collapse(2) \
	map(tofrom: buf) firstprivate(n, m)
  for (unsigned long i = 0; i < n; i++)
    for (unsigned long j = 0; j < m; j++)
      buf[PAD + i * m + j] = (i * m + j) * 7 + 3;
  check (n * m, m, 1);
}

static void
nc_long (long n, long m)
{
  clear ();
#pragma omp target map(tofrom: buf) firstprivate(n, m)
#pragma omp simd collapse(2)
  for (long i = 0; i < n; i++)
    for (long j = 0; j < m; j++)
      buf[PAD + i * m + j] = (i * m + j) * 7 + 3;
  check (n * m, m, 1);
}

static void
nc_long_rstep (long n, long m, long s)
{
  clear ();
#pragma omp target map(tofrom: buf) firstprivate(n, m, s)
#pragma omp simd collapse(2)
  for (long i = 0; i < n; i++)
    for (long j = 0; j < m; j += s)
      buf[PAD + i * m + j] = (i * m + j) * 7 + 3;
  check (n * m, m, s);
}

static void
one_long (long n)
{
  clear ();
#pragma omp target teams distribute parallel for simd map(tofrom: buf) \
	firstprivate(n)
  for (long i = 0; i < n; i++)
    buf[PAD + i] = i * 7 + 3;
  check (n, n, 1);
}

static void
one_ulong (unsigned long n)
{
  clear ();
#pragma omp target teams distribute parallel for simd map(tofrom: buf) \
	firstprivate(n)
  for (unsigned long i = 0; i < n; i++)
    buf[PAD + i] = i * 7 + 3;
  check (n, n, 1);
}

static void
one_step3 (int n)
{
  clear ();
#pragma omp target map(tofrom: buf) firstprivate(n)
#pragma omp simd
  for (int i = 0; i < n; i += 3)
    buf[PAD + i] = i * 7 + 3;
  check (n, n, 3);
}

int
main (void)
{
  static const long sizes2[][2] = {
    { 0, 5 }, { 3, 0 }, { 1, 1 }, { 1, 5 }, { 2, 3 }, { 3, 70 },
    { 7, 128 }, { 4, 300 }
  };
  static const long sizes1[] = { 0, 1, 5, 63, 64, 65, 1000, 1200 };

  for (unsigned t = 0; t < sizeof sizes2 / sizeof sizes2[0]; t++)
    {
      long n = sizes2[t][0], m = sizes2[t][1];
      comp_long (n, m);
      comp_long_lp (n, m);
      comp_ulong (n, m);
      nc_long (n, m);
      nc_long_rstep (n, m, 1);
      nc_long_rstep (n, m, 3);
    }
  for (unsigned t = 0; t < sizeof sizes1 / sizeof sizes1[0]; t++)
    {
      one_long (sizes1[t]);
      one_ulong (sizes1[t]);
      one_step3 (sizes1[t]);
    }
  return 0;
}

/* No VF temporary is read uninitialized.  */
/* { dg-final { scan-tree-dump-not {[ <]_[0-9]+\(D\)} "ssa" } } */
/* { dg-final { scan-offload-tree-dump-times "GOMP_SIMT_ENTER" 8 "optimized" { target { { offload_target_amdgcn || offload_target_nvptx } && lp64 } } } } */
