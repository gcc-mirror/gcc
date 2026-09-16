/* { dg-add-options vect_hssr } */
/* { dg-require-effective-target vect_hssr_hw } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-additional-options "-Ofast" } */

#include "tree-vect.h"

#include <stdint.h>
#include <stdlib.h>
#include <assert.h>


__attribute__ ((noipa))
int
hssr_loop (uint16_t *const restrict out,
     uint16_t *const restrict src1,
     uint16_t *const restrict src2,
     unsigned int n)
{
  for (int i = 0; i < n; i++)
    {
      uint16_t v1 = src1[i];
      uint16_t v2 = src2[i];
      *out += (v1 == v2) + (v1 == i % 10);
      if (v1 == 0 || v2 == 0)
	return 1;
    }
    return 0;
}

__attribute__ ((noipa))
int
no_hssr_loop (uint16_t *const restrict out,
             uint16_t *const restrict src1,
	     uint16_t *const restrict src2,
	     unsigned int n)
{
  #pragma GCC novector
  for (int i = 0; i < n; i++)
    {
      uint16_t v1 = src1[i];
      uint16_t v2 = src2[i];
      *out += (v1 == v2) + (v1 == i % 10);
      if (v1 == 0 || v2 == 0)
	return 1;
    }
    return 0;
}

#define N 10000
int main () {
  check_vect ();

  uint16_t *b1 = malloc (sizeof(uint16_t) * N);
  uint16_t *b2 = malloc (sizeof(uint16_t) * N);

  #pragma GCC novector
  for (int i = 0; i < N; i++) {
    b1[i] = 1 + (i % 3) * 3;
    b2[i] = 1 + (i % 11) * 11;
    /* These should only intersect when i % 7 = 0 and i % 11 = 0 */
  }

  uint16_t vect_out;
  uint16_t no_vect_out;
  int res_vect;
  int res_no_vect;

  /* Check while aligned */
  vect_out = 0;
  no_vect_out = 0;
  res_vect = hssr_loop(&vect_out, b1, b2, N);
  res_no_vect = no_hssr_loop(&no_vect_out, b1, b2, N);

  assert (res_vect == res_no_vect);
  assert (vect_out == no_vect_out);

  /* Check while mutually misaligned */
  vect_out = 0;
  no_vect_out = 0;
  res_vect = hssr_loop(&vect_out, b1+5, b2+5, N-5);
  res_no_vect = no_hssr_loop(&no_vect_out, b1+5, b2+5, N-5);

  assert (res_vect == res_no_vect);
  assert (vect_out == no_vect_out);

  /* Check while independently misaligned */
  vect_out = 0;
  no_vect_out = 0;
  res_vect = hssr_loop(&vect_out, b1+9, b2+25, N-25);
  res_no_vect = no_hssr_loop(&no_vect_out, b1+9, b2+25, N-25);

  assert (res_vect == res_no_vect);
  assert (vect_out == no_vect_out);

  /* insert an early break and check it still works */

  b1[N/2+75] = 0;

  /* Check while aligned */
  vect_out = 0;
  no_vect_out = 0;
  res_vect = hssr_loop(&vect_out, b1, b2, N);
  res_no_vect = no_hssr_loop(&no_vect_out, b1, b2, N);

  assert (res_vect == res_no_vect);
  assert (vect_out == no_vect_out);

  /* Check while mutually misaligned */
  vect_out = 0;
  no_vect_out = 0;
  res_vect = hssr_loop(&vect_out, b1+5, b2+5, N-5);
  res_no_vect = no_hssr_loop(&no_vect_out, b1+5, b2+5, N-5);

  assert (res_vect == res_no_vect);
  assert (vect_out == no_vect_out);

  /* Check while independently misaligned */
  vect_out = 0;
  no_vect_out = 0;
  res_vect = hssr_loop(&vect_out, b1+9, b2+25, N-25);
  res_no_vect = no_hssr_loop(&no_vect_out, b1+9, b2+25, N-25);

  assert (res_vect == res_no_vect);
  assert (vect_out == no_vect_out);
}

/* { dg-final { scan-tree-dump "MASK_FF_HSSR_LOAD" "vect" } } */

