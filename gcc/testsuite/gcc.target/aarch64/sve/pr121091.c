/* PR tree-optimization/121091 */
/* { dg-do compile } */
/* { dg-options "-O2 -msve-vector-bits=scalable" } */

#include <arm_sve.h>

svbool_t
f (int mode, svbool_t pg)
{
  switch (mode)
    {
    case 0:
      pg = svptrue_pat_b16 (SV_VL6);
      break;
    case 1:
      pg = svpfalse_b ();
      break;
    case 2:
      pg = svptrue_pat_b16 (SV_VL2);
      break;
    }
  return pg;
}

svint32_t
g (int mode)
{
  switch (mode)
    {
    case 0: return svdup_n_s32 (5);
    case 1: return svdup_n_s32 (7);
    case 2: return svdup_n_s32 (11);
    case 3: return svdup_n_s32 (13);
    default: return svdup_n_s32 (17);
    }
}
