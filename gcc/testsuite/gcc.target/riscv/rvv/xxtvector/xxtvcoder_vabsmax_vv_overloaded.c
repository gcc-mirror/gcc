/* { dg-do compile } */
/* { dg-options "-march=rv32gcv_xxtvcoder -mabi=ilp32d" { target { rv32 } } } */
/* { dg-options "-march=rv64gcv_xxtvcoder -mabi=lp64d" { target { rv64 } } } */

#include "xuantie_vector.h"

vuint8mf8_t
test0_vabsmax (vint8mf8_t vs2, vint8mf8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint8mf8_t
test1_vabsmax_tu (vuint8mf8_t vd, vint8mf8_t vs2, vint8mf8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint8mf8_t
test2_vabsmax (vbool64_t mask, vint8mf8_t vs2, vint8mf8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint8mf8_t
test3_vabsmax_mu (vbool64_t mask, vuint8mf8_t vd, vint8mf8_t vs2,
		  vint8mf8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint8mf8_t
test4_vabsmax_tum (vbool64_t mask, vuint8mf8_t vd, vint8mf8_t vs2,
		   vint8mf8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint8mf8_t
test5_vabsmax_tumu (vbool64_t mask, vuint8mf8_t vd, vint8mf8_t vs2,
		    vint8mf8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint8mf4_t
test6_vabsmax (vint8mf4_t vs2, vint8mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint8mf4_t
test7_vabsmax_tu (vuint8mf4_t vd, vint8mf4_t vs2, vint8mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint8mf4_t
test8_vabsmax (vbool32_t mask, vint8mf4_t vs2, vint8mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint8mf4_t
test9_vabsmax_mu (vbool32_t mask, vuint8mf4_t vd, vint8mf4_t vs2,
		  vint8mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint8mf4_t
test10_vabsmax_tum (vbool32_t mask, vuint8mf4_t vd, vint8mf4_t vs2,
		    vint8mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint8mf4_t
test11_vabsmax_tumu (vbool32_t mask, vuint8mf4_t vd, vint8mf4_t vs2,
		     vint8mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint8mf2_t
test12_vabsmax (vint8mf2_t vs2, vint8mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint8mf2_t
test13_vabsmax_tu (vuint8mf2_t vd, vint8mf2_t vs2, vint8mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint8mf2_t
test14_vabsmax (vbool16_t mask, vint8mf2_t vs2, vint8mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint8mf2_t
test15_vabsmax_mu (vbool16_t mask, vuint8mf2_t vd, vint8mf2_t vs2,
		   vint8mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint8mf2_t
test16_vabsmax_tum (vbool16_t mask, vuint8mf2_t vd, vint8mf2_t vs2,
		    vint8mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint8mf2_t
test17_vabsmax_tumu (vbool16_t mask, vuint8mf2_t vd, vint8mf2_t vs2,
		     vint8mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint8m1_t
test18_vabsmax (vint8m1_t vs2, vint8m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint8m1_t
test19_vabsmax_tu (vuint8m1_t vd, vint8m1_t vs2, vint8m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint8m1_t
test20_vabsmax (vbool8_t mask, vint8m1_t vs2, vint8m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint8m1_t
test21_vabsmax_mu (vbool8_t mask, vuint8m1_t vd, vint8m1_t vs2, vint8m1_t vs1,
		   size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint8m1_t
test22_vabsmax_tum (vbool8_t mask, vuint8m1_t vd, vint8m1_t vs2, vint8m1_t vs1,
		    size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint8m1_t
test23_vabsmax_tumu (vbool8_t mask, vuint8m1_t vd, vint8m1_t vs2, vint8m1_t vs1,
		     size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint8m2_t
test24_vabsmax (vint8m2_t vs2, vint8m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint8m2_t
test25_vabsmax_tu (vuint8m2_t vd, vint8m2_t vs2, vint8m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint8m2_t
test26_vabsmax (vbool4_t mask, vint8m2_t vs2, vint8m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint8m2_t
test27_vabsmax_mu (vbool4_t mask, vuint8m2_t vd, vint8m2_t vs2, vint8m2_t vs1,
		   size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint8m2_t
test28_vabsmax_tum (vbool4_t mask, vuint8m2_t vd, vint8m2_t vs2, vint8m2_t vs1,
		    size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint8m2_t
test29_vabsmax_tumu (vbool4_t mask, vuint8m2_t vd, vint8m2_t vs2, vint8m2_t vs1,
		     size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint8m4_t
test30_vabsmax (vint8m4_t vs2, vint8m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint8m4_t
test31_vabsmax_tu (vuint8m4_t vd, vint8m4_t vs2, vint8m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint8m4_t
test32_vabsmax (vbool2_t mask, vint8m4_t vs2, vint8m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint8m4_t
test33_vabsmax_mu (vbool2_t mask, vuint8m4_t vd, vint8m4_t vs2, vint8m4_t vs1,
		   size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint8m4_t
test34_vabsmax_tum (vbool2_t mask, vuint8m4_t vd, vint8m4_t vs2, vint8m4_t vs1,
		    size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint8m4_t
test35_vabsmax_tumu (vbool2_t mask, vuint8m4_t vd, vint8m4_t vs2, vint8m4_t vs1,
		     size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint8m8_t
test36_vabsmax (vint8m8_t vs2, vint8m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint8m8_t
test37_vabsmax_tu (vuint8m8_t vd, vint8m8_t vs2, vint8m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint8m8_t
test38_vabsmax (vbool1_t mask, vint8m8_t vs2, vint8m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint8m8_t
test39_vabsmax_mu (vbool1_t mask, vuint8m8_t vd, vint8m8_t vs2, vint8m8_t vs1,
		   size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint8m8_t
test40_vabsmax_tum (vbool1_t mask, vuint8m8_t vd, vint8m8_t vs2, vint8m8_t vs1,
		    size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint8m8_t
test41_vabsmax_tumu (vbool1_t mask, vuint8m8_t vd, vint8m8_t vs2, vint8m8_t vs1,
		     size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint16mf4_t
test85_vabsmax (vint16mf4_t vs2, vint16mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint16mf4_t
test86_vabsmax_tu (vuint16mf4_t vd, vint16mf4_t vs2, vint16mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint16mf4_t
test87_vabsmax (vbool64_t mask, vint16mf4_t vs2, vint16mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint16mf4_t
test88_vabsmax_mu (vbool64_t mask, vuint16mf4_t vd, vint16mf4_t vs2,
		   vint16mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint16mf4_t
test89_vabsmax_tum (vbool64_t mask, vuint16mf4_t vd, vint16mf4_t vs2,
		    vint16mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint16mf4_t
test90_vabsmax_tumu (vbool64_t mask, vuint16mf4_t vd, vint16mf4_t vs2,
		     vint16mf4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint16mf2_t
test91_vabsmax (vint16mf2_t vs2, vint16mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint16mf2_t
test92_vabsmax_tu (vuint16mf2_t vd, vint16mf2_t vs2, vint16mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint16mf2_t
test93_vabsmax (vbool32_t mask, vint16mf2_t vs2, vint16mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint16mf2_t
test94_vabsmax_mu (vbool32_t mask, vuint16mf2_t vd, vint16mf2_t vs2,
		   vint16mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint16mf2_t
test95_vabsmax_tum (vbool32_t mask, vuint16mf2_t vd, vint16mf2_t vs2,
		    vint16mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint16mf2_t
test96_vabsmax_tumu (vbool32_t mask, vuint16mf2_t vd, vint16mf2_t vs2,
		     vint16mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint16m1_t
test97_vabsmax (vint16m1_t vs2, vint16m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint16m1_t
test98_vabsmax_tu (vuint16m1_t vd, vint16m1_t vs2, vint16m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint16m1_t
test99_vabsmax (vbool16_t mask, vint16m1_t vs2, vint16m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint16m1_t
test100_vabsmax_mu (vbool16_t mask, vuint16m1_t vd, vint16m1_t vs2,
		    vint16m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint16m1_t
test101_vabsmax_tum (vbool16_t mask, vuint16m1_t vd, vint16m1_t vs2,
		     vint16m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint16m1_t
test102_vabsmax_tumu (vbool16_t mask, vuint16m1_t vd, vint16m1_t vs2,
		      vint16m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint16m2_t
test103_vabsmax (vint16m2_t vs2, vint16m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint16m2_t
test104_vabsmax_tu (vuint16m2_t vd, vint16m2_t vs2, vint16m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint16m2_t
test105_vabsmax (vbool8_t mask, vint16m2_t vs2, vint16m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint16m2_t
test106_vabsmax_mu (vbool8_t mask, vuint16m2_t vd, vint16m2_t vs2,
		    vint16m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint16m2_t
test107_vabsmax_tum (vbool8_t mask, vuint16m2_t vd, vint16m2_t vs2,
		     vint16m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint16m2_t
test108_vabsmax_tumu (vbool8_t mask, vuint16m2_t vd, vint16m2_t vs2,
		      vint16m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint16m4_t
test109_vabsmax (vint16m4_t vs2, vint16m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint16m4_t
test110_vabsmax_tu (vuint16m4_t vd, vint16m4_t vs2, vint16m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint16m4_t
test111_vabsmax (vbool4_t mask, vint16m4_t vs2, vint16m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint16m4_t
test112_vabsmax_mu (vbool4_t mask, vuint16m4_t vd, vint16m4_t vs2,
		    vint16m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint16m4_t
test113_vabsmax_tum (vbool4_t mask, vuint16m4_t vd, vint16m4_t vs2,
		     vint16m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint16m4_t
test114_vabsmax_tumu (vbool4_t mask, vuint16m4_t vd, vint16m4_t vs2,
		      vint16m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint16m8_t
test115_vabsmax (vint16m8_t vs2, vint16m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint16m8_t
test116_vabsmax_tu (vuint16m8_t vd, vint16m8_t vs2, vint16m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint16m8_t
test117_vabsmax (vbool2_t mask, vint16m8_t vs2, vint16m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint16m8_t
test118_vabsmax_mu (vbool2_t mask, vuint16m8_t vd, vint16m8_t vs2,
		    vint16m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint16m8_t
test119_vabsmax_tum (vbool2_t mask, vuint16m8_t vd, vint16m8_t vs2,
		     vint16m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint16m8_t
test120_vabsmax_tumu (vbool2_t mask, vuint16m8_t vd, vint16m8_t vs2,
		      vint16m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint32mf2_t
test158_vabsmax (vint32mf2_t vs2, vint32mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint32mf2_t
test159_vabsmax_tu (vuint32mf2_t vd, vint32mf2_t vs2, vint32mf2_t vs1,
		    size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint32mf2_t
test160_vabsmax (vbool64_t mask, vint32mf2_t vs2, vint32mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint32mf2_t
test161_vabsmax_mu (vbool64_t mask, vuint32mf2_t vd, vint32mf2_t vs2,
		    vint32mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint32mf2_t
test162_vabsmax_tum (vbool64_t mask, vuint32mf2_t vd, vint32mf2_t vs2,
		     vint32mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint32mf2_t
test163_vabsmax_tumu (vbool64_t mask, vuint32mf2_t vd, vint32mf2_t vs2,
		      vint32mf2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint32m1_t
test164_vabsmax (vint32m1_t vs2, vint32m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint32m1_t
test165_vabsmax_tu (vuint32m1_t vd, vint32m1_t vs2, vint32m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint32m1_t
test166_vabsmax (vbool32_t mask, vint32m1_t vs2, vint32m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint32m1_t
test167_vabsmax_mu (vbool32_t mask, vuint32m1_t vd, vint32m1_t vs2,
		    vint32m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint32m1_t
test168_vabsmax_tum (vbool32_t mask, vuint32m1_t vd, vint32m1_t vs2,
		     vint32m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint32m1_t
test169_vabsmax_tumu (vbool32_t mask, vuint32m1_t vd, vint32m1_t vs2,
		      vint32m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint32m2_t
test170_vabsmax (vint32m2_t vs2, vint32m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint32m2_t
test171_vabsmax_tu (vuint32m2_t vd, vint32m2_t vs2, vint32m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint32m2_t
test172_vabsmax (vbool16_t mask, vint32m2_t vs2, vint32m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint32m2_t
test173_vabsmax_mu (vbool16_t mask, vuint32m2_t vd, vint32m2_t vs2,
		    vint32m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint32m2_t
test174_vabsmax_tum (vbool16_t mask, vuint32m2_t vd, vint32m2_t vs2,
		     vint32m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint32m2_t
test175_vabsmax_tumu (vbool16_t mask, vuint32m2_t vd, vint32m2_t vs2,
		      vint32m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint32m4_t
test176_vabsmax (vint32m4_t vs2, vint32m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint32m4_t
test177_vabsmax_tu (vuint32m4_t vd, vint32m4_t vs2, vint32m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint32m4_t
test178_vabsmax (vbool8_t mask, vint32m4_t vs2, vint32m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint32m4_t
test179_vabsmax_mu (vbool8_t mask, vuint32m4_t vd, vint32m4_t vs2,
		    vint32m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint32m4_t
test180_vabsmax_tum (vbool8_t mask, vuint32m4_t vd, vint32m4_t vs2,
		     vint32m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint32m4_t
test181_vabsmax_tumu (vbool8_t mask, vuint32m4_t vd, vint32m4_t vs2,
		      vint32m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint32m8_t
test182_vabsmax (vint32m8_t vs2, vint32m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint32m8_t
test183_vabsmax_tu (vuint32m8_t vd, vint32m8_t vs2, vint32m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint32m8_t
test184_vabsmax (vbool4_t mask, vint32m8_t vs2, vint32m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint32m8_t
test185_vabsmax_mu (vbool4_t mask, vuint32m8_t vd, vint32m8_t vs2,
		    vint32m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint32m8_t
test186_vabsmax_tum (vbool4_t mask, vuint32m8_t vd, vint32m8_t vs2,
		     vint32m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint32m8_t
test187_vabsmax_tumu (vbool4_t mask, vuint32m8_t vd, vint32m8_t vs2,
		      vint32m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint64m1_t
test219_vabsmax (vint64m1_t vs2, vint64m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint64m1_t
test220_vabsmax_tu (vuint64m1_t vd, vint64m1_t vs2, vint64m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint64m1_t
test221_vabsmax (vbool64_t mask, vint64m1_t vs2, vint64m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint64m1_t
test222_vabsmax_mu (vbool64_t mask, vuint64m1_t vd, vint64m1_t vs2,
		    vint64m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint64m1_t
test223_vabsmax_tum (vbool64_t mask, vuint64m1_t vd, vint64m1_t vs2,
		     vint64m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint64m1_t
test224_vabsmax_tumu (vbool64_t mask, vuint64m1_t vd, vint64m1_t vs2,
		      vint64m1_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint64m2_t
test225_vabsmax (vint64m2_t vs2, vint64m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint64m2_t
test226_vabsmax_tu (vuint64m2_t vd, vint64m2_t vs2, vint64m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint64m2_t
test227_vabsmax (vbool32_t mask, vint64m2_t vs2, vint64m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint64m2_t
test228_vabsmax_mu (vbool32_t mask, vuint64m2_t vd, vint64m2_t vs2,
		    vint64m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint64m2_t
test229_vabsmax_tum (vbool32_t mask, vuint64m2_t vd, vint64m2_t vs2,
		     vint64m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint64m2_t
test230_vabsmax_tumu (vbool32_t mask, vuint64m2_t vd, vint64m2_t vs2,
		      vint64m2_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint64m4_t
test231_vabsmax (vint64m4_t vs2, vint64m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint64m4_t
test232_vabsmax_tu (vuint64m4_t vd, vint64m4_t vs2, vint64m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint64m4_t
test233_vabsmax (vbool16_t mask, vint64m4_t vs2, vint64m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint64m4_t
test234_vabsmax_mu (vbool16_t mask, vuint64m4_t vd, vint64m4_t vs2,
		    vint64m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint64m4_t
test235_vabsmax_tum (vbool16_t mask, vuint64m4_t vd, vint64m4_t vs2,
		     vint64m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint64m4_t
test236_vabsmax_tumu (vbool16_t mask, vuint64m4_t vd, vint64m4_t vs2,
		      vint64m4_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

vuint64m8_t
test237_vabsmax (vint64m8_t vs2, vint64m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (vs2, vs1, vl);
}

vuint64m8_t
test238_vabsmax_tu (vuint64m8_t vd, vint64m8_t vs2, vint64m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tu (vd, vs2, vs1, vl);
}

vuint64m8_t
test239_vabsmax (vbool8_t mask, vint64m8_t vs2, vint64m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax (mask, vs2, vs1, vl);
}

vuint64m8_t
test240_vabsmax_mu (vbool8_t mask, vuint64m8_t vd, vint64m8_t vs2,
		    vint64m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_mu (mask, vd, vs2, vs1, vl);
}

vuint64m8_t
test241_vabsmax_tum (vbool8_t mask, vuint64m8_t vd, vint64m8_t vs2,
		     vint64m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tum (mask, vd, vs2, vs1, vl);
}

vuint64m8_t
test242_vabsmax_tumu (vbool8_t mask, vuint64m8_t vd, vint64m8_t vs2,
		      vint64m8_t vs1, size_t vl)
{
  return __riscv_xt_vabsmax_tumu (mask, vd, vs2, vs1, vl);
}

/* { dg-final { scan-assembler-times "xt\\.vabsmax\\.vv\t" 132 } } */
