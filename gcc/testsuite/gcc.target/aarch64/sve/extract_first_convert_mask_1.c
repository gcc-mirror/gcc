/* { dg-do compile } */
/* { dg-require-effective-target aarch64_little_endian } */
/* { dg-options "-O2 -fgimple -march=armv8-a+sve -msve-vector-bits=128" } */

/* Both data types have four lanes, but their extraction masks have
   different representations.  Keep the conversion before extraction.  */
typedef int v4si __attribute__ ((vector_size (16)));
typedef __SVInt32_t sve4si __attribute__ ((arm_sve_vector_bits (128)));
typedef v4si m4si __attribute__ ((vector_mask));

int __GIMPLE (ssa, startwith ("forwprop1"))
f (sve4si a, v4si b, v4si d)
{
  v4si c;
  m4si m;
  int r;
__BB(2):
  m_4 = b_2(D) < d_3(D);
  c_5 = (v4si) a_1(D);
  r_6 = .EXTRACT_FIRST_ACTIVE (m_4, c_5);
  return r_6;
}
