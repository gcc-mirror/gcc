/* { dg-do compile } */
/* { dg-skip-if "-march given" { *-*-* } { "-march=*" } } */
/* { dg-options "-mcpu=xt-c9071t-rv32 -mabi=ilp32" } */

#if !((__riscv_xlen == 32)		\
      && defined(__riscv_mul)		\
      && defined(__riscv_atomic)	\
      && defined(__riscv_compressed)	\
      && !defined(__riscv_flen)		\
      && defined(__riscv_zicntr)	\
      && defined(__riscv_zihpm)		\
      && defined(__riscv_zicbom)	\
      && defined(__riscv_zba)		\
      && defined(__riscv_zbc)		\
      && defined(__riscv_sstc)		\
      && defined(__riscv_svpbmt)	\
      && defined(__riscv_zcb)		\
      && defined(__riscv_sscofpmf)	\
      && defined(__riscv_zicond)	\
      && defined(__riscv_zawrs)		\
      && !defined(__riscv_v)		\
      && defined(__riscv_xtheadba)	\
      && defined(__riscv_xtheadmac)	\
      && defined(__riscv_xtheadmempair)	\
      && defined(__riscv_xtheadsync))
#error "unexpected arch"
#endif

int main ()
{
  return 0;
}
