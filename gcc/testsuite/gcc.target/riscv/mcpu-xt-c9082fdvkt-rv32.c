/* { dg-do compile } */
/* { dg-skip-if "-march given" { *-*-* } { "-march=*" } } */
/* { dg-options "-mcpu=xt-c9082fdvkt-rv32 -mabi=ilp32d" } */

#if !((__riscv_xlen == 32)		\
      && defined(__riscv_mul)		\
      && defined(__riscv_atomic)	\
      && defined(__riscv_compressed)	\
      && (__riscv_flen == 64)		\
      && defined(__riscv_zicntr)	\
      && defined(__riscv_zihpm)		\
      && defined(__riscv_zfh)		\
      && defined(__riscv_zfbfmin)	\
      && defined(__riscv_zcf)		\
      && defined(__riscv_zcb)		\
      && defined(__riscv_smaia)		\
      && defined(__riscv_smcsrind)	\
      && defined(__riscv_ssaia)		\
      && defined(__riscv_sscsrind)	\
      && defined(__riscv_sscofpmf)	\
      && defined(__riscv_svvptc)	\
      && defined(__riscv_zicbom)	\
      && defined(__riscv_zba)		\
      && defined(__riscv_zbc)		\
      && defined(__riscv_sstc)		\
      && defined(__riscv_svpbmt)	\
      && defined(__riscv_v)		\
      && defined(__riscv_zvfh)		\
      && defined(__riscv_zvfhmin)	\
      && defined(__riscv_zvfbfmin)	\
      && defined(__riscv_zvfbfwma)	\
      && (__riscv_v_min_vlen == 128)	\
      && defined(__riscv_zvbb)		\
      && defined(__riscv_zvknc)		\
      && defined(__riscv_zvkng)		\
      && defined(__riscv_zvknhb)	\
      && defined(__riscv_zvksc)		\
      && defined(__riscv_zvksg)		\
      && defined(__riscv_xtheadba)	\
      && defined(__riscv_xtheadmac)	\
      && defined(__riscv_xtheadmempair)	\
      && defined(__riscv_xtheadsync)	\
      && defined(__riscv_xtheadfmemidx)	\
      && defined(__riscv_xtheadfmv))
#error "unexpected arch"
#endif

int main ()
{
  return 0;
}
