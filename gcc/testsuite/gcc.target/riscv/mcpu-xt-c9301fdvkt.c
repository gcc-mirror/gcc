/* { dg-do compile } */
/* { dg-skip-if "-march given" { *-*-* } { "-march=*" } } */
/* { dg-options "-mcpu=xt-c9301fdvkt -mabi=lp64d" } */

#if !((__riscv_xlen == 64)		\
      && defined(__riscv_mul)		\
      && defined(__riscv_atomic)	\
      && defined(__riscv_compressed)	\
      && (__riscv_flen == 64)		\
      && defined(__riscv_zicntr)	\
      && defined(__riscv_zihpm)		\
      && defined(__riscv_zfh)		\
      && defined(__riscv_zicbom)	\
      && defined(__riscv_zba)		\
      && defined(__riscv_zbc)		\
      && defined(__riscv_sstc)		\
      && defined(__riscv_svpbmt)	\
      && defined(__riscv_zcb)		\
      && defined(__riscv_sscofpmf)	\
      && defined(__riscv_zicond)	\
      && defined(__riscv_zawrs)		\
      && defined(__riscv_zimop)		\
      && defined(__riscv_zcmop)		\
      && defined(__riscv_h)		\
      && defined(__riscv_ziccamoc)	\
      && defined(__riscv_zabha)		\
      && defined(__riscv_zacas)		\
      && defined(__riscv_zalasr)	\
      && defined(__riscv_zama16b)	\
      && defined(__riscv_smctr)		\
      && defined(__riscv_ssctr)		\
      && defined(__riscv_sdext)		\
      && defined(__riscv_sdtrig)	\
      && defined(__riscv_smdbltrp)	\
      && defined(__riscv_v)		\
      && defined(__riscv_zvfh)		\
      && defined(__riscv_zvfhmin)	\
      && defined(__riscv_zvfbfmin)	\
      && defined(__riscv_zvfbfwma)	\
      && (__riscv_v_min_vlen == 256)	\
      && defined(__riscv_zvknc)		\
      && defined(__riscv_zvkng)		\
      && defined(__riscv_zvknha)	\
      && defined(__riscv_zvksc)		\
      && defined(__riscv_zvksg)		\
      && defined(__riscv_xxtvarith)	\
      && defined(__riscv_xxtvcoder))
#error "unexpected arch"
#endif

int main ()
{
  return 0;
}
