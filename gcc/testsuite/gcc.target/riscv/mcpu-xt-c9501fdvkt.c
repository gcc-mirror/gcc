/* { dg-do compile { target { rv64 } } } */
/* { dg-skip-if "-march given" { *-*-* } { "-march=*" } } */
/* { dg-options "-mcpu=xt-c9501fdvkt" } */
/* XuanTie C9501FDVKT => rva23s64_ziccamoc_zicfilp_zicfiss_zmmul_za128rs_
   zabha_zacas_zalasr_zama16b_zfbfmin_zfh_zca_zcd_zbc_zkr_zvfbfmin_zvfbfwma_
   zvfh_zvkb_zvknc_zvkng_zvknha_zvksc_zvksg_zvl256b_sdext_sdtrig_smaia_
   smcdeleg_smcntrpmf_smcsrind_smctr_smdbltrp_smepmp_smmpm_smnpm_smstateen_
   ssaia_ssccfg_sscsrind_ssctr_ssdbltrp_sspm_ssqosid_ssstrict_svadu_svvptc_
   xxtvarith_xxtvcoder */

#if !((__riscv_xlen == 64)		\
      && !defined(__riscv_32e)		\
      && (__riscv_flen == 64)		\
      && defined(__riscv_i)		\
      && defined(__riscv_m)		\
      && defined(__riscv_a)		\
      && defined(__riscv_f)		\
      && defined(__riscv_d)		\
      && defined(__riscv_c)		\
      && defined(__riscv_b)		\
      && defined(__riscv_v)		\
      && defined(__riscv_zic64b)	\
      && defined(__riscv_zicbom)	\
      && defined(__riscv_zicbop)	\
      && defined(__riscv_zicboz)	\
      && defined(__riscv_ziccamoa)	\
      && defined(__riscv_ziccamoc)	\
      && defined(__riscv_ziccif)	\
      && defined(__riscv_zicclsm)	\
      && defined(__riscv_ziccrse)	\
      && defined(__riscv_zicfilp)	\
      && defined(__riscv_zicfiss)	\
      && defined(__riscv_zicntr)	\
      && defined(__riscv_zicond)	\
      && defined(__riscv_zicsr)		\
      && defined(__riscv_zifencei)	\
      && defined(__riscv_zihintntl)	\
      && defined(__riscv_zihintpause)	\
      && defined(__riscv_zihpm)		\
      && defined(__riscv_zimop)		\
      && defined(__riscv_za128rs)	\
      && defined(__riscv_za64rs)	\
      && defined(__riscv_zabha)		\
      && defined(__riscv_zacas)		\
      && defined(__riscv_zalasr)	\
      && defined(__riscv_zama16b)	\
      && defined(__riscv_zawrs)		\
      && defined(__riscv_zfa)		\
      && defined(__riscv_zfbfmin)	\
      && defined(__riscv_zfh)		\
      && defined(__riscv_zfhmin)	\
      && defined(__riscv_zca)		\
      && defined(__riscv_zcb)		\
      && defined(__riscv_zcd)		\
      && defined(__riscv_zcmop)		\
      && defined(__riscv_zba)		\
      && defined(__riscv_zbb)		\
      && defined(__riscv_zbc)		\
      && defined(__riscv_zbs)		\
      && defined(__riscv_zkr)		\
      && defined(__riscv_zkt)		\
      && defined(__riscv_zmmul)		\
      && defined(__riscv_zvbb)		\
      && defined(__riscv_zvbc)		\
      && defined(__riscv_zvfbfmin)	\
      && defined(__riscv_zvfbfwma)	\
      && defined(__riscv_zvfh)		\
      && defined(__riscv_zvfhmin)	\
      && defined(__riscv_zvkb)		\
      && defined(__riscv_zvkg)		\
      && defined(__riscv_zvkn)		\
      && defined(__riscv_zvknc)		\
      && defined(__riscv_zvkned)	\
      && defined(__riscv_zvkng)		\
      && defined(__riscv_zvknha)	\
      && defined(__riscv_zvknhb)	\
      && defined(__riscv_zvks)		\
      && defined(__riscv_zvksc)		\
      && defined(__riscv_zvksed)	\
      && defined(__riscv_zvksg)		\
      && defined(__riscv_zvksh)		\
      && defined(__riscv_zvkt)		\
      && defined(__riscv_zvl256b)	\
      && defined(__riscv_sdext)		\
      && defined(__riscv_sdtrig)	\
      && defined(__riscv_shcounterenw)	\
      && defined(__riscv_shgatpa)	\
      && defined(__riscv_shtvala)	\
      && defined(__riscv_shvsatpa)	\
      && defined(__riscv_shvstvala)	\
      && defined(__riscv_shvstvecd)	\
      && defined(__riscv_smaia)		\
      && defined(__riscv_smcdeleg)	\
      && defined(__riscv_smcntrpmf)	\
      && defined(__riscv_smcsrind)	\
      && defined(__riscv_smctr)		\
      && defined(__riscv_smdbltrp)	\
      && defined(__riscv_smepmp)	\
      && defined(__riscv_smmpm)		\
      && defined(__riscv_smnpm)		\
      && defined(__riscv_smstateen)	\
      && defined(__riscv_ssaia)		\
      && defined(__riscv_ssccfg)	\
      && defined(__riscv_ssccptr)	\
      && defined(__riscv_sscofpmf)	\
      && defined(__riscv_sscounterenw)	\
      && defined(__riscv_sscsrind)	\
      && defined(__riscv_ssctr)		\
      && defined(__riscv_ssdbltrp)	\
      && defined(__riscv_ssnpm)		\
      && defined(__riscv_sspm)		\
      && defined(__riscv_ssqosid)	\
      && defined(__riscv_ssstateen)	\
      && defined(__riscv_ssstrict)	\
      && defined(__riscv_sstc)		\
      && defined(__riscv_sstvala)	\
      && defined(__riscv_sstvecd)	\
      && defined(__riscv_ssu64xl)	\
      && defined(__riscv_supm)		\
      && defined(__riscv_svade)		\
      && defined(__riscv_svadu)		\
      && defined(__riscv_svbare)	\
      && defined(__riscv_svinval)	\
      && defined(__riscv_svnapot)	\
      && defined(__riscv_svpbmt)	\
      && defined(__riscv_svvptc)	\
      && defined(__riscv_xxtvarith)	\
      && defined(__riscv_xxtvcoder))
#error "unexpected arch"
#endif

int main()
{
  return 0;
}
