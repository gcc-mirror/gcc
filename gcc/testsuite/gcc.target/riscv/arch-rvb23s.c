/* { dg-do compile } */
/* { dg-options "-march=rvb23s64 -mabi=lp64d -mriscv-attribute" } */

#if __riscv_ss != 1013000
#error RVB23S64 requires Ss1p13
#endif

void
foo (void)
{
}

/*
   { dg-final { set arch rv64i2p1_m2p0_a2p1_f2p2_d2p2_c2p0_b1p0_zic64b1p0 } }
   { dg-final { append arch _zicbom1p0_zicbop1p0_zicboz1p0_ziccamoa1p0 } }
   { dg-final { append arch _ziccif1p0_zicclsm1p0_ziccrse1p0_zicntr2p0 } }
   { dg-final { append arch _zicond1p0_zicsr2p0_zifencei2p0_zihintntl1p0 } }
   { dg-final { append arch _zihintpause2p0_zihpm2p0_zimop1p0_zmmul1p0 } }
   { dg-final { append arch _za64rs1p0_zaamo1p0_zalrsc1p0_zawrs1p0_zfa1p0 } }
   { dg-final { append arch _zca1p0_zcb1p0_zcd1p0_zcmop1p0_zba1p0_zbb1p0 } }
   { dg-final { append arch _zbs1p0_zkt1p0_ss1p13_ssccptr1p0_sscofpmf1p0 } }
   { dg-final { append arch _sscounterenw1p0_sstc1p0_sstvala1p0_sstvecd1p0 } }
   { dg-final { append arch _ssu64xl1p0_svade1p0_svbare1p0_svinval1p0 } }
   { dg-final { append arch _svnapot1p0_svpbmt1p0 } }
   { dg-final { scan-assembler-times "\\.attribute arch, \"$arch\"" 1 } }
*/
