/* { dg-do compile } */
/* { dg-options "-march=rv64i_ss -mabi=lp64 -mriscv-attribute" } */

#if __riscv_ss != 1013000
#error Expected supervisor architecture version 1.13
#endif

#if __riscv_zicsr != 2000000
#error Ss requires Zicsr
#endif

/* Zicsr is part of the I 2.0 base ISA.  */
/* { dg-final { scan-assembler {\.attribute arch, "rv64i(2p0|2p1_zicsr2p0)_ss1p13"} } } */
