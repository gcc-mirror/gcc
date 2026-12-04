/* { dg-do preprocess { target rv64 } } */
/* { dg-options "-march=rv64g_zicsr2p1 -mabi=lp64d" } */

#if __riscv_zicsr != 2001000
#error explicit Zicsr version lost
#endif
