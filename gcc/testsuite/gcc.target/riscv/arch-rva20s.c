/* { dg-do preprocess } */
/* { dg-options "-march=rva20s64 -mabi=lp64d" } */

#if __riscv_ss != 1011000
#error RVA20S64 requires Ss1p11
#endif

#if !defined (__riscv_za128rs) || !defined (__riscv_zifencei) \
    || !defined (__riscv_ssccptr) || !defined (__riscv_sstvala) \
    || !defined (__riscv_sstvecd) || !defined (__riscv_svade) \
    || !defined (__riscv_svbare)
#error Missing mandatory RVA20S64 extension
#endif

#if defined (__riscv_zihpm) || defined (__riscv_ssu64xl) \
    || defined (__riscv_sscounterenw) || defined (__riscv_svinval) \
    || defined (__riscv_svpbmt)
#error Unexpected extension in RVA20S64
#endif
