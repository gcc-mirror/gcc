/* { dg-do preprocess } */
/* { dg-options "-march=rva22s64 -mabi=lp64d" } */

#if __riscv_ss != 1012000
#error RVA22S64 requires Ss1p12
#endif

#if !defined (__riscv_b) || !defined (__riscv_za64rs) \
    || !defined (__riscv_zihpm) || !defined (__riscv_zifencei) \
    || !defined (__riscv_ssccptr) \
    || !defined (__riscv_sscounterenw) || !defined (__riscv_sstvala) \
    || !defined (__riscv_sstvecd) || !defined (__riscv_svade) \
    || !defined (__riscv_svbare) || !defined (__riscv_svinval) \
    || !defined (__riscv_svpbmt)
#error Missing mandatory RVA22S64 extension
#endif

#if defined (__riscv_ssu64xl) || defined (__riscv_sstc) || defined (__riscv_v)
#error Unexpected extension in RVA22S64
#endif
