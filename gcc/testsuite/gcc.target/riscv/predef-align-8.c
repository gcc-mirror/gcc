/* { dg-do compile } */
/* { dg-options "-mcpu=thead-c906 -mtune=rocket" } */

int main() {

/* -mtune does not change what -mcpu says about misaligned access.  */
#if !defined(__riscv_misaligned_fast)
#error "__riscv_misaligned_fast is not set"
#endif

#if defined(__riscv_misaligned_avoid) || defined(__riscv_misaligned_slow)
#error "__riscv_misaligned_avoid or __riscv_misaligned_slow is unexpectedly set"
#endif

  return 0;
}
