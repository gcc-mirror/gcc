/* { dg-do compile } */
/* { dg-options "-mtune=rocket" } */

#pragma GCC target ("cpu=thead-c906;tune=thead-c906")

int main() {

#if !defined(__riscv_misaligned_fast)
#error "__riscv_misaligned_fast is not set"
#endif

#if defined(__riscv_misaligned_avoid)
#error "__riscv_misaligned_avoid is unexpectedly set"
#endif

  return 0;
}
