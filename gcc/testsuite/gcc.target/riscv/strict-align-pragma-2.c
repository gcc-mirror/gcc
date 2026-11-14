/* { dg-do compile } */
/* { dg-options "-mtune=thead-c906 -mstrict-align" } */

#pragma GCC target ("cpu=thead-c906;tune=thead-c906")

int main() {

#if !defined(__riscv_misaligned_avoid)
#error "__riscv_misaligned_avoid is not set"
#endif

  return 0;
}
