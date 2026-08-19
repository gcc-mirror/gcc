/* { dg-do compile } */
/* { dg-options "-std=c++17 -march=rv64imafc_zve32f_zvl256b -mabi=lp64f" } */
#include <riscv_vector.h>
vfloat32m1_t identity(vfloat32m1_t value) { return value; }