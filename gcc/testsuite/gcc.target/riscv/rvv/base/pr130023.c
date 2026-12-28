/* PR target/130023 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gc_zve32f_zvfbfmin_zvfhmin_zvl64b -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -march=rv64gc_zve32f_zvfbfmin_zvfhmin_zvl64b -mabi=lp64d" { target rv64 } } */

#include "riscv_vector.h"

/* Zvl64b provides enough space for one element, but ELEN is still 32.  */
void f1 (vfloat16mf4_t x) {} /* { dg-error {argument type 'vfloat16mf4_t' requires an ELEN of at least 64 bits} } */
void f2 (vfloat32mf2_t x) {} /* { dg-error {argument type 'vfloat32mf2_t' requires an ELEN of at least 64 bits} } */
void f3 (vbfloat16mf4_t x) {} /* { dg-error {argument type 'vbfloat16mf4_t' requires an ELEN of at least 64 bits} } */

/* The restriction applies to each field of a tuple.  */
void f4 (vint32mf2x2_t x) {} /* { dg-error {argument type 'vint32mf2x2_t' requires an ELEN of at least 64 bits} } */
void f5 (vbfloat16mf4x2_t x) {} /* { dg-error {argument type 'vbfloat16mf4x2_t' requires an ELEN of at least 64 bits} } */

/* These types only require ELEN = 32.  */
void g1 (vint16mf2_t x) {}
void g2 (vbfloat16mf2x2_t x) {}
