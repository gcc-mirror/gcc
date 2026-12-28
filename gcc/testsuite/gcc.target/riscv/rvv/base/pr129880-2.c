/* PR target/129880 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gc_zve32x -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -march=rv64gc_zve32x -mabi=lp64d" { target rv64 } } */

#include "riscv_vector.h"

typedef vint64m1_t data_t;
typedef vbool64_t mask_t;

void f (data_t x) {} /* { dg-error {argument type 'data_t'[^\n]* requires the zve64x, zve64f, zve64d or v ISA extension} } */

void g (mask_t x) {} /* { dg-error {argument type 'mask_t'[^\n]* requires the minimal vector length '64' but '32' is given} } */

/* The minimum VLEN depends on the LMUL of each tuple field.  */
typedef vint32mf2x2_t tuple_t;

void h (tuple_t x) {} /* { dg-error {argument type 'tuple_t'[^\n]* requires the minimal vector length '64' but '32' is given} } */
