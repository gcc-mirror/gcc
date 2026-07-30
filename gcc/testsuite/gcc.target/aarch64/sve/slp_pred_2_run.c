/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=128" } */
#include "slp_pred_harness.h"
#include "slp_pred_2.c"

HARNESS (15)
