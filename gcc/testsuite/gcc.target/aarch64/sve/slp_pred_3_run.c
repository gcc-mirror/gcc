/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable" } */
#include "slp_pred_harness.h"
#include "slp_pred_3.c"

HARNESS (16)
