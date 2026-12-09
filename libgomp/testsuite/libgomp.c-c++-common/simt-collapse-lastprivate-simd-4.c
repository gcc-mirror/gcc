/* The loops of simt-collapse-lastprivate-4.c in the default offload mode, simd
   on GCN: they must get no SIMT region, and compute the same results.  */

/* { dg-do run } */
/* { dg-skip-if "tests the default offload mode" { *-*-* } { "--param=offload-gpu-mode=simt*" } { "" } } */
/* { dg-additional-options "-O2" } */
/* { dg-additional-options "-foffload-options=-fdump-tree-optimized" { target offload_target_amdgcn } } */
/* { dg-additional-options "-foffload-options=nvptx-none=-latomic" { target offload_target_nvptx } } */

#include "simt-collapse-lastprivate-4.c"

/* { dg-final { only_for_offload_target amdgcn-amdhsa scan-offload-tree-dump-not "GOMP_SIMT_ENTER" "optimized" { target { offload_target_amdgcn && lp64 } } } } */
