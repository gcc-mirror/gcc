/* The loops of simt-collapse-lastprivate-1.c in composite form,
   target teams distribute parallel for simd, without t_udown3.  */

/* { dg-do run } */
/* { dg-xfail-run-if "SIMT region reuses a lane id computed before its entry, and reads vector registers written before its entry" { offload_device_gcn } } */
/* { dg-additional-options "-O2" } */
/* { dg-additional-options "--param=offload-gpu-mode=simt-directed" { target offload_target_amdgcn } } */
/* { dg-additional-options "-foffload-options=-fdump-tree-optimized" { target { offload_target_amdgcn || offload_target_nvptx } } } */

#define COMPOSITE
#include "simt-collapse-lastprivate-1.c"

/* { dg-final { scan-offload-tree-dump-times "GOMP_SIMT_ENTER" 11 "optimized" { target { offload_target_amdgcn || offload_target_nvptx } } } } */
