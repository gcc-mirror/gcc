/* The loops of simt-collapse-fallback-1.c, compiled without any dump or
   -fopt-info option: taking the fallback must not depend on dumping.  */

/* { dg-do run } */
/* { dg-additional-options "-O2" } */
/* { dg-xfail-if "--param=offload-gpu-mode=simt-directed needs the amdgcn SIMT series" { offload_target_amdgcn } } */
/* { dg-additional-options "--param=offload-gpu-mode=simt-directed" { target offload_target_amdgcn } } */

#include "simt-collapse-fallback-1.c"
