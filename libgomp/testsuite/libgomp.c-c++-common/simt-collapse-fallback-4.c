/* The loops of simt-collapse-fallback-1.c, compiled with -g: debug markers
   in the loop bodies must not change which loops take the fallback.  */

/* { dg-do run } */
/* { dg-additional-options "-O2 -g -fdump-tree-omplower-details" } */
/* { dg-xfail-if "--param=offload-gpu-mode=simt-directed needs the amdgcn SIMT series" { offload_target_amdgcn } } */
/* { dg-additional-options "--param=offload-gpu-mode=simt-directed" { target offload_target_amdgcn } } */

#include "simt-collapse-fallback-1.c"

/* { dg-final { scan-tree-dump-times "collapsed loop cannot take the SIMT path: iteration variable value stored to memory" 7 "omplower" { target { offload_target_amdgcn || offload_target_nvptx } } } } */
/* { dg-final { scan-tree-dump-times "collapsed loop cannot take the SIMT path" 27 "omplower" { target { offload_target_amdgcn || offload_target_nvptx } } } } */
/* { dg-final { scan-tree-dump-not "_simt_" "omplower" { target { offload_target_amdgcn || offload_target_nvptx } } } } */
