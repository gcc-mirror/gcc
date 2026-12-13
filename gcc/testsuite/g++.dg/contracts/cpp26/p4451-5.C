// P4451R2 - Early Adoption of an Always-Enforced Label
// { dg-do compile { target c++26 } }
// { dg-options "-fcontract-evaluation-semantic=quick_enforce -fdump-tree-gimple" }
// { dg-final { scan-tree-dump-times "__tu_terminate_wrapper" 10 "gimple" } }

#include "p4451-1.C"
