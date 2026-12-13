// P4451R2 - Early Adoption of an Always-Enforced Label
// { dg-do compile { target c++26 } }
// { dg-options "-fcontract-evaluation-semantic=enforce -fdump-tree-gimple" }
// { dg-final { scan-tree-dump-times "__tu_has_violation \\\(\[^)]*, 3\\\)" 9 "gimple" } }

#include "p4451-1.C"
