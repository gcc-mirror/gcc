// { dg-do compile }
// { dg-options "-O2 -march=z13 -fno-tree-ccp" }

// Ensure there are no stale EH edges after builtin folding which may be
// uncovered if CCP is disabled.

#include "vec_perm-1.C"
