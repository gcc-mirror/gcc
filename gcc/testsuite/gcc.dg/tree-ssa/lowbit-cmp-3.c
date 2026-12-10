/* PR tree-optimization/126626 */
/* { dg-do compile } */
/* { dg-options "-O2 -fsanitize=signed-integer-overflow -fdump-tree-optimized" } */

/* The negation of INT_MIN must still be diagnosed, so it must be kept (as
   an overflow checking operation) and not folded away.  Unsigned types
   cannot overflow and are still folded.  */

_Bool seq0 (int x) { return (x & -x) == 0; }
_Bool seq8 (int x) { return (x & -x) == 8; }
_Bool seq6 (int x) { return (x & -x) == 6; }
_Bool ueq0 (unsigned x) { return (x & -x) == 0; }
_Bool ueq8 (unsigned x) { return (x & -x) == 8; }

/* { dg-final { scan-tree-dump-times "\\.UBSAN_CHECK_SUB" 3 "optimized" } } */
/* { dg-final { scan-tree-dump-times " & 15;" 1 "optimized" } } */
