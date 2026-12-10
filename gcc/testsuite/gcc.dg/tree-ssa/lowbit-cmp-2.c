/* PR tree-optimization/126626 */
/* { dg-do compile } */
/* { dg-options "-O2 -ftrapv -fdump-tree-optimized" } */

/* With -ftrapv the negation of a signed value can trap, so it must be
   kept.  Unsigned types never trap and are still folded.  */

_Bool seq0 (int x) { return (x & -x) == 0; }
_Bool seq8 (int x) { return (x & -x) == 8; }
_Bool seq6 (int x) { return (x & -x) == 6; }
_Bool ueq0 (unsigned x) { return (x & -x) == 0; }
_Bool ueq8 (unsigned x) { return (x & -x) == 8; }

/* { dg-final { scan-tree-dump-times " = -x_\[0-9\]+\\(D\\);" 3 "optimized" } } */
/* { dg-final { scan-tree-dump-times " & 15;" 1 "optimized" } } */
