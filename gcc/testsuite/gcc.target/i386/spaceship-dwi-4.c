/* Unsigned long long three-way comparison on 32-bit, where DImode is a
   double-word, should expand to a branchless cmp/sbb sequence in each
   direction instead of compare-and-branch: setc for a > b, and the a < b
   borrow consumed directly by the final sbb.  */
/* { dg-do compile { target ia32 } } */
/* { dg-options "-O2 -fdump-tree-widening_mul" } */

typedef unsigned long long U;

/* Result used as an integer value: one .SPACESHIP each.  */
int val1 (U a, U b) { return a < b ? -1 : a > b ? 1 : 0; }
int val2 (U a, U b) { if (a == b) return 0; if (a < b) return -1; return 1; }
int val3 (U a, U b) { return a == b ? 0 : a < b ? -1 : 1; }

/* Result only used in a comparison: no .SPACESHIP, folds to a < b / a > b.  */
int cmp1 (U a, U b) { return (a < b ? -1 : a > b ? 1 : 0) < 0; }
int cmp2 (U a, U b) { return (a < b ? -1 : a > b ? 1 : 0) > 0; }

/* { dg-final { scan-tree-dump-times {\.SPACESHIP \([^,]+, [^,]+, 1\)} 3 "widening_mul" } } */
/* { dg-final { scan-assembler-times {\tsbbl\t[^$]} 8 } } */
/* { dg-final { scan-assembler-times {\tsbbl\t\$0,} 3 } } */
/* { dg-final { scan-assembler-times {\tset(?:zu)?[cb]\t} 5 } } */
/* { dg-final { scan-assembler-not {\tset(?:zu)?[lga]\t} } } */
/* { dg-final { scan-assembler-not {\tj[a-z]+\t} } } */
