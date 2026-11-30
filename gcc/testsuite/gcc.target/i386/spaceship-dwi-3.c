/* Signed long long three-way comparison on 32-bit, where DImode is a
   double-word, should expand to a branchless cmp/sbb/setl sequence in
   each direction instead of compare-and-branch.  */
/* { dg-do compile { target ia32 } } */
/* { dg-options "-O2 -fdump-tree-widening_mul" } */

typedef long long S;

/* Result used as an integer value: one .SPACESHIP each.  */
int val1 (S a, S b) { return a < b ? -1 : a > b ? 1 : 0; }
int val2 (S a, S b) { if (a == b) return 0; if (a < b) return -1; return 1; }
int val3 (S a, S b) { return a == b ? 0 : a < b ? -1 : 1; }

/* Result only used in a comparison: no .SPACESHIP, folds to a < b / a > b.  */
int cmp1 (S a, S b) { return (a < b ? -1 : a > b ? 1 : 0) < 0; }
int cmp2 (S a, S b) { return (a < b ? -1 : a > b ? 1 : 0) > 0; }

/* { dg-final { scan-tree-dump-times {\.SPACESHIP \([^,]+, [^,]+, -1\)} 3 "widening_mul" } } */
/* { dg-final { scan-assembler-times {\tsbbl\t} 8 } } */
/* { dg-final { scan-assembler-times {\tset(?:zu)?l\t} 8 } } */
/* { dg-final { scan-assembler-not {\tset(?:zu)?[gb]\t} } } */
/* { dg-final { scan-assembler-not {\tj[a-z]+\t} } } */
