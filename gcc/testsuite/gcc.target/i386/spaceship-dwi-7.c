/* Signed __int128 <=> against a constant whose low half is 0 or -1: the
   compare in the direction that cannot borrow from the low half collapses
   to a single-word compare of the high halves, so only one cmp/sbb pair
   per function remains.  */
/* { dg-do compile { target int128 } } */
/* { dg-options "-O2 -fdump-tree-widening_mul" } */

typedef __int128 S;

/* a < 0 is hi(a) < 0: the second compare is a lone testq, read with sets.  */
int f0 (S a) { return a < 0 ? -1 : a > 0 ? 1 : 0; }
/* a > -1 is hi(a) > -1: the first compare is a lone cmpq $-1.  */
int fm1 (S a) { return a < -1 ? -1 : a > -1 ? 1 : 0; }

/* { dg-final { scan-tree-dump-times {\.SPACESHIP \([^,]+, [^,]+, -1\)} 2 "widening_mul" } } */
/* { dg-final { scan-assembler-times {\tsbbq\t} 2 } } */
/* { dg-final { scan-assembler-times {\tset(?:zu)?l\t} 2 } } */
/* { dg-final { scan-assembler-times {\tset(?:zu)?s\t} 1 } } */
/* { dg-final { scan-assembler-times {\tset(?:zu)?g\t} 1 } } */
/* { dg-final { scan-assembler-not {\tj[a-z]+\t} } } */
