/* Unsigned long long <=> against a constant whose low half is 0 or -1: the
   compare in the direction that cannot borrow from the low half collapses
   to a single-word compare of the high halves, so only one cmp/sbb pair
   per function remains.  */
/* { dg-do compile { target ia32 } } */
/* { dg-options "-O2 -fdump-tree-widening_mul" } */

typedef unsigned long long U;

/* a < 5 << 32 is hi(a) < 5: the second compare is a lone cmpl $5.  */
int f0 (U a)
{ return a > 0x500000000ULL ? 1 : a < 0x500000000ULL ? -1 : 0; }
/* a > (5 << 32 | ~0U) is hi(a) > 5: the first compare is a lone cmpl $5.  */
int fm1 (U a)
{ return a > 0x5ffffffffULL ? 1 : a < 0x5ffffffffULL ? -1 : 0; }

/* { dg-final { scan-tree-dump-times {\.SPACESHIP \([^,]+, [^,]+, 1\)} 2 "widening_mul" } } */
/* { dg-final { scan-assembler-times {\tsbbl\t(?!\$0,)} 1 } } */
/* { dg-final { scan-assembler-times {\tnegl\t} 1 } } */
/* { dg-final { scan-assembler-times {\tadcl\t} 1 } } */
/* { dg-final { scan-assembler-times {\tcmpl\t\$5, } 2 } } */
/* { dg-final { scan-assembler-times {\tset(?:zu)?a\t} 1 } } */
/* { dg-final { scan-assembler-not {\tj[a-z]+\t} } } */
