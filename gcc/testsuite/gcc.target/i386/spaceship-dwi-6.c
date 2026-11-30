/* PR target/128327 */
/* Check double-word <=> on tunings that zero-extend with AND
   (TARGET_ZERO_EXTEND_WITH_AND), where the setcc result cannot be
   extended with a plain (zero_extend:SI (reg:QI)).  */
/* { dg-do compile { target ia32 } } */
/* { dg-options "-O2 -march=i486" } */

int f (long long a, long long b) { return a < b ? -1 : a > b ? 1 : 0; }
int g (unsigned long long a, unsigned long long b)
{ return a < b ? -1 : a > b ? 1 : 0; }

/* Branch-free: both signed compares are read with setl and the unsigned
   ones with setc.  Whether combine folds the last setc into an sbb $0
   is not checked here; the AND clobbers the flags.  */
/* { dg-final { scan-assembler-times {\tsetl\t} 2 } } */
/* { dg-final { scan-assembler {\tset[cb]\t} } } */
/* { dg-final { scan-assembler-not {\tj[^m]} } } */
