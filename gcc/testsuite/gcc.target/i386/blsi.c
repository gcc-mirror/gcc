/* { dg-do compile } */
/* { dg-options "-O2 -march=znver5" } */
void bar ();
int
test(int a)
{
	return a & -a;
}
int
test2(int a)
{
	if (a & -a)
		bar ();
}
int
test3(int a)
{
	int ret = a & -a;
	if (ret)
		bar ();
	return ret;
}
/* test and test3 produce blsi; test2's a & -a is only tested for zero,
   which folds to a != 0, so it needs no blsi.
   Only test and test3 need xor to break the false dependency.  */
/* { dg-final { scan-assembler-times "blsi\[ \\t\]+" 2 } } */
/* { dg-final { scan-assembler-times "xor" 2 } } */
