/* { dg-do compile } */
/* { dg-options "-O2 -fomit-frame-pointer" } */
/* { dg-additional-options "-mregparm=1 -fno-pie" { target ia32 } } */
/* Keep labels and directives ('.cfi_startproc', '.cfi_endproc').  */
/* { dg-final { check-function-bodies "**" "*#" "" { target { ! *-*-darwin* } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target { *-*-darwin* && lp64 } } {^\t?\.} } } */

/*
**foo:
**.LFB0:
**	.cfi_startproc
**	imull	\$123, %e(di|ax), %eax
**	addl	bar(|\(%rip\)), %eax
**	ret
**	.cfi_endproc
**...
*#

* Darwin indirects the extern
*Mfoo:
*M	movq	_bar@GOTPCREL\(%rip\), %rdx
*M	imull	\$123, %edi, %eax
*M	addl	\(%rdx\), %eax
*M	ret
*M...
*/

extern volatile int bar;

int
foo (int z)
{
  z *= 123;
  return bar + z;
}
