/* { dg-do compile } */
/* { dg-options "-O2 -fomit-frame-pointer" } */
/* { dg-additional-options "-fno-pie" { target ia32 } } */
/* { dg-add-options check_function_bodies } */
/* { dg-final { check-function-bodies "**" "*#" "" { target { ! *-*-darwin* } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target *-*-darwin* } {^\t?\.} } } */

/*
**foo:
**.LFB0:
**	.cfi_startproc
**	movl	bar1(|\(%rip\)), %eax
**	addl	bar2(|\(%rip\)), %eax
**	ret
**	.cfi_endproc
**...
*#

* Darwin indirects accesses to externs.
*Mfoo:
*M	movq	_bar1@GOTPCREL\(%rip\), %rax
*M	movq	_bar2@GOTPCREL\(%rip\), %rdx
*M	movl	\(%rax\), %eax
*M	addl	\(%rdx\), %eax
*M	ret
*M...
*/

extern volatile int bar1, bar2;

int
foo (void)
{
  return bar1 + bar2;
}
