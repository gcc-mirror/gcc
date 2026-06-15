/* { dg-do compile } */
/* { dg-options "-O2 -fomit-frame-pointer -fno-pie" } */
/* Keep labels and directives ('.cfi_startproc', '.cfi_endproc').  */
/* { dg-final { check-function-bodies "**" "*#" "" { target { ! *-*-darwin* } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target { *-*-darwin* && lp64 } } {^\t?\.} } } */

/*
**foo:
**.LFB0:
**	.cfi_startproc
**	movl	bar(|\(%rip\)), %eax
**	movl	bar(|\(%rip\)), %eax
**...
**	barrier
**...
**	addl	bar(|\(%rip\)), %eax
**	subl	bar(|\(%rip\)), %eax
**	ret
**	.cfi_endproc
**...
*#

* Darwin indirects the extern.
*Mfoo:
*M	movq	_bar@GOTPCREL\(%rip\), %rdx
*M	movl	\(%rdx\), %eax
*M	movl	\(%rdx\), %eax
*M...
*M	barrier
*M...
*M	addl	\(%rdx\), %eax
*M	subl	\(%rdx\), %eax
*M	ret
*M...
*/

extern volatile int bar;

int
foo (void)
{
  int h = bar;
  int r = bar;
  asm volatile ("barrier" ::: "memory");
  int p = bar;
  p = p + r;
  return p - bar;
}
