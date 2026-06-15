/* { dg-do compile } */
/* { dg-options "-O2 -fomit-frame-pointer" } */
/* { dg-additional-options "-fno-pie" { target ia32 } } */
/* { dg-final { check-function-bodies "**" "*#" "" { target { ! *-*-darwin* } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target { *-*-darwin* && lp64 } } {^\t?\.} } } */

/*
**foo:
**.LFB0:
**	.cfi_startproc
**	movl	bar(|\(%rip\)), %eax
**	movl	bar(|\(%rip\)), %eax
**	imull	\$123, %eax, %edx
**	movl	%edx, bar(|\(%rip\))
**...
**	barrier
**...
**	movl	bar(|\(%rip\)), %edx
**	addl	%edx, %eax
**	subl	%eax, bar(|\(%rip\))
**	ret
**	.cfi_endproc
**...
*#
* Darwin indirects extern accesses
*Mfoo:
*M	movq	_bar@GOTPCREL\(%rip\), %rax
*M	movl	\(%rax\), %edx
*M	movl	\(%rax\), %edx
*M	imull	\$123, %edx, %ecx
*M	movl	%ecx, \(%rax\)
*M...
*M	barrier
*M...
*M	movl	\(%rax\), %ecx
*M	addl	%ecx, %edx
*M	subl	%edx, \(%rax\)
*M	ret
*M...
*/

extern volatile int bar;

void
foo (void)
{
  int h = bar;
  int r = bar;
  bar = r * 123;
  asm volatile ("barrier" ::: "memory");
  int p = bar;
  p = p + r;
  bar -= p;
}
