/* { dg-do compile } */
/* { dg-options "-O2 -fomit-frame-pointer -fno-fuse-ops-with-volatile-access" } */
/* { dg-additional-options "-fno-pie" { target ia32 } } */
/* { dg-final { check-function-bodies "**" "*#" "" { target { ! *-*-darwin* } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target *-*-darwin* } {^\t?\.} } } */

/*
**foo:
**.LFB0:
**	.cfi_startproc
**	movl	bar1(|\(%rip\)), %eax
**	movl	bar2(|\(%rip\)), %edx
**	addl	%edx, %eax
**	ret
**	.cfi_endproc
**...
*#
*
* Darwin indirects accesses to externs.
*Mfoo:
*M	movq	_bar1@GOTPCREL\(%rip\), %rax
*M	movq	_bar2@GOTPCREL\(%rip\), %rdx
*M	movl	\(%rax\), %eax
*M	movl	\(%rdx\), %edx
*M	addl	%edx, %eax
*M	ret
*M...
*/

#include "pr122343-2a.c"
