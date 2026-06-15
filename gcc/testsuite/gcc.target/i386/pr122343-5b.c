/* { dg-do compile } */
/* { dg-options "-O2 -mtune=generic -fomit-frame-pointer -fno-fuse-ops-with-volatile-access" } */
/* { dg-additional-options "-mregparm=1 -fno-pie" { target ia32 } } */
/* { dg-final { check-function-bodies "**" "*#" "" { target { ! *-*-darwin* } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target { *-*-darwin* && lp64 } } {^\t?\.} } } */

/*
**foo:
**.LFB0:
**	.cfi_startproc
**	imull	\$123, %e(di|ax), %e(di|ax)
**	movl	bar(|\(%rip\)), %e(dx|ax)
**	addl	%e(dx|ax), %e(di|ax)
**	movl	%e(di|ax), bar(|\(%rip\))
**	ret
**	.cfi_endproc
**...
*#

* Darwin indirects extern accesses
*Mfoo:
*M	movq	_bar@GOTPCREL\(%rip\), %rax
*M	imull	\$123, %edi, %edi
*M	movl	\(%rax\), %edx
*M	addl	%edx, %edi
*M	movl	%edi, \(%rax\)
*M	ret
*M...
*/

#include "pr122343-5a.c"
