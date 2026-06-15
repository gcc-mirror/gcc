/* { dg-do compile } */
/* { dg-options "-O2 -fomit-frame-pointer -fno-fuse-ops-with-volatile-access" } */
/* { dg-additional-options "-fno-pie" { target ia32 } } */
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
**	movl	bar(|\(%rip\)), %ecx
**	movl	bar(|\(%rip\)), %edx
**	addl	%ecx, %eax
**	subl	%edx, %eax
**	ret
**	.cfi_endproc
**...
*#

* Darwin indirects extern accesses
*Mfoo:
*M	movq	_bar@GOTPCREL\(%rip\), %rdx
*M	movl	\(%rdx\), %eax
*M	movl	\(%rdx\), %eax
*M...
*M	barrier
*M...
*M	movl	\(%rdx\), %ecx
*M	movl	\(%rdx\), %edx
*M	addl	%ecx, %eax
*M	subl	%edx, %eax
*M	ret
*M...
*/

#include "pr122343-4a.c"
