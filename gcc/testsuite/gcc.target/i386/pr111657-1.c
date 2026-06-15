/* { dg-do assemble } */
/* { dg-options "-O2 -mno-sse -mtune=generic -save-temps -fno-pie" } */
/* { dg-final { check-function-bodies "**" "*#" "" { target { lp64 && { ! *-*-darwin* } } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target { lp64 && *-*-darwin* } } {^\t?\.} } } */

/*
**bar:
**...
**.L[0-9]+:
**	movl	%eax, %edx
**	addl	\$32, %eax
**	movq	%gs:m\(%rdx\), %r9
**	movq	%gs:m\+8\(%rdx\), %r8
**	movq	%gs:m\+16\(%rdx\), %rsi
**	movq	%gs:m\+24\(%rdx\), %rcx
**	movq	%r9, \(%rdi,%rdx\)
**	movq	%r8, 8\(%rdi,%rdx\)
**	movq	%rsi, 16\(%rdi,%rdx\)
**	movq	%rcx, 24\(%rdi,%rdx\)
**	cmpl	\$224, %eax
**	jb	.L[0-9]+
**...
*#

* Darwin caches the address of m in rax.
*Mbar:
*M...
*ML[0-9]+:
*M	movl	%edx, %ecx
*M	addl	\$32, %edx
*M	movq	%gs:\(%rax,%rcx\), %r10
*M	movq	%gs:8\(%rax,%rcx\), %r9
*M	movq	%gs:16\(%rax,%rcx\), %r8
*M	movq	%gs:24\(%rax,%rcx\), %rsi
*M	movq	%r10, \(%rdi,%rcx\)
*M	movq	%r9, 8\(%rdi,%rcx\)
*M	movq	%r8, 16\(%rdi,%rcx\)
*M	movq	%rsi, 24\(%rdi,%rcx\)
*M	cmpl	\$224, %edx
*M	jb	L[0-9]+
*M...
*/

typedef unsigned long uword __attribute__ ((mode (word)));

struct a { uword arr[30]; };

__seg_gs struct a m;
void bar (struct a *dst) { *dst = m; }

/* { dg-final { scan-assembler-not "rep movs" } } */
