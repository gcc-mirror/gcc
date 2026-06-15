/* { dg-do compile } */
/* { dg-options "-O2 -mno-avx -msse2 -mtune=generic -fno-pie" } */
/* Keep labels and directives ('.cfi_startproc', '.cfi_endproc').  */
/* { dg-final { check-function-bodies "**" "*#" "" { target { lp64 && { ! *-*-darwin* } } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target { lp64 && *-*-darwin* } } {^\t?\.} } } */

/*
**foo:
**.LFB0:
**	.cfi_startproc
**	movl	a\+3\(%rip\), %eax
**	movl	%eax, a\(%rip\)
**	movzbl	a\+7\(%rip\), %eax
**	movb	%al, a\+4\(%rip\)
**	ret
**	.cfi_endproc
**...
*#

*Mfoo:
*M	movl	3\+_a\(%rip\), %eax
*M	movl	%eax, _a\(%rip\)
*M	movzbl	7\+_a\(%rip\), %eax
*M	movb	%al, 4\+_a\(%rip\)
*M	ret
*M...
*/

char a[8] = "12345678";

void
foo (void)
{
  __builtin_memmove (a, a + 3, sizeof a - 3);
}
