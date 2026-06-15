/* { dg-do compile } */
/* { dg-options "-O2 -mno-sse -mtune=generic -mmemset-strategy=unrolled_loop:256:noalign,libcall:-1:noalign" } */
/* { dg-final { check-function-bodies "**" "*#" "" { target { lp64 && { ! *-*-darwin* } } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target { lp64 && *-*-darwin* } } {^\t?\.} } } */

/*
**foo:
**.LFB[0-9]+:
**	.cfi_startproc
**	movq	\$0, 48\(%rdi\)
**	movq	\$0, \(%rdi\)
**	movq	\$0, 8\(%rdi\)
**	movq	\$0, 16\(%rdi\)
**	movq	\$0, 24\(%rdi\)
**	movq	\$0, 32\(%rdi\)
**	movq	\$0, 40\(%rdi\)
**	movq	\$0, 53\(%rdi\)
**	ret
**...
*#

*Mfoo:
*M	movq	\$0, 29\(%rdi\)
*M	movq	\$0, 37\(%rdi\)
*M	movq	\$0, 45\(%rdi\)
*M	movq	\$0, 53\(%rdi\)
*M	movq	\$0, \(%rdi\)
*M	movq	\$0, 8\(%rdi\)
*M	movq	\$0, 16\(%rdi\)
*M	movq	\$0, 24\(%rdi\)
*M	ret
*M...
*/

void
foo (char *dest)
{
  __builtin_memset (dest, 0, 61);
}

/* { dg-final { scan-assembler-not "rep stos" } } */
