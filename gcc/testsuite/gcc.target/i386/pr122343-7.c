/* { dg-do compile } */
/* { dg-options "-O2 -fomit-frame-pointer" } */
/* { dg-additional-options "-fno-pie" { target ia32 } } */
/* { dg-final { check-function-bodies "**" "*#" "" { target { ! *-*-darwin* } } {^\t?\.} } } */
/* { dg-final { check-function-bodies "*M" "" "" { target { *-*-darwin* && lp64 } } {^\t?\.} } } */

/*
**test:
**.LFB0:
**	.cfi_startproc
**	movzbl	u8(|\(%rip\)), %eax
**	addb	%al, u8(|\(%rip\))
**	movzbl	u8(|\(%rip\)), %eax
**	subb	u8(|\(%rip\)), %al
**	movb	%al, u8(|\(%rip\))
**	ret
**	.cfi_endproc
**...
*#

*Mtest:
*M	movq	_u8@GOTPCREL\(%rip\), %rax
*M	movzbl	\(%rax\), %edx
*M	addb	%dl, \(%rax\)
*M	movzbl	\(%rax\), %edx
*M	subb	\(%rax\), %dl
*M	movb	%dl, \(%rax\)
*M	ret
*M...
*/

extern volatile unsigned char u8;

void
test (void)
{
  u8 = u8 + u8;
  u8 = u8 - u8;
}
