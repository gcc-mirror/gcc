/* PR target/130158 */
/* { dg-do compile { target { *-*-linux* && lp64 } } } */
/* { dg-options "-O2 -mabi=sysv -msse2 -masm=att -fcall-used-rsi -fcall-used-xmm6" } */

/* The options apply to a function with the other ABI too, so it saves
   only %rdi and %xmm7.  */

__attribute__((ms_abi)) void
foo (void)
{
  __asm__ volatile ("" : : : "rsi", "rdi", "xmm6", "xmm7");
}

/* { dg-final { scan-assembler "%rdi" } } */
/* { dg-final { scan-assembler "%xmm7" } } */
/* { dg-final { scan-assembler-not "%rsi" } } */
/* { dg-final { scan-assembler-not "%xmm6" } } */
