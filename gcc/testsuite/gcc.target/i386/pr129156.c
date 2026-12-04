/* PR target/129156 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-skip-if "no red zone and no separate shrink wrapping" { *-*-mingw* *-*-cygwin* } } */
/* { dg-options "-O2 -fstack-clash-protection -mtune=generic -fomit-frame-pointer -fno-stack-protector -fdump-rtl-pro_and_epilogue" } */

/* The locals fit in the probe interval, but the 4104 bytes allocated for
   the locals and the two saved registers do not, so the allocation must
   be probed.  %r12 is saved in the red zone before the allocation.  */

void bar (char *);

long
foo (long x)
{
  register long r12 __asm__ ("r12") = x;
  __asm__ volatile ("" : "+r" (r12));
  if (x < 0)
    return r12;

  char buf[4080];
  register long r13 __asm__ ("r13") = x;
  __asm__ volatile ("" : "+r" (r13));
  bar (buf);
  return r12 + r13;
}

/* { dg-final { scan-rtl-dump "The components we wrap separately are \\\[sep 41\\\]" "pro_and_epilogue" } } */
/* { dg-final { scan-assembler "mov\[lq\]\[ \t\]+%r12, -16\\(%\[re\]sp\\)" } } */
/* { dg-final { scan-assembler-times "or\[qlb\]\[ \t\]+\\\$0, \\(%\[re\]sp\\)" 1 } } */
