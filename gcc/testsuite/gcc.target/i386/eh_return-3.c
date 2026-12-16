/* { dg-do compile { target { { ! ia32 } && cfi } } } */
/* { dg-options "-O2 -fomit-frame-pointer -mno-red-zone" } */

/* The prologue pushes %rdx and %rax and then allocates 16 bytes.  Check
   that the CFA is redefined after the stack pointer is restored.  */

void
foo (long off, void *handler)
{
  volatile long long a = 1, b = 2;
  __builtin_eh_return (off, handler);
}

/* { dg-final { scan-assembler-times ".cfi_def_cfa_offset 8(?:\n|\[ \\t\]+#)" 1 } } */
