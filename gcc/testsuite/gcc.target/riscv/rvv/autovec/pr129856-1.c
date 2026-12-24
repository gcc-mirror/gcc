/* { dg-do run { target rv64 } } */
/* { dg-require-effective-target rvv_zvl512b_ok } */
/* { dg-require-effective-target riscv_v_ok } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-Og" } } */
/* { dg-options "-march=rv64gcv_zvl512b -mabi=lp64d -mrvv-vector-bits=zvl" } */

/* When the index vector of the merge-combine sequence is widened to
   HImode, the comparison threshold must be widened as well, otherwise a
   run of more than 128 leading duplicates truncates to a negative QI
   value and the trailing elements are never merged.  */

typedef char v256qi __attribute__((vector_size(256)));

#define R10(x) x,x,x,x,x,x,x,x,x,x
#define R100(x) R10(x),R10(x),R10(x),R10(x),R10(x),R10(x),R10(x),R10(x),R10(x),R10(x)
#define R200(x) R100(x),R100(x)
#define R50(x) R10(x),R10(x),R10(x),R10(x),R10(x)
#define R56(x) R50(x),x,x,x,x,x,x

volatile char va = 7, vb = 9;

__attribute__((noinline, noclone)) void
f (char *out, char a, char b)
{
  v256qi v = (v256qi){ R200(a), R56(b) };
  __builtin_memcpy (out, &v, 256);
}

int
main (void)
{
  char out[256];
  __builtin_memset (out, 0, sizeof out);
  f (out, va, vb);
  for (int i = 0; i < 256; i++)
    if (out[i] != (i < 200 ? 7 : 9))
      __builtin_abort ();
  return 0;
}
