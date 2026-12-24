/* { dg-do compile { target rv64 } } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-Og" } } */
/* { dg-options "-march=rv64gcv_zvl512b -mabi=lp64d -mrvv-vector-bits=zvl" } */

/* Companion to pr129856-1.c for configurations whose VLEN is too
   small to run it.  The merge-combine threshold must be materialized in the
   widened index mode: 200 leading duplicates give 199, not the QImode
   truncation -57.  */

typedef char v256qi __attribute__((vector_size(256)));

#define R10(x) x,x,x,x,x,x,x,x,x,x
#define R100(x) R10(x),R10(x),R10(x),R10(x),R10(x),R10(x),R10(x),R10(x),R10(x),R10(x)
#define R200(x) R100(x),R100(x)
#define R50(x) R10(x),R10(x),R10(x),R10(x),R10(x)
#define R56(x) R50(x),x,x,x,x,x,x

void
f (char *out, char a, char b)
{
  v256qi v = (v256qi){ R200(a), R56(b) };
  __builtin_memcpy (out, &v, 256);
}

/* { dg-final { scan-assembler {\tli\t[a-z0-9]+,199} } } */
/* { dg-final { scan-assembler-not {\tli\t[a-z0-9]+,-57} } } */
