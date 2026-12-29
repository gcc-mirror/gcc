/* { dg-do compile { target rv64 } } */
/* { dg-options "-O2 -mlittle-endian -march=rv64gcb_zicond -mabi=lp64d" } */

int g1 (int a, int b, int c)
{
  int m = a & 1;
  return (b & -m) + (m & c);
}

/* { dg-final { scan-assembler-times {\mczero} 1 } } */
