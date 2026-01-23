/* { dg-do compile } */
/* { dg-skip-if "" { *-*-* } { "-flto" } } */
/* { dg-options "-march=rv64gc_zibi -mabi=lp64d" } */

/* The nops put the branch target more than 1 MiB away, so GCC emits
   the long-jump form with the inverted condition.  */

#define N1    "nop\n"
#define N4    N1 N1 N1 N1
#define N16   N4 N4 N4 N4
#define N64   N16 N16 N16 N16
#define N256  N64 N64 N64 N64
#define N1024 N256 N256 N256 N256
#define N4K   N1024 N1024 N1024 N1024
#define N16K  N4K N4K N4K N4K
#define N64K  N16K N16K N16K N16K
#define N256K N64K N64K N64K N64K

int
f_imm (long a, long b, long c)
{
  if (a != 1)
    {
      asm volatile (N256K);
      return b - c;
    }
  return b + c;
}

int
f_reg (long a, long b, long c)
{
  if (a != b)
    {
      asm volatile (N256K);
      return b - c;
    }
  return b + c;
}

/* { dg-final { scan-assembler "\tb(eq|ne)i\t\[^\n\]+,1f" } } */
/* { dg-final { scan-assembler "\tb(eq|ne)\t\[^\n\]+,1f" } } */
