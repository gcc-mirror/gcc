/* As arena-null-1.c, but the arena null pointer is loaded from memory
   that holds a 0 from a zero initializer, memset or a union member.  The
   store through it must stay, through an addr_space_cast.  */

/* { dg-do compile } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-O2 -masm=pseudoc" } */

void
zero_init (int i)
{
  int __arena *a[4] = {};
  *a[i & 3] = 1;
}

void
zero_memset (int i)
{
  int __arena *a[4];
  __builtin_memset (a, 0, sizeof a);
  *a[i & 3] = 2;
}

union u
{
  unsigned long i;
  int __arena *p;
};

void
zero_union (int i)
{
  union u x[2];
  x[i & 1].i = 0;
  *x[i & 1].p = 3;
}

/* { dg-final { scan-assembler-not {\mcall\M} } } */
/* { dg-final { scan-assembler-times {addr_space_cast} 3 } } */
/* { dg-final { scan-assembler {\*\(u32 \*\) \(r[0-9]\+0\) = 1} } } */
/* { dg-final { scan-assembler {\*\(u32 \*\) \(r[0-9]\+0\) = 2} } } */
/* { dg-final { scan-assembler {\*\(u32 \*\) \(r[0-9]\+0\) = 3} } } */
