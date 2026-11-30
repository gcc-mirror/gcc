/* Check that accesses through an arena pointer are lowered to a cast to
   the generic address space followed by an ordinary load or store.  */

/* { dg-do compile } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-O2 -masm=pseudoc" } */

int
load (int __arena *p)
{
  return *p;
}

void
store (int __arena *p, int v)
{
  *p = v;
}

struct s { int a; int b; };

int
field (struct s __arena *p)
{
  return p->b;
}

/* { dg-final { scan-assembler-times "addr_space_cast\\(r\[0-9\]+, 0, 1\\)" 3 } } */
/* { dg-final { scan-assembler "= \\*\\(u32 \\*\\) \\(r\[0-9\]+\\+0\\)" } } */
/* { dg-final { scan-assembler "= \\*\\(u32 \\*\\) \\(r\[0-9\]+\\+4\\)" } } */
