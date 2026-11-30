/* Check that an aggregate passed by value out of the arena is read
   through a cast to the generic address space.  */

/* { dg-do compile } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-O2 -masm=pseudoc" } */

struct s { int a; int b; };

void f (struct s);

void
by_pointer (struct s __arena *p)
{
  f (*p);
}

struct s __arena g;

void
by_object (void)
{
  f (g);
}

/* { dg-final { scan-assembler-times "addr_space_cast\\(r\[0-9\]+, 0, 1\\)" 2 } } */
