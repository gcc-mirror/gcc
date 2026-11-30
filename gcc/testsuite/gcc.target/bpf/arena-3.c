/* Check that objects declared in the arena address space are placed in
   the section named after it, and are reached through a cast like any
   other arena object.

   The BTF has to agree with the symbol table about where the object
   lives: libbpf looks a variable up in the section BTF names it in, so
   a DATASEC of ".bss" for something emitted in ".addr_space.1" makes
   the object fail to link with "failed to find symbol for variable".  */

/* { dg-do compile } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-O2 -masm=pseudoc -gbtf -dA" } */

int __arena g;
extern int __arena e;

/* A tentative definition, which is how the kernel's arena headers
   declare these, and the shape that used to be categorized as .bss.  */
int __arena tentative;

int plain;

int
read (void)
{
  return g + e + tentative + plain;
}

void
write (int v)
{
  g = v;
}

/* { dg-final { scan-assembler "\\.addr_space\\.1" } } */
/* { dg-final { scan-assembler-times "addr_space_cast\\(r\[0-9\]+, 0, 1\\)" 4 } } */

/* The arena objects go in a DATASEC of their own, and the ordinary one
   stays in .bss.  */
/* { dg-final { scan-assembler "BTF_KIND_DATASEC '\\.addr_space\\.1'" } } */
/* { dg-final { scan-assembler "BTF_KIND_DATASEC '\\.bss'" } } */
