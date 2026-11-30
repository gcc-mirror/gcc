/* The BTF for a typedef of an arena type keeps the typedef, and with it
   any btf_type_tag on it, which is how the kernel's arena headers carry
   the address space into BTF: BTF has no way to record an address space
   itself, so the tag is what a consumer sees.  */

/* { dg-do compile } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-O2 -gbtf -dA" } */

/* The macro expands to the keyword followed by the tag; the self
   reference is not rescanned, so __arena reaches the parser as the
   address space keyword.  This is the shape the kernel headers use.  */
#define __arena __arena __attribute__((btf_type_tag("arena")))

struct node { int v; };

typedef struct node __arena node_t;

node_t *p;

int
read_v (node_t *n)
{
  return n->v;
}

/* Without the typedef both of these are absent: the uses of node_t
   resolve straight to "struct node".  */

/* { dg-final { scan-assembler "BTF_KIND_TYPEDEF 'node_t'" } } */
/* { dg-final { scan-assembler "BTF_KIND_TYPE_TAG 'arena'" } } */
