/* Arena address 0 is valid, so an access through an arena null pointer
   is not an erroneous dereference.  The cast of the null pointer to the
   generic address space must not fold to a generic null pointer, which
   isolate-paths would turn into a trap, and a call to abort.  Nor may
   the cast point to nothing, which would make the store dead.  */

/* { dg-do compile } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-O2 -masm=pseudoc -fdump-tree-isolate-paths" } */

int
load_if_null (int __arena *p)
{
  if (p)
    return 0;
  return *p;
}

void
store_if_null (int __arena *p)
{
  if (!p)
    *p = 1;
}

/* { dg-final { scan-tree-dump-not "__builtin_trap" "isolate-paths" } } */
/* { dg-final { scan-assembler-not {\mcall\M} } } */
/* { dg-final { scan-assembler-times {addr_space_cast} 2 } } */
/* { dg-final { scan-assembler {\*\(u32 \*\) \(r[0-9]\+0\) = 1} } } */
