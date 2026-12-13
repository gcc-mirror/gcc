/* An arena pointer that is null on one path and stored through after the
   paths join, as when an allocator returns NULL.  The store must go
   through the addr_space_cast of the joined pointer, not through a
   register that holds 0 on the null path.  */

/* { dg-do compile } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-O2 -masm=pseudoc" } */

extern void __arena *get_page (void);

static inline void __arena *
alloc (void)
{
  void __arena *p = get_page ();
  if (!p)
    return 0;
  return p + 8;
}

void
store_alloc (long v)
{
  long __arena *n = alloc ();
  *n = v;
}

void
store_phi (int c, int __arena *x)
{
  int __arena *p = c ? 0 : x;
  *p = 1;
}

/* { dg-final { scan-assembler {(r[0-9]) = addr_space_cast\(\1, 0, 1\)\n\t\*\(u64 \*\) \(\1\+0\) = r[0-9]} } } */
/* { dg-final { scan-assembler {(r[0-9]) = addr_space_cast\(\1, 0, 1\)\n\t\*\(u32 \*\) \(\1\+0\) = 1} } } */
/* { dg-final { scan-assembler-not {(r[0-9]) = 0\n\t\*\(u(32|64) \*\) \(\1\+0\)} } } */
