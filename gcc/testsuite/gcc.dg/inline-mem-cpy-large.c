// Test that a large block move expanded as an inline loop.

/* { dg-do compile } */
/* { dg-options "-O2 -finline-stringops=memcpy" } */

struct blocks
{
  unsigned char data[16384];
};

void
copy_builtin (struct blocks *dst, const struct blocks *src)
{
  __builtin_memcpy (dst, src, sizeof (struct blocks));
}

void
copy_struct (struct blocks *dst, const struct blocks *src)
{
  *dst = *src;
}
// { dg-final { scan-assembler-not {\mmemcpy\M} } }
