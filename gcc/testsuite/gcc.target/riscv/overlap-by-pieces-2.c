/* { dg-do compile } */
/* { dg-require-effective-target rv64 } */
/* { dg-options "-march=rv64gc -mabi=lp64d -O2 -mcpu=thead-c906 -mtune=generic-ooo -mstrict-align" } */

/* -mstrict-align wins over a core with fast misaligned accesses, so the
   last piece must not overlap the one before it.  */

long a[2], b[2];

void
copy15 (void)
{
  __builtin_memcpy (a, b, 15);
}

void
clear7 (void)
{
  __builtin_memset (a, 0, 7);
}

/* { dg-final { scan-assembler-not {\tld\t[a-z0-9]+,23\(} } } */
/* { dg-final { scan-assembler-not {\tsd\t[a-z0-9]+,7\(} } } */
/* { dg-final { scan-assembler-not {\tsw\tzero,3\(} } } */
