/* PR target/129479 */
/* { dg-do assemble { target { apxf && { { ! ia32 } && { ! *-*-darwin* } } } } } */
/* { dg-require-effective-target tls } */
/* { dg-options "-O2 -mapxf -mtune-ctrl=^memory_mismatch_stall,enable_ndd_mem" } */

/* The split that promotes a QImode AND and compare to SImode must not
   create an NDD AND whose memory operand the insn rejects.  */

void foo (int);

__thread unsigned char a __attribute__ ((aligned (4)));
extern __thread unsigned char b[] __attribute__ ((aligned (4)));
extern unsigned char __seg_gs c[] __attribute__ ((aligned (4)));

void
f1 (void)
{
  unsigned char x = a & 0x85;
  if (x)
    foo (x);
}

void
f2 (void)
{
  unsigned char x = a & 0x5;
  if (x)
    foo (x);
}

void
f3 (long i)
{
  unsigned char x = b[i * 4 + 4000] & 0x85;
  if (x)
    foo (x);
}

void
f4 (long i)
{
  unsigned char x = c[i * 4 + 4000] & 0x85;
  if (x)
    foo (x);
}
