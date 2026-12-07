/* PR target/129479 */
/* { dg-do assemble { target { apxf && { { ! ia32 } && { ! *-*-darwin* } } } } } */
/* { dg-require-effective-target tls } */
/* { dg-options "-O2 -mapxf -mtune-ctrl=not_unpairable,enable_ndd_mem" } */

/* The NOT to XOR peephole2 must not create an NDD XOR whose memory
   operand the insn rejects.  */

extern __thread int a[];
__thread int b[2000];

int
f1 (long i)
{
  return ~a[i + 2000];
}

int
f2 (long i)
{
  return ~b[i + 1000];
}
