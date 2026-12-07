/* Single-threaded stand-ins for the library routines used by
   atomic-target-overlap-2.c.  */
/* { dg-do compile } */
/* { dg-options "-w" } */

#define F(OP, EXPR) \
unsigned int								\
__atomic_fetch_##OP##_4 (volatile void *p, unsigned int v, int model)	\
{									\
  unsigned int old = *(volatile unsigned int *) p;			\
  *(volatile unsigned int *) p = EXPR;					\
  return old;								\
}

F (add, old + v)
F (sub, old - v)
F (and, old & v)
F (xor, old ^ v)
F (or, old | v)
F (nand, ~(old & v))

unsigned int
__atomic_exchange_4 (volatile void *p, unsigned int v, int model)
{
  unsigned int old = *(volatile unsigned int *) p;
  *(volatile unsigned int *) p = v;
  return old;
}
