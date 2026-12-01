/* { dg-do run } */
/* { dg-options "-O2 -favoid-store-forwarding --param store-forwarding-max-distance=0" } */

typedef union N { union N *next; unsigned char b[sizeof (void *)]; } N;

__attribute__((noipa)) N *
walk (N *p, unsigned char x, int n)
{
  do
    {
      p->b[1] = x;
      p = p->next;
    }
  while (--n);
  return p;
}

N a, b[260];

int
main (void)
{
  for (int i = 0; i < 260; i++)
    {
      a.next = &b[i];
      unsigned char x = a.b[1];
      if (x == 0)
	continue;
      if (walk (&a, x, 1) != &b[i] || b[i].next != 0)
	__builtin_abort ();
      return 0;
    }
  return 0;
}
