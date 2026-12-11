/* { dg-do run } */

unsigned g, h;

__attribute__((noipa)) unsigned
f (int rr, int b, int d)
{
  signed char c = rr;
  unsigned mask;
  unsigned short k;
  if (d)
    {
      /* VRP narrows this to a signed char addition (valid since c <= 0)
	 which VN then equates with (unsigned short)c + 1.  */
      if (c <= 0)
	h = (unsigned short)(c + 1);
    }
  else
    g = (unsigned short)(c + 1);
  if (b)
    {
      mask = -2;
      k = 1;
    }
  else
    {
      mask = 0;
      k = 2;
    }
  /* PRE inserts (unsigned short)c + 1 & -2 on the b != 0 edge and must
     not use the signed char addition to materialize it.  */
  unsigned short t = (unsigned short)c + k;
  return (unsigned)t & mask;
}

int
main ()
{
  if (f (127, 1, 0) != 128)
    __builtin_abort ();
  return 0;
}
