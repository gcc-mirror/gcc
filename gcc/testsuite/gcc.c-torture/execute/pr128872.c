/* PR tree-optimization/128872 */

typedef unsigned char uchar;

__attribute__((noipa)) unsigned short
f1 (uchar b, uchar c)
{
  return (c >= b) * (uchar) (c - b);
}

__attribute__((noipa)) unsigned short
f2 (uchar b, uchar c)
{
  return c >= b ? (uchar) (c - b) : 0;
}

__attribute__((noipa)) unsigned short
f3 (uchar b, uchar c)
{
  return c < b ? 0 : (uchar) (c - b);
}

__attribute__((noipa)) unsigned short
f4 (uchar b, uchar c)
{
  return c <= b ? 0 : (uchar) (c - b);
}

__attribute__((noipa)) int
f5 (unsigned short b, unsigned short c)
{
  return c >= b ? (unsigned short) (c - b) : 0;
}

__attribute__((noipa)) unsigned short
f6 (unsigned int b, unsigned int c)
{
  return c >= b ? (uchar) (c - b) : 0;
}

__attribute__((noipa)) unsigned long
f7 (unsigned int b, unsigned int c)
{
  return c >= b ? (unsigned long) ((int) c - (int) b) : 0;
}

__attribute__((noipa)) unsigned long
f8 (unsigned int b, unsigned int c)
{
  return c <= b ? 0 : (unsigned long) ((int) c - (int) b);
}

__attribute__((noipa)) unsigned short
f9 (uchar b, uchar c)
{
  unsigned short r;
  if (c >= b)
    r = (uchar) (c - b);
  else
    r = 0;
  return r;
}

int
main (void)
{
  for (int b = 0; b < 256; b += 5)
    for (int c = 0; c < 256; c += 3)
      {
	unsigned short d = c >= b ? c - b : 0;
	if (f1 (b, c) != d || f2 (b, c) != d || f3 (b, c) != d)
	  __builtin_abort ();
	if (f4 (b, c) != (c > b ? c - b : 0))
	  __builtin_abort ();
	unsigned short e5 = c >= b ? (unsigned short) ((c - b) * 200) : 0;
	if (f5 (b * 200, c * 200) != e5)
	  __builtin_abort ();
	if (f9 (b, c) != d)
	  __builtin_abort ();
	if (f6 (b, c * 7) != (c * 7 >= b ? (uchar) (c * 7 - b) : 0))
	  __builtin_abort ();
      }
  /* The signed subtraction does not overflow and is sign-extended.  */
  unsigned int bs[] = { 0, 2900000000u, 3000000000u };
  for (int i = 0; i < 3; i++)
    for (int j = 0; j < 3; j++)
      {
	unsigned int b = bs[i], c = bs[j];
	unsigned long d = (unsigned long) (int) (c - b);
	if (f7 (b, c) != (c >= b ? d : 0))
	  __builtin_abort ();
	if (f8 (b, c) != (c > b ? d : 0))
	  __builtin_abort ();
      }
  return 0;
}
