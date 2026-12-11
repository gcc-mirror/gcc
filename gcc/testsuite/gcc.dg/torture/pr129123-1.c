/* { dg-do run } */

__attribute__((noipa)) unsigned
f (int r)
{
  signed char c = r;
  int st = 2, flag = 0;
  unsigned acc = 0;
  for (int i = 0; i < 16; i++)
    {
      switch (st)
	{
	case 0:
	  acc = 0;
	  if (c > 0)
	    flag = 0;
	  /* fall through */
	case 1:
	  acc += (unsigned short)(c + 1);
	  st = c <= i ? 1 : 3;
	  if (flag)
	    st = 0;
	  flag = i;
	  break;
	default:
	  st = 0;
	}
    }
  return acc;
}

int
main ()
{
  if (f(127) != 128)
    __builtin_abort();
  return 0;
}
