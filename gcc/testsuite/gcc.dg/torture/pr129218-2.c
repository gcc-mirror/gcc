/* PR tree-optimization/129218 */
/* { dg-do run } */

int acc;

__attribute__((noipa)) void
f (int x, int n)
{
  for (int i = 0; i < n; i++)
    {
      switch (x)
	{
	case 0:
	case 1:
	case 2:
	case 3:
	  acc += 1;
	  break;
	case 100:
	  acc += 2;
	  break;
	}
      if (x <= 3)
	acc += 10;
      else
	acc += 100;
    }
}

int
main (void)
{
  f (-1, 1);
  if (acc != 10)
    __builtin_abort ();
  return 0;
}
