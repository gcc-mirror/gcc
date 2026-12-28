// { dg-do run }

unsigned s, t;
int n = 1, m = 100, y;

__attribute__((noipa)) void
g (int j)
{
  if (y == 0)
    __builtin_exit (0);
  if (j == 50)
    throw 1;
}

struct D
{
  int j, yy;
  ~D () { t += j / yy; }
};

__attribute__((noipa)) int
f (int yy)
{
  try
    {
      for (int j = 0; j < m; j++)
	{
	  int i = 0;
	  do
	    {
	      D d = { j, yy };
	      g (j);
	      s += j / yy;
	    }
	  while (++i < n);
	}
    }
  catch (...)
    {
    }
  return 2;
}

int
main ()
{
  return f (y);
}
