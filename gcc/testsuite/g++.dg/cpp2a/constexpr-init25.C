// PR c++/127777
// { dg-do compile { target c++20 } }

struct S { int a, b; };

constexpr int
foo (int x)
{
  switch (x)
    {
      int a;
    case 1:
      {
	int b;
	[[fallthrough]];
    case 2:
	{
	  int c;
	  [[fallthrough]];
    case 3:
	  a = 1;
	  b = 2;
	  c = 3;
	  return a + b + c;
	}
    case 4:
	a = 4;
	b = 5;
	return a + b;
      }
    case 5:
      a = 7;
      return a;
      S d;
    case 6:
      d.a = 8;
      d.b = 9;
      return d.a + d.b;
      int e[3];
    case 7:
      e[0] = 10;
      e[1] = 11;
      return e[0] + e[1];
    }
  return -1;
}

static_assert (foo (1) == 6);
static_assert (foo (2) == 6);
static_assert (foo (3) == 6);
static_assert (foo (4) == 9);
static_assert (foo (5) == 7);
static_assert (foo (6) == 17);
static_assert (foo (7) == 21);
static_assert (foo (0) == -1);
