// PR c++/121965
// { dg-do compile { target c++20 } }

struct S { int a, b; };

constexpr int
foo (int x)
{
  switch (x)
    {
      int i;
    case 1:
      int j;
    case 2:
      i = 1;
      j = 2;
      return i + j;
    case 3:
      S s;
      return 2;
    case 4:
      s.a = 3;
      s.b = 4;
      [[fallthrough]];
    default:
      return s.a + s.b;
    }
}

static_assert (foo (1) == 3);
static_assert (foo (2) == 3);
static_assert (foo (3) == 2);
static_assert (foo (4) == 7);
