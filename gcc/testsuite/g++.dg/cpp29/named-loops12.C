// P3568R4 - break label; and continue label;
// { dg-do run { target c++29 } }

constexpr int
foo (int x)
{
  int r = 0;
 l1: l2:
  template for (auto g : { 1, 2U, 3L, 4ULL })
    {
      r += g;
     l3: l4:
      template for (auto h : { 5LL, 6.0 })
	{
	  r += h;
	  switch (x)
	    {
	    case 0: break l1;
	    case 1: continue l2;
	    case 2: break l3;
	    case 3: continue l4;
	    }
	  r += h;
	}
      r += g;
     l3: l4:
      template for (auto h : { 7U, 8.0f })
	{
	  r += h;
	  switch (x)
	    {
	    case 4: break l1;
	    case 5: continue l2;
	    case 6: break l3;
	    case 7: continue l4;
	    }
	  r += h;
	}
      r += g;
    }
  return r;
}

template <typename T, unsigned N>
constexpr int
bar (T x)
{
  T r = 0;
 l1: l2:
  template for (auto g : { 1, N, 3L, 4ULL })
    {
      r += g;
     l3: l4:
      template for (auto h : { 5LL, N + 4.0 })
	{
	  r += h;
	  switch (x)
	    {
	    case 0: break l1;
	    case 1: continue l2;
	    case 2: break l3;
	    case 3: continue l4;
	    }
	  r += h;
	}
      r += g;
     l3: l4:
      template for (auto h : { N + 5U, 8.0f })
	{
	  r += h;
	  switch (x)
	    {
	    case 4: break l1;
	    case 5: continue l2;
	    case 6: break l3;
	    case 7: continue l4;
	    }
	  r += h;
	}
      r += g;
    }
  return r;
}

static_assert (foo (0) == 6);
static_assert (foo (1) == 30);
static_assert (foo (2) == 170);
static_assert (foo (3) == 194);
static_assert (foo (4) == 31);
static_assert (foo (5) == 136);
static_assert (foo (6) == 146);
static_assert (foo (7) == 178);
static_assert (bar <int, 2U> (0) == 6);
static_assert (bar <int, 2U> (1) == 30);
static_assert (bar <int, 2U> (2) == 170);
static_assert (bar <int, 2U> (3) == 194);
static_assert (bar <int, 2U> (4) == 31);
static_assert (bar <int, 2U> (5) == 136);
static_assert (bar <int, 2U> (6) == 146);
static_assert (bar <int, 2U> (7) == 178);

int
main ()
{
  int e[] = { 6, 30, 170, 194, 31, 136, 146, 178 };
  for (int i = 0; i < 8; ++i)
    if (foo (i) != e[i] || bar <int, 2U> (i) != e[i])
      __builtin_abort ();
}
