// PR tree-optimization/126905
// { dg-do compile { target c++11 } }
// { dg-options "-O2" }

template <typename T>
constexpr inline const T &
max (const T &a, const T &b)
{
  if (a < b)
    return b;
  return a;
}

long a;

void
foo (bool c, bool d)
{
  [[assume (c + 3 == 3)]];;
  for (int i = 0; i < 3; i++)
    a = max (d * c, (int) c) ? 4085320707L ? d : d : 0;
}
