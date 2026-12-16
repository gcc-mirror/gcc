// PR c++/123970
// { dg-lto-do run }
// { dg-lto-options { { -std=c++26 -O0 -flto } { -std=c++26 -O2 -flto } { -std=c++26 -O2 -g -flto } } }

namespace std {
  using size_t = decltype (sizeof 0);
  template <typename> struct tuple_size;
  template <size_t, typename> struct tuple_element;
}

struct Empty {};

struct Agg {
  int a, b, c;
  constexpr explicit operator bool () const { return a != 0; }
};

struct Tup {
  int x, y;
  template <std::size_t I>
  constexpr int get () const { return I == 0 ? x : y; }
};

template <> struct std::tuple_size<Tup> { static constexpr int value = 2; };
template <std::size_t I> struct std::tuple_element<I, Tup> { using type = int; };

template <class T> void f_empty (T t) { auto [...x] = t; }
template void f_empty (Empty);

template <class T>
constexpr int
f_agg (T s)
{
  auto [a, ...xs] = s;
  const auto& [...ys] = s;
  return a + (xs + ... + 0) + ys...[0] + static_cast<int> (sizeof... (ys));
}

static_assert (f_agg (Agg { 1, 2, 3 }) == 10);

template <class T>
int
f_tup (T t)
{
  auto [first, ...rest] = t;
  return first + (rest + ... + 0);
}

template <class T>
int
f_scopes (T s)
{
  int res = 0;
  if (auto [...xs] = s)
    res += [&] { return (xs + ... + 0); }()
	   + [...ys = xs] { return (ys + ... + 0); }();
  Agg arr[2] = { { 1, 2, 3 }, { 4, 5, 6 } };
  for (auto [...zs] : arr)
    res += (zs + ... + 0);
  static auto [...ss] = s;
  return res + (ss + ... + 0);
}

int
main ()
{
  f_empty (Empty {});
  Agg volatile v = { 1, 2, 3 };
  Agg s { v.a, v.b, v.c };
  if (f_agg (s) != 10 || f_tup (Tup { 10, 20 }) != 30 || f_scopes (s) != 39)
    __builtin_abort ();
  return 0;
}
