// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do run { target c++20 } }

consteval int g () { return 1; }
constexpr int f () { return 2; }

template <typename T>
constexpr int e (T) { return g (); }

constexpr auto fp = f;

template <typename T>
constexpr int n (T) { return fp (); }
int (*np) (int) = &n<int>;

template <typename T>
constexpr int e3 (T t)
{
  constexpr auto p = &e<T>;
  return p (t);
}

consteval auto h2 () { return &e<int>; }

int
main ()
{
  if (fp () != 2)
    __builtin_abort ();
  if (np (0) != 2)
    __builtin_abort ();
  int (*rp) () = f;
  if (rp () != 2)
    __builtin_abort ();
  if (e3 (0) != 1)
    __builtin_abort ();
  if (h2 () (0) != 1)
    __builtin_abort ();
}
