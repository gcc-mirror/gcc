// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do run { target c++23 } }
// A run-time test for pointers to consteval functions.

consteval int g () { return 1; }
consteval auto h () { return &g; }
struct O {
  consteval int mf () const { return 2; }
  consteval int mf2 () const { return 3; }
};

constexpr auto fp = &g;
constexpr auto pm = &O::mf;

struct A { int (*fp) (); };
constexpr A tbl[] = { { &g }, { &g } };
struct A2 { int (O::*pm) () const; };
constexpr A2 tbl2[] = { { &O::mf }, { &O::mf2 } };

consteval int call (int (*p) ()) { return p (); }
consteval int callm (O o, int (O::*p) () const) { return (o.*p) (); }
consteval int
sum (int i)
{
  return fp () + tbl[i].fp () + (O{}.*pm) () + (O{}.*tbl2[i].pm) ();
}

int x = call (&g);

__attribute__((noipa)) int c1 () { return call (&g); }
__attribute__((noipa)) int c2 () { return call (fp); }
__attribute__((noipa)) int c3 () { return call (h ()); }
__attribute__((noipa)) int c4 () { return call (tbl[1].fp); }
__attribute__((noipa)) int c5 () { return callm (O{}, pm); }
__attribute__((noipa)) int c6 () { return callm (O{}, tbl2[1].pm); }
__attribute__((noipa)) int c7 () { return sum (1); }

constexpr int
c8 ()
{
  if consteval
    { return fp () + (O{}.*pm) (); }
  else
    { return 9; }
}
static_assert (c8 () == 3);

int
main ()
{
  if (x != 1)
    __builtin_abort ();
  if (c1 () != 1)
    __builtin_abort ();
  if (c2 () != 1)
    __builtin_abort ();
  if (c3 () != 1)
    __builtin_abort ();
  if (c4 () != 1)
    __builtin_abort ();
  if (c5 () != 2)
    __builtin_abort ();
  if (c6 () != 3)
    __builtin_abort ();
  if (c7 () != 1 + 1 + 2 + 3)
    __builtin_abort ();
  int (*volatile p8) () = c8;
  if (p8 () != 9)
    __builtin_abort ();
}
