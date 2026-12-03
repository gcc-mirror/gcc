// P3568R4 - break label; and continue label;
// { dg-do compile { target c++23 } }
// { dg-options "" }

struct A {
  int *p;
  constexpr A (int &p) : p(&p) {}
  constexpr ~A () { ++*p; }
  constexpr operator int () { return *p; }
};

constexpr int
foo ()
{
  int i = 42;
 outer:
  while (true)
    while (A a { i })
      break outer;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
  return i;
}

static_assert (foo () == 43);
