// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A using-directive neither confers nor removes reflection-transparency:
// the same using-declaration must be rejected identically with and without
// a using-directive that makes the original declaration directly reachable.
// { dg-do compile { target c++26 } }

namespace A {
  void foo ();
  int x;
  struct S {};
}
using A::foo;
using A::x;
using A::S;

// Without a using-directive these are rejected.
constexpr auto R1 = ^^foo;     // { dg-error {'\^\^' cannot be applied to a using-declaration} }
constexpr auto R2 = ^^x;       // { dg-error {'\^\^' cannot be applied to a using-declaration} }

// The same using-declarations with the original declarations also
// reachable through a using-directive must be rejected identically.
void
test ()
{
  using namespace A;
  constexpr auto R3 = ^^foo;   // { dg-error {'\^\^' cannot be applied to a using-declaration} }
  constexpr auto R4 = ^^x;     // { dg-error {'\^\^' cannot be applied to a using-declaration} }
  constexpr auto R5 = ^^S;     // { dg-error {'\^\^' cannot be applied to a using-declaration} }
}
