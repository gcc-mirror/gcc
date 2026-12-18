// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// Block-scope using-declarations, including those redeclaring an entity
// already named in the block, and namespace-scope using-declarations that
// match a previously declared extern "C" function, are not
// reflection-transparent.
// { dg-do compile { target c++26 } }

namespace N {
  using T = int;
}

void
bar ()
{
  using T = int;
  using N::T;				// not reflection-transparent
  constexpr auto R1 = ^^T;		// { dg-error {'\^\^' cannot be applied to a using-declaration} }
}

namespace A {
  extern "C" void foo ();
}
namespace B {
  extern "C" void foo ();
  using A::foo;				// not reflection-transparent
}

constexpr auto R2 = ^^B::foo;		// { dg-error {'\^\^' cannot be applied to a using-declaration} "" { xfail *-*-* } }
