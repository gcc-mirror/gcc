// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A using-declarator must be remembered for reflection regardless of the
// order in which the using-declaration and the underlying declaration are
// found during the search, including when two distinct using-declarators
// name the same entity.
// { dg-do compile { target c++26 } }

namespace A {
  int x;
}
namespace B {
  using A::x;				// not reflection-transparent
}
namespace C {
  using A::x;				// not reflection-transparent
}

void
foo ()
{
  using namespace B;
  using namespace C;
  constexpr auto R2 = ^^x;		// { dg-error {'\^\^' cannot be applied to a using-declaration} }
}
