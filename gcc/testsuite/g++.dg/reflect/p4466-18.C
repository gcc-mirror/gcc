// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A type-id reflect-expression is unaffected by a using-declarator for the
// type name: ^^S * has the ^^type-id form and must be parsed as such, even
// when the name is also introduced by a non-reflection-transparent
// using-declarator.
// { dg-do compile { target c++26 } }

namespace A {
  struct S {};
}
using A::S;				// not reflection-transparent
constexpr auto R1 = ^^S *;
constexpr auto R2 = ^^S const;
constexpr auto R3 = ^^S &;

void
foo ()
{
  using namespace A;
  constexpr auto R4 = ^^S *;
}

constexpr auto R5 = ^^S;		// { dg-error {'\^\^' cannot be applied to a using-declaration} }
