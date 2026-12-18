// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// CWG 3245 (tentatively ready): the ^^id-expression form is subject to the
// same reflection-transparency requirement as ^^reflection-name.
// An operator-function-id reached through a non-reflection-transparent
// using-declarator is not reflectable.
// { dg-do compile { target c++26 } }

namespace A {
  struct S {};
  void operator+ (S);
}
namespace B {
  using A::operator+;		// not reflection-transparent
}
constexpr auto R1 = ^^B::operator+;	// { dg-error {'\^\^' cannot be applied to a using-declaration} "" { xfail *-*-* } }
