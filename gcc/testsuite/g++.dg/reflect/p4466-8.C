// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A using-declarator in block scope is never reflection-transparent
// (P4466R2 [namespace.udecl] (*.1): U must inhabit a scope associated
// with a namespace).
// { dg-do compile { target c++26 } }

enum GE { GX };
int gv;

void
f ()
{
  using ::GX;			// not reflection-transparent
  using ::gv;			// not reflection-transparent
  constexpr auto R1 = ^^GX;	// { dg-error {'\^\^' cannot be applied to a using-declaration} }
  constexpr auto R2 = ^^gv;	// { dg-error {'\^\^' cannot be applied to a using-declaration} }
}

void
g ()
{
  enum E { X };
  using E::X;			// not reflection-transparent
  constexpr auto R3 = ^^X;	// { dg-error {'\^\^' cannot be applied to a using-declaration} }
}

namespace NP {
  void pfn ();
}

void
h ()
{
  using NP::pfn;		// not reflection-transparent
  constexpr auto R4 = ^^pfn;	// { dg-error {'\^\^' cannot be applied to a using-declaration} }
}

void
i ()
{
  enum E { Y };
  constexpr auto R5 = ^^Y;
  constexpr auto R6 = ^^GX;
  constexpr auto R7 = ^^NP::pfn;
}
