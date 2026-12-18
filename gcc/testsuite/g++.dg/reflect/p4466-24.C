// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

namespace N {
  using _ = int;
}

void
foo ()
{
  using _ = int;
  using N::_;			// not reflection-transparent
  constexpr auto R1 = ^^_;	// { dg-error {'\^\^' cannot be applied to a using-declaration} }
  int _ = 1;
}
