// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

namespace N { struct S {}; }

void
foo ()
{
  using S = N::S;
  using N::S;	// { dg-message "previous declaration" }
  int S = 1;	// { dg-error "'int S' conflicts with a previous declaration" }
}
