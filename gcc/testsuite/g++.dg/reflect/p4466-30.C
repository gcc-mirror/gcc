// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

namespace N { struct _ {}; }

void
foo ()
{
  using _ = N::_;
  int _ = 1;
  int _ = 2;
  using N::_;
}
