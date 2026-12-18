// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// Block-scope exit must cope with a name-independent declaration
// following a type alias and a using-declaration of the same name.
// { dg-do compile { target c++26 } }

namespace N { struct _ {}; }

void
foo ()
{
  using _ = N::_;
  using N::_;
  int _ = 1;
}
