// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// Block-scope exit must cope with a using-declaration of an enumerator
// followed by a name-independent declaration of the same name.
// { dg-do compile { target c++26 } }

void
foo ()
{
  enum E { _ };
  using E::_;
  int _ = 1;
}
