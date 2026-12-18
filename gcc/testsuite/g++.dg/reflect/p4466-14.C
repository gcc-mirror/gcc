// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A reflection of a function denotes the function itself, also when the
// function was first declared as a hidden friend and later redeclared in
// the enclosing namespace.
// { dg-do compile { target c++26 } }

#include <meta>

namespace NS {
  struct S {
    friend void f (S, ...);
  };
  void f (S, ...);
  constexpr auto r = ^^f;
}

static_assert (std::meta::is_vararg_function (NS::r));
