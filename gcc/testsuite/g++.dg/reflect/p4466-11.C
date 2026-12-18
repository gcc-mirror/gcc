// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

namespace NS {
  template <typename T> struct G {};
  struct S {};
  int S;
  inline namespace Inline {
    using NS::G;
    using NS::S;
  }
}
constexpr auto R1 = ^^NS::G; // { dg-error {'\^\^' cannot be applied to a using-declaration} }
constexpr auto R2 = ^^NS::S; // { dg-error {'\^\^' cannot be applied to a using-declaration} }
