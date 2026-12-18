// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A reflection of a function through a reflection-transparent using-declarator
// denotes the function itself: meta queries work on it as on a direct
// reflection of the function, and two spellings of the same function
// reflection name the same template specialization.
// { dg-do compile { target c++26 } }

#include <meta>

namespace NS {
  inline namespace I {
    int f ();
  }
  using I::f;			// reflection-transparent
}
constexpr auto R = ^^NS::f;
constexpr auto T = std::meta::type_of (R);
static_assert (T == std::meta::type_of (^^NS::I::f));
static_assert (std::meta::return_type_of (R) == ^^int);
template <std::meta::info P> struct X {};
static_assert (std::is_same_v <X <^^NS::f>, X <^^NS::I::f>>);
