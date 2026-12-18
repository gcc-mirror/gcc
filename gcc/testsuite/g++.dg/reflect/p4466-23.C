// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// cp_preserve_using_decl must be cleared when the reflection-name lookup
// triggers lazy special-member declaration: synthesized_method_walk uses
// push_to_top_level, which does not save the flag, so the constraint
// instantiation below would otherwise run with the flag still set and
// strip_using_decl would keep a block-scope USING_DECL, which then
// flows into expression building with a null type.  This pre-dates
// P4466, but the new preserve-gated paths enlarge the leak's reach.
// { dg-do compile { target c++26 } }

namespace N { enum class E { X }; }

template <typename T>
constexpr bool
foo ()
{
  using T::X;
  return static_cast<int> (X) == 0;
}

struct A {
  template <typename T = N::E>
  A () requires (foo <T> ());
};
struct B { A a; };
constexpr auto r = ^^B::B;		// { dg-error "cannot take the reflection of an overload set" }
