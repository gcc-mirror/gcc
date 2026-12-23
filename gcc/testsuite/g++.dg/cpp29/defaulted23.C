// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }

#include <compare>

// A defaulted operator<=> with a placeholder return type cannot have
// its return type deduced before the class is complete; referencing it
// in the class body is ill-formed.
struct S {
  int a;
  auto operator<=>(const S&) const = default;		// { dg-error "required before" }
  using R = decltype(&S::operator<=>);			// { dg-error "auto" }
};

// Likwise for its exception spec.
struct T {
  int a;
  auto operator<=>(const T&) const = default;		// { dg-error "required before" }
  static T& get() noexcept;
  static constexpr bool b = noexcept(get() <=> get());	// { dg-error "before deduction" }
};

// Likewise during class instantiation.
template <typename T, typename U> concept Same = __is_same(T, U);
template <typename T> struct V {
  auto operator<=>(const V&) const = default; // { dg-error "required before" }
  using R = decltype(&V::operator<=>);        // { dg-error "before deduction" }
};
V<int> v;
