// PR c++/94162
// { dg-do compile { target c++20 } }

#include <compare>

struct S {
  int a;			// { dg-error "three-way comparison of 'S::a' has type 'std::strong_ordering', which does not convert to 'int\\*'" "" { target c++26_down } }
  int *operator<=>(const S&) const = default;	// { dg-error "invalid 'static_cast' from type 'const std::strong_ordering' to type 'int\\*'" "" { target c++26_down } }
};				// { dg-error "defaulted 'int\\\* S::operator<=>\\\(const S\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } .-1 }

bool b = S{} < S{};		// { dg-error "use of deleted function 'constexpr int\\* S::operator<=>\\\(const S&\\\) const'" "" { target c++26_down } }
				// { dg-error "ordered comparison of pointer with integer zero" "" { target c++29 } .-1 }
