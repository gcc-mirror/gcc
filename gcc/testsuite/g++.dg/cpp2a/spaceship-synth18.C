// PR c++/127456
// { dg-do compile { target c++20 } }

#include <compare>

struct C {
  int i;
  const std::strong_ordering &operator<=> (const C &) const = default;	// { dg-warning "reference to local variable 'retval' returned" "" { target c++26_down } }
};	// { dg-error "defaulted 'const std::strong_ordering\\\& C::operator<=>\\\(const C\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } .-1 }
auto foo (C c) { return c <=> c; }
