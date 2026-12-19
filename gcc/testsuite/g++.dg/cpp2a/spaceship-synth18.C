// PR c++/127456
// { dg-do compile { target c++20 } }

#include <compare>

struct C {
  int i;
  const std::strong_ordering &operator<=> (const C &) const = default;	// { dg-warning "reference to local variable 'retval' returned" }
};
auto foo (C c) { return c <=> c; }
