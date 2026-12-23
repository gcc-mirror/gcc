// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

#include <compare>

struct A { std::weak_ordering operator<=> (const A &) const; };
struct N { void operator<=> (const N &) const; };

// A defaulted operator<=> that is defined as deleted still has its
// placeholder return type deduced (CWG3207).  Per P2952R5 [class.spaceship]/2,
// if any R_i is not a comparison category type, Q is std::strong_ordering;
// otherwise Q is the common comparison type of the R_i.
struct C {
  A a;
  N n;
  /* R_0 is std::weak_ordering, R_1 is not a comparison category type,
     so Q is std::strong_ordering.  */
  auto operator<=> (const C &) const = default;
};

// All R_i are not comparison category types, so Q is std::strong_ordering.
struct D {
  N n1;
  N n2;
  auto operator<=> (const D &) const = default;
};

template <typename T> struct TD;
TD<decltype (&C::operator<=>)> tdc;	// { dg-error "use of deleted function" }
					// { dg-error "TD<std::strong_ordering" "" { target c++29 } .-1 }
					// { dg-error "TD<std::weak_ordering" "" { target c++26_down } .-2 }
TD<decltype (&D::operator<=>)> tdd;	// { dg-error "use of deleted function" }
					// { dg-error "TD<std::strong_ordering" "" { target *-*-* } .-1 }
