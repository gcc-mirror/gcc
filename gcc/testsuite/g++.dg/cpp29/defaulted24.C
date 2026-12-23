// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++29 } }

#include <compare>

// For a defaulted operator<=> defined as deleted, the placeholder return
// type is still deduced: per P2952R5 [class.spaceship]/2, if any R_i is not
// a comparison category type, Q is std::strong_ordering.  The deduced Q
// must then satisfy the placeholder constraints.
template <class T> concept IsStrong = __is_same(T, std::strong_ordering);
struct N { void operator<=>(const N&) const; };
template<class T> struct TD;

// Q is std::strong_ordering, which satisfies IsStrong: the operator is
// defined as deleted and its return type deduces to std::strong_ordering.
struct G { N n; IsStrong auto operator<=>(const G&) const = default; };
TD<decltype(&G::operator<=>)> tdg; // { dg-error "use of deleted function" }
// { dg-error "TD<std::strong_ordering" "" { target *-*-* } .-1 }

// A defaulted operator<=> on a non-empty union is defined as deleted
// (variant members), but still has its placeholder return type deduced
// (CWG3207): Q is std::strong_ordering when the comparisons can't be
// used.  Before C++29 we deduce the common comparison type of the
// member comparisons instead.
union U { double d; auto operator<=>(const U&) const = default; };
template<class T> struct TD;
TD<decltype(&U::operator<=>)> td; // { dg-error "use of deleted function" }
// { dg-error "TD<std::strong_ordering" "" { target c++29 } .-1 }
// { dg-error "TD<std::partial_ordering" "" { target c++26_down } .-2 }
