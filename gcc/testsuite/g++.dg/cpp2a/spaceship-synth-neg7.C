// PR c++/118387
// { dg-do compile { target c++20 } }

#include <compare>

struct A {
  int operator<=> (const A &) const;
};

struct B {
  A a;
  int operator<=> (const B &) const = default;	// { dg-message "'constexpr int B::operator<=>\\\(const B&\\\) const' is implicitly deleted because the default definition would be ill-formed:" "" { target c++26_down } }
};			// { dg-error "invalid 'static_cast' from type 'const std::strong_ordering' to type 'int'" "" { target c++26_down } .-1 }
			// { dg-error "defaulted 'int B::operator<=>\\\(const B\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } .-2 }

struct C {
  int operator<=> (const C &) const = default;	// { dg-message "'constexpr int C::operator<=>\\\(const C&\\\) const' is implicitly deleted because the default definition would be ill-formed:" "" { target c++26_down } }
};			// { dg-error "invalid 'static_cast' from type 'const std::strong_ordering' to type 'int'" "" { target c++26_down } .-1 }
			// { dg-error "defaulted 'int C::operator<=>\\\(const C\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } .-2 }

struct D {
  auto operator<=> (const D &) const = default;
};

struct E {
  D a;			// { dg-error "three-way comparison of 'E::a' has type 'std::strong_ordering', which does not convert to 'int'" "" { target c++26_down } }
  int operator<=> (const E &) const = default;	// { dg-message "'constexpr int E::operator<=>\\\(const E&\\\) const' is implicitly deleted because the default definition would be ill-formed:" "" { target c++26_down } }
};			// { dg-error "invalid 'static_cast' from type 'const std::strong_ordering' to type 'int'" "" { target c++26_down } .-1 }
			// { dg-error "defaulted 'int E::operator<=>\\\(const E\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } .-2 }

struct F {
  A a;
  int operator<=> (const F &) const = default;		// { dg-error "defaulted 'int F::operator<=>\\\(const F\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } }
};

struct G {
  int operator<=> (const G &) const = default;		// { dg-error "defaulted 'int G::operator<=>\\\(const G\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } }
};

struct H {
  D a;
  int operator<=> (const H &) const = default;		// { dg-error "defaulted 'int H::operator<=>\\\(const H\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } }
};

auto
foo (B a, B b)
{
  return a <=> b;	// { dg-error "use of deleted function 'constexpr int B::operator<=>\\\(const B&\\\) const'" "" { target c++26_down } }
}

auto
bar (C a, C b)
{
  return a <=> b;	// { dg-error "use of deleted function 'constexpr int C::operator<=>\\\(const C&\\\) const'" "" { target c++26_down } }
}

auto
baz (E a, E b)
{
  return a <=> b;	// { dg-error "use of deleted function 'constexpr int E::operator<=>\\\(const E&\\\) const'" "" { target c++26_down } }
}
