// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

struct A {
  int a;
  friend auto operator== (const A &, const A &) = default;	// { dg-warning "deducing return type of 'auto operator==\\\(const A\\\&, const A\\\&\\\)' only available with" "" { target c++26_down } }
};
auto operator== (const A &, const A &) noexcept;		// { dg-bogus "ambiguating new declaration of 'auto operator==\\\(const A\\\&, const A\\\&\\\)'" }
struct B {
  int b;
  friend auto operator== (const B &, const B &) = default;	// { dg-warning "deducing return type of 'auto operator==\\\(const B\\\&, const B\\\&\\\)' only available with" "" { target c++26_down } }
};
bool operator== (const B &, const B &) noexcept;		// { dg-error "ambiguating new declaration of 'bool operator==\\\(const B\\\&, const B\\\&\\\)'" }
