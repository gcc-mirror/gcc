// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++14 } }
// { dg-options "" }

struct A {
  const auto &operator= (const A &) = default;	// { dg-warning "deducing return type of 'const auto\\\& A::operator=\\\(const A\\\&\\\)' only available with" "" { target c++26_down } }
						// { dg-error "defaulted declaration 'const auto\\\& A::operator=\\\(const A\\\&\\\)' does not match the expected signature" "" { target *-*-* } .-1 }
  const auto &operator= (A &&) = default;	// { dg-warning "deducing return type of 'const auto\\\& A::operator=\\\(A\\\&\\\&\\\)' only available with" "" { target c++26_down } }
};						// { dg-error "defaulted declaration 'const auto\\\& A::operator=\\\(A\\\&\\\&\\\)' does not match the expected signature" "" { target *-*-* } .-1 }
struct B {
  auto operator= (const B &) = default;		// { dg-warning "deducing return type of 'auto B::operator=\\\(const B\\\&\\\)' only available with" "" { target c++26_down } }
						// { dg-error "defaulted declaration 'auto B::operator=\\\(const B\\\&\\\)' does not match the expected signature" "" { target *-*-* } .-1 }
						// { dg-error "invalid use of incomplete type 'struct B'" "" { target *-*-* } .-2 }
  auto operator= (B &&) = default;		// { dg-warning "deducing return type of 'auto B::operator=\\\(B\\\&\\\&\\\)' only available with" "" { target c++26_down } }
};						// { dg-error "defaulted declaration 'auto B::operator=\\\(B\\\&\\\&\\\)' does not match the expected signature" "" { target *-*-* } .-1 }
						// { dg-error "invalid use of incomplete type 'struct B'" "" { target *-*-* } .-2 }
struct C {
  auto *operator= (const C &) = default;	// { dg-error "unable to deduce 'auto\\\*' from 'std::declval<C\\\&>\\\(\\\)'" }
						// { dg-error "defaulted declaration 'auto\\\* C::operator=\\\(const C\\\&\\\)' does not match the expected signature" "" { target *-*-* } .-1 }
						// { dg-warning "deducing return type of 'auto\\\* C::operator=\\\(const C\\\&\\\)' only available with" "" { target c++26_down } .-2 }
  auto *operator= (C &&) = default;		// { dg-error "unable to deduce 'auto\\\*' from 'std::declval<C\\\&>\\\(\\\)'" }
};						// { dg-error "defaulted declaration 'auto\\\* C::operator=\\\(C\\\&\\\&\\\)' does not match the expected signature" "" { target *-*-* } .-1 }
						// { dg-warning "deducing return type of 'auto\\\* C::operator=\\\(C\\\&\\\&\\\)' only available with" "" { target c++26_down } .-2 }
struct D {
  void operator= (const D &) = default;		// { dg-error "defaulted declaration 'void D::operator=\\\(const D\\\&\\\)' does not match the expected signature" }
  void operator= (D &&) = default;		// { dg-error "defaulted declaration 'void D::operator=\\\(D\\\&\\\&\\\)' does not match the expected signature" }
};
struct E {
  E &operator= (const E &) && = default;	// { dg-error "defaulted declaration 'E\\\& E::operator=\\\(const E\\\&\\\) \\\&\\\&' does not match the expected signature" "" { target c++29 } }
};
struct F {
  F &&operator= (const F &) && = default;	// { dg-error "defaulted declaration 'F\\\&\\\& F::operator=\\\(const F\\\&\\\) \\\&\\\&' does not match the expected signature" }
};
struct G {
  decltype(auto) operator= (const G &) && { return *this; }
};
struct H {
  decltype(auto) operator= (const H &) && = default;	// { dg-warning "deducing return type of 'decltype\\\(auto\\\) H::operator=\\\(const H\\\&\\\) \\\&\\\&' only available with" "" { target c++26_down } }
};						// { dg-error "defaulted declaration 'decltype\\\(auto\\\) H::operator=\\\(const H\\\&\\\) \\\&\\\&' does not match the expected signature" "" { target c++29 } .-1 }
#if __cpp_explicit_this_parameter >= 202110L
struct I {
  I &operator= (this I &&self, const I &) { return self; }	// { dg-error "cannot bind non-const lvalue reference of type 'I\\\&' to an rvalue of type 'I'" "" { target c++23 } }
};						// { dg-message "In explicit object member function 'I\\\& I::operator=\\\(this I\\\&\\\&, const I\\\&\\\)'" "" { target c++23 } 0 }
struct J {
  J &&operator= (this J &&self, const J &) { return self; }
};
struct K {
  decltype(auto) operator= (this K &&self, const K &) { return self; }
};
struct L {
  L &operator= (this L &self, const L &) = default;
};
struct M {
  M &operator= (this M &&self, const M &) = default;	// { dg-error "'M\\\& M::operator=\\\(this M\\\&\\\&, const M\\\&\\\)' cannot be defaulted" "" { target c++23 } }
};
struct N {
  N &&operator= (this N &&self, const N &) = default;	// { dg-error "'N\\\&\\\& N::operator=\\\(this N\\\&\\\&, const N\\\&\\\)' cannot be defaulted" "" { target c++23 } }
};
struct O {
  decltype(auto) operator= (this O &&self, const O &) = default;	// { dg-error "'decltype\\\(auto\\\) O::operator=\\\(this O\\\&\\\&, const O\\\&\\\)' cannot be defaulted" "" { target c++23 } }
};
#endif
