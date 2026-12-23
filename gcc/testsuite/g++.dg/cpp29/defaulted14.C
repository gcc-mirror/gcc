// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++29 } }

struct A { int i; const bool operator== (const A &) const = default; };
// { dg-error "defaulted 'const bool A::operator==\\\(const A\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct B { int i; friend const bool operator== (const B &, const B &) = default; };
// { dg-error "defaulted 'const bool operator==\\\(const B\\\&, const B\\\&\\\)' must return 'bool'" "" { target *-*-* } .-1 }
bool a = A () == A () && B () == B ();
struct C { friend bool operator== (const C, const C) = default; };
bool b = C () == C ();
struct D { D (); D (D &) = default; D &operator= (D &) = default; };
D c;
D d = c;
struct E { E (); E (const E &&) = default; E &operator= (const E &&) = default; };
// { dg-error "defaulted declaration 'E::E\\\(const E\\\&\\\&\\\)' does not match the expected signature" "" { target *-*-* } .-1 }
// { dg-error "defaulted declaration 'E\\\& E::operator=\\\(const E\\\&\\\&\\\)' does not match the expected signature" "" { target *-*-* } .-2 }
E e;
E f = static_cast <const E &&>(e);
struct F { F &operator= (const F &) const = default; };
// { dg-error "defaulted declaration 'F\\\& F::operator=\\\(const F\\\&\\\) const' does not match the expected signature" "" { target *-*-* } .-1 }
F g;
F h = g;
