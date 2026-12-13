// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A using-declarator in class scope is never reflection-transparent
// (P4466R2 [namespace.udecl] (*.1): U must inhabit a scope associated
// with a namespace).
// { dg-do compile { target c++26 } }

struct Base {
  void f ();
};

struct Derived : Base {
  using Base::f;		// not reflection-transparent
};
constexpr auto R1 = ^^Derived::f;	// { dg-error {'\^\^' cannot be applied to a using-declaration} }

struct Derived2 : Base {
  using Base::f;		// not reflection-transparent
  void f (int);
};
constexpr auto R2 = ^^Derived2::f;	// { dg-error {cannot take the reflection of an overload set} }

constexpr auto R3 = ^^Base::f;
