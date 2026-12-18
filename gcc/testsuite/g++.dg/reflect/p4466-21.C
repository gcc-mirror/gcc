// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// Class-scope using-declarators are never reflection-transparent, whether
// they name member functions or non-function members, and regardless of
// whether the class has a member vector.
// { dg-do compile { target c++26 } }

struct Base {
  int x;
  static int y;
  using T = int;
};
struct Derived0 : Base {
  using Base::x;			// not reflection-transparent
};
constexpr auto R0 = ^^Derived0::x;	// { dg-error {'\^\^' cannot be applied to a using-declaration} }
struct Derived : Base {
  using Base::x;			// not reflection-transparent
  using Base::y;			// not reflection-transparent
  using Base::T;			// not reflection-transparent
  void f ();				// force a member vector
};
constexpr auto R1 = ^^Derived::x;	// { dg-error {'\^\^' cannot be applied to a using-declaration} "" { xfail *-*-* } }
constexpr auto R2 = ^^Derived::y;	// { dg-error {'\^\^' cannot be applied to a using-declaration} "" { xfail *-*-* } }
constexpr auto R3 = ^^Derived::T;	// { dg-error {'\^\^' cannot be applied to a using-declaration} "" { xfail *-*-* } }

enum class E {
  A
};
struct S {
  using enum E;				// not reflection-transparent
  void m ();
};
constexpr auto R4 = ^^S::A;		// { dg-error {'\^\^' cannot be applied to a using-declaration} "" { xfail *-*-* } }

struct Base2 {
  operator int ();
};
struct Derived2 : Base2 {
  using Base2::operator int;		// not reflection-transparent
};
constexpr auto R5 = ^^Derived2::operator int;	// { dg-error {'\^\^' cannot be applied to a using-declaration} "" { xfail *-*-* } }
