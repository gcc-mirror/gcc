// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// Substitution of a dependent reflection operand must preserve
// using-declarations: reflecting a member introduced by a class-scope
// using-declarator fails substitution.
// { dg-do compile { target c++26 } }

struct Base {
  int x;
};
struct Derived : Base {
  using Base::x;			// never reflection-transparent
};
template <typename T>
concept can_reflect_x = requires { ^^T::x; };
static_assert (!can_reflect_x <Derived>);	// { dg-bogus "static assertion failed" "" { xfail *-*-* } }
