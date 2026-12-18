// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// An ill-formed reflect-expression in the immediate context of a
// substitution causes substitution failure, not a hard error.
// { dg-do compile { target c++26 } }

struct Base {
  void f ();
};
struct Derived : Base {
  using Base::f;			// not reflection-transparent
};

template <typename T>
concept can_reflect_f = requires { ^^T::f; };

static_assert (!can_reflect_f <Derived>);
