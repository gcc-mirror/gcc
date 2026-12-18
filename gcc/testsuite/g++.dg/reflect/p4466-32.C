// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// PR c++/129101
// Reflection-name lookup that triggers completion of an incomplete class
// template specialization must not run with cp_preserve_using_decl set;
// satisfying the partial specialization constraints performs lookups in
// which using-declarations must not leak through to the wrong consumers.
// { dg-do compile { target c++26 } }

struct Base {
  static constexpr int x = 0;
};
struct Derived : Base {
  using Base::x;			// never reflection-transparent
};
template <typename T, int V> struct S;
template <typename T> struct S<T, T::x>;
constexpr auto r = ^^S<Derived, 0>::foo;	// { dg-error "" }
