// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

template <typename T>
struct A {
  int a;
  auto operator== (const A&) const = default;	// { dg-warning "deducing return type of 'auto A<T>::operator==\\\(const A<T>\\\&\\\) const' only available with" "" { target c++26_down } }
};						// { dg-warning "deducing return type of 'auto A<T>::operator==\\\(const A<T>\\\&\\\) const \\\[with T = int\\\]' only available with" "" { target c++26_down } .-1 }

bool
foo ()
{
  return A <int> {} == A <int> {};
}
