// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

template <typename T, typename U>
concept Same = __is_same (T, U);

template <typename T>
struct S {
  Same<T> auto operator==(const S&) const = default;	// { dg-warning "deducing return type of 'auto \\\[requires ::Same<<placeholder>, T>\\\] S<T>::operator==\\\(const S<T>\\\&\\\) const \\\[with T = bool\\\]' only available with" "" { target c++26_down } }
};

S<bool> s;
