// PR c++/126870
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

#include <meta>

constexpr const int& r = std::meta::extract<const int&>(^^r);	// { dg-error "value cannot be extracted" }
constexpr int x = (std::meta::extract<const int&>(^^x), 0);	// { dg-error "value cannot be extracted" }

template<int N> constexpr int v = N;
static_assert (std::meta::extract<const int&>(^^v<1>) == 1);

template<typename T> struct S { static constexpr int m = 42; };
static_assert (std::meta::extract<const int&>(^^S<int>::m) == 42);

// Only extract-ref has the "usable in constant expressions" condition.
constexpr int y = std::meta::extract<int>(^^y);	  // { dg-error "not usable in a constant expression" }

constexpr int z = [] {
  try { std::meta::extract<const int&>(^^z); return 1; }
  catch (std::meta::exception &) { return 0; }
}();
static_assert (z == 0);
