// { dg-do compile { target c++20 } }

#include <type_traits>
#include <concepts>
#include <utility>

// PR libstdc++/128657
namespace ns {

struct S {};

template<std::same_as<S> T>
void swap(T&, T&) { }

} // namespace ns

// is_swappable calls unqualified swap in contexted where
// using std::swap is present, and both are constrained
// thus ambiguous
static_assert( !std::is_swappable_v<ns::S> );
void test_std(ns::S& l, ns::S& r)
{
  using std::swap;
  swap(l, r); // { dg-error "ambiguous" }
}

// ranges swap, calls unqualified swap in context where deleted
// unconstrained overload of swap(T&, T&) is found by normal
// lookup, so constrained swap for S wins.
static_assert( std::swappable<ns::S> );
static_assert( std::swappable_with<ns::S&, ns::S&> );
void test_ranges(ns::S& l, ns::S& r)
{
  using std::swap;
  std::ranges::swap(l, r);
}
