// { dg-do run { target c++26 } }

#include <debug/inplace_vector>
#include <ranges>
#include <testsuite_hooks.h>

template<typename T, size_t N>
constexpr bool
eq(const __gnu_debug::inplace_vector<T, N>& l,
   std::initializer_list<std::type_identity_t<T>> r)
{ return std::ranges::equal(l, r); };

constexpr void
test_erase()
{
  __gnu_debug::inplace_vector<int, 15> c{1, 0, 3, 4, 5, 6, 5, 4, 3, 0, 1, 4, 4, 9};
  std::erase(c, 4);
  VERIFY( c.size() == 10 );
  std::erase(c, 1);
  VERIFY( c.size() == 8 );
  std::erase(c, 9);
  VERIFY( c.size() == 7 );
  VERIFY( eq(c, {0, 3, 5, 6, 5, 3, 0}) );

  std::erase(c, {});
  VERIFY( c.size() == 5 );
  VERIFY( eq(c, {3, 5, 6, 5, 3}) );

  std::erase(c, {5});
  VERIFY( c.size() == 3 );
  VERIFY( eq(c, {3, 6, 3}) );

  __gnu_debug::inplace_vector<int, 0> e;
  std::erase(e, 10);
  VERIFY( e.empty() );
}

constexpr void
test_erase_if()
{
  __gnu_debug::inplace_vector<int, 15> c{1, 2, 3, 4, 5, 6, 5, 4, 3, 2, 1, 4, 4, 9};
  std::erase_if(c, [](int i) { return i > 5; });
  VERIFY( c.size() == 12 );
  std::erase_if(c, [](int i) { return i == 4; });
  VERIFY( c.size() == 8 );
  std::erase_if(c, [](int i) { return i & 1; });
  VERIFY( eq(c, {2, 2}) );

  __gnu_debug::inplace_vector<int, 0> e;
  std::erase_if(e, [](int i) { return i > 5; });
  VERIFY( e.empty() );
}

int main()
{
  test_erase();
  test_erase_if();

  constexpr bool _ = [] {
    test_erase();
    test_erase_if();
    return true;
  }();
}
