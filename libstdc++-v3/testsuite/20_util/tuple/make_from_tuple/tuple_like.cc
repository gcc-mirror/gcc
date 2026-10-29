// { dg-do compile { target c++17 } }

#include <tuple>
#include <utility>
#include <array>

template<typename Dest, typename Tuple, typename = void>
constexpr bool can_make_from_tuple = false;

template<typename Dest, typename Tuple>
constexpr bool can_make_from_tuple<Dest, Tuple, decltype(void(std::make_from_tuple<Dest>(std::declval<Tuple>())))> = true;

struct Two
{
  Two(const char*, int) noexcept;
  Two(int, int);
};

void
test_pair()
{
  std::pair p("one", 2);
  auto two = std::make_from_tuple<Two>(p);
  static_assert(std::is_same_v<decltype(two), Two>, "make from pair");
  static_assert(noexcept(std::make_from_tuple<Two>(p)), "noexcept for pair");
  static_assert(!can_make_from_tuple<Two, std::pair<int, const char*>>);

  std::pair p2(10, 10);
  static_assert(!noexcept(std::make_from_tuple<Two>(p2)), "noexcept for pair");
}

struct Three
{
  Three(int, int, int) noexcept;
  Three(int*, int*, int*);
};

void
test_array()
{
  std::array<int, 3> a{{1, 2, 3}};
  auto three = std::make_from_tuple<Three>(a);
  static_assert(std::is_same_v<decltype(three), Three>, "make from array");
  static_assert(noexcept(std::make_from_tuple<Three>(a)), "noexcept for array");
  static_assert(!can_make_from_tuple<Three, std::array<int, 2>>);
  static_assert(!can_make_from_tuple<Three, std::array<char*, 3>>);

  std::array<int*, 3> a2{{&a[0], &a[1], &a[2]}};
  static_assert(!noexcept(std::make_from_tuple<Three>(a2)), "noexcept for array");
}

#if __cplusplus >= 202002L
#include <vector>
#include <ranges>

struct Cont
{
  template<std::forward_iterator Iter>
  Cont(Iter, Iter) noexcept
  { };
};

void
test_subrange() // PR libstdc++/102301
{
  auto r = std::views::iota(0, 5);
  std::ranges::subrange sr(r);
  auto v = std::make_from_tuple<std::vector<int>>(sr);
  static_assert(std::is_same_v<decltype(v), std::vector<int>>, "from subrange");
  static_assert(!noexcept(std::make_from_tuple<std::vector<int>>(sr)), "noexcept for subrange");

  auto cont = std::make_from_tuple<Cont>(sr);
  static_assert(std::is_same_v<decltype(cont), Cont>, "from subrange");
  static_assert(!noexcept(std::make_from_tuple<Cont>(sr)), "noexcept for subrange");
  static_assert(!can_make_from_tuple<Cont, std::ranges::subrange<std::istream_iterator<int>>>);
}
#endif
