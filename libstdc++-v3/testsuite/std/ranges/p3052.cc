// { dg-do run { target c++29 } }

#include <ranges>

#if __cpp_lib_view_interface != 202606L
#error "Feature-test macro __cpp_lib_view_interface has wrong value in <ranges>"
#endif

#include <functional>
#include <list>
#include <stdexcept>
#include <utility>
#include <testsuite_hooks.h>

struct custom_view : std::ranges::view_interface<custom_view>
{
  int* ptr;
  std::size_t sz;

  constexpr custom_view(int* p, std::size_t n) : ptr(p), sz(n) { }

  constexpr int* begin() const noexcept { return ptr; }
  constexpr int* end() const noexcept { return ptr + sz; }
};

template<typename View>
  concept has_at = requires (View v, std::ranges::range_difference_t<View> n)
    { v.at(n); };

using list_view = std::ranges::ref_view<std::list<int>>;
static_assert(!has_at<list_view>);
static_assert(!has_at<std::ranges::take_view<list_view>>);

using unbounded_view = std::ranges::iota_view<int>;
static_assert(!has_at<unbounded_view>);
static_assert(!has_at<const unbounded_view>);
static_assert(!has_at<std::ranges::take_view<unbounded_view>>);

template<std::ranges::view View>
void
test01(View v)
{
  static_assert(has_at<View> && has_at<const View>);
  VERIFY( v.at(0) == 0 );
  VERIFY( v.at(1) == 1 );
  v.at(1) = 3;
  VERIFY( v[1] == 3 );
  VERIFY( std::as_const(v).at(1) == 3 );
  v.at(1) = 1;

#if __cpp_exceptions
  auto check_bounds = [](auto& view, int n) {
    try
      {
	(void) view.at(n);
	VERIFY( false );
      }
    catch (const std::out_of_range&)
      { }
  };
  for (int n : {-1, 2})
    {
      check_bounds(v, n);
      check_bounds(std::as_const(v), n);
    }
#endif
}

int
main()
{
  int x[] = {0, 1};
  test01(custom_view(x, 2));
  test01(std::ranges::subrange(x, x + 2));
  auto t = std::views::transform(x, std::identity{});
  test01(t);
  // Use a non-contiguous iterator so views::counted returns a subrange.
  test01(std::views::counted(t.begin(), 2));
}
