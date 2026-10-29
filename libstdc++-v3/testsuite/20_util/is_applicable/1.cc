// { dg-do compile { target c++26 } }

#include <type_traits>

#ifndef __cpp_lib_apply
# error "Feature-test macro for is_applicable missing in <type_traits>"
#elif __cpp_lib_apply < 202506L
# error "Feature-test macro for is_applicable has wrong value in <type_traits>"
#endif

#include <array>
#include <tuple>
#include <utility>
#include <complex>

template<typename Fn, typename Tuple>
concept can_apply = requires (Fn f, Tuple t)
{ std::apply(std::forward<Fn>(f), std::forward<Tuple>(t)); };

template<int V, typename Res, typename Fn, typename Tuple>
constexpr void
check_apply()
{
  constexpr bool callable = (V > 0);
  constexpr bool noex = (V > 1);

  static_assert(can_apply<Fn, Tuple> == callable);

  static_assert(std::is_applicable<Fn, Tuple>::value == callable);
  static_assert(std::is_applicable_v<Fn, Tuple> == callable);

  static_assert(std::is_nothrow_applicable<Fn, Tuple>::value == noex);
  static_assert(std::is_nothrow_applicable_v<Fn, Tuple> == noex);

  if constexpr (callable)
  {
    static_assert(std::is_same_v<Res, typename std::apply_result<Fn, Tuple>::type>);
    static_assert(std::is_same_v<Res, std::apply_result_t<Fn, Tuple>>);
  }
  else
  {
    static_assert(!requires { typename std::apply_result<Fn, Tuple>::type; });
    static_assert(!requires { typename std::apply_result_t<Fn, Tuple>; });
  }
}

struct Throw
{
  Throw(float) {}
};

template<typename T, typename U = T, bool Noex = true>
T f(T t, U) noexcept(Noex)
{ return t; }

template<template<typename> typename SamePair>
void
test_val()
{
  check_apply<2, float, decltype(&f<float>), SamePair<float>>();
  check_apply<2, float, decltype(&f<float>), SamePair<int>>();
  check_apply<1, Throw, decltype(&f<Throw>), SamePair<float>>();

  check_apply<1, float, decltype(&f<float, float, false>), SamePair<float>>();
  check_apply<1, Throw, decltype(&f<Throw, Throw, false>), SamePair<float>>();

  check_apply<0, float, decltype(&f<float>), SamePair<int*>()>();
}

template<template<typename> typename SamePair>
void
test_ref()
{
  check_apply<2, float&&, decltype(&f<float&&>), SamePair<float>>();
  check_apply<0, float&&, decltype(&f<float&&>), SamePair<float>&>();
  check_apply<0, float&&, decltype(&f<float&&>), const SamePair<float>>();
  check_apply<0, float&&, decltype(&f<float&&>), const SamePair<float>&>();

  check_apply<0, float&, decltype(&f<float&>), SamePair<float>>();
  check_apply<2, float&, decltype(&f<float&>), SamePair<float>&>();
  check_apply<0, float&, decltype(&f<float&>), const SamePair<float>>();
  check_apply<0, float&, decltype(&f<float&>), const SamePair<float>&>();

  check_apply<2, const float&, decltype(&f<const float&>), SamePair<float>>();
  check_apply<2, const float&, decltype(&f<const float&>), SamePair<float>&>();
  check_apply<2, const float&, decltype(&f<const float&>), const SamePair<float>>();
  check_apply<2, const float&, decltype(&f<const float&>), const SamePair<float>&>();
}

struct Func
{
  int f(Func) noexcept { return 1; }
  int cf(Func) const noexcept { return 2; }

  int rq(Func) && noexcept { return 1; }
  int lq(Func) & noexcept { return 1; }
  int crq(Func) const&& noexcept { return 1; }
  int clq(Func) const& noexcept { return 1; }
};

template<template<typename> typename SamePair>
void
test_member()
{
  check_apply<2, int, decltype(&Func::f), SamePair<Func>>();
  check_apply<2, int, decltype(&Func::f), SamePair<Func>&>();
  check_apply<0, int, decltype(&Func::f), const SamePair<Func>>();
  check_apply<0, int, decltype(&Func::f), const SamePair<Func>&>();

  check_apply<2, int, decltype(&Func::cf), SamePair<Func>>();
  check_apply<2, int, decltype(&Func::cf), SamePair<Func>&>();
  check_apply<2, int, decltype(&Func::cf), const SamePair<Func>>();
  check_apply<2, int, decltype(&Func::cf), const SamePair<Func>&>();

  check_apply<2, int, decltype(&Func::rq), SamePair<Func>>();
  check_apply<0, int, decltype(&Func::rq), SamePair<Func>&>();
  check_apply<0, int, decltype(&Func::rq), const SamePair<Func>>();
  check_apply<0, int, decltype(&Func::rq), const SamePair<Func>&>();

  check_apply<2, int, decltype(&Func::crq), SamePair<Func>>();
  check_apply<0, int, decltype(&Func::crq), SamePair<Func>&>();
  check_apply<2, int, decltype(&Func::crq), const SamePair<Func>>();
  check_apply<0, int, decltype(&Func::crq), const SamePair<Func>&>();

  check_apply<0, int, decltype(&Func::lq), SamePair<Func>>();
  check_apply<2, int, decltype(&Func::lq), SamePair<Func>&>();
  check_apply<0, int, decltype(&Func::lq), const SamePair<Func>>();
  check_apply<0, int, decltype(&Func::lq), const SamePair<Func>&>();

  check_apply<2, int, decltype(&Func::clq), SamePair<Func>>();
  check_apply<2, int, decltype(&Func::clq), SamePair<Func>&>();
  check_apply<2, int, decltype(&Func::clq), const SamePair<Func>>();
  check_apply<2, int, decltype(&Func::clq), const SamePair<Func>&>();
}

template<template<typename> typename SamePair>
void
test_quals()
{
  check_apply<0, float&&, decltype(&f<float&&>), SamePair<const float>>();
  check_apply<0, float&&, decltype(&f<float&&>), SamePair<const float>>();

  check_apply<0, float&, decltype(&f<float&>), SamePair<const float>&>();
  check_apply<0, float&, decltype(&f<float&>), SamePair<const float>&>();
}

template<template<typename> typename SamePair>
void
test_ref_args()
{
  check_apply<2, float&&, decltype(&f<float&&>), SamePair<float&&>>();
  check_apply<0, float&&, decltype(&f<float&&>), SamePair<float&&>&>();
  check_apply<0, float&&, decltype(&f<float&&>), SamePair<float&>>();
  check_apply<0, float&&, decltype(&f<float&&>), SamePair<const float&&>>();

  check_apply<2, float&, decltype(&f<float&>), SamePair<float&>>();
  check_apply<2, float&, decltype(&f<float&>), SamePair<float&>&>();
  check_apply<0, float&, decltype(&f<float&>), SamePair<float&&>>();
  check_apply<2, float&, decltype(&f<float&>), SamePair<float&&>&>();
  check_apply<0, float&, decltype(&f<float&>), SamePair<const float&>>();
}

template<template<typename, typename> typename Pair>
void
test_mixed()
{
  check_apply<2, float, decltype(&f<float, int*>), Pair<float, int*>>();
  check_apply<0, float, decltype(&f<float, int*>), Pair<int*, float>>();

  check_apply<2, float&, decltype(&f<float&, const float&>), Pair<float, const float>&>();
  check_apply<0, float&, decltype(&f<float&, const float&>), Pair<const float, float>&>();

  check_apply<2, float&, decltype(&f<float&, const float&>), Pair<float&, const float&>>();
  check_apply<0, float&, decltype(&f<float&, const float&>), Pair<const float&, float&>>();
}

template<typename T>
using TuplePair = std::tuple<T, T>;

template<typename T>
using PairPair = std::pair<T, T>;

template<typename T>
using ArrayPair = std::array<T, 2>;

template<typename T>
using ComplexPair = std::complex<T>;

void
test_by_val()
{
  test_val<TuplePair>();
  test_val<PairPair>();
  test_val<ArrayPair>();
  test_val<ComplexPair>();

  test_ref<TuplePair>();
  test_ref<PairPair>();
  test_ref<ArrayPair>();
  test_ref<ComplexPair>();

  test_member<TuplePair>();
  test_member<PairPair>();
  test_member<ArrayPair>();

  test_quals<TuplePair>();
  test_quals<PairPair>();
  test_ref_args<TuplePair>();
  test_ref_args<PairPair>();

  test_mixed<std::tuple>();
  test_mixed<std::pair>();

  check_apply<0, float, decltype(&f<float>), std::tuple<>>();
  check_apply<0, float, decltype(&f<float>), std::array<float, 0>>();
  check_apply<0, float, decltype(&f<float>), std::tuple<float>>();
  check_apply<0, float, decltype(&f<float>), std::array<float, 1>>();
  check_apply<0, float, decltype(&f<float>), std::tuple<float, float, float>>();
  check_apply<0, float, decltype(&f<float>), std::array<float, 3>>();
}

