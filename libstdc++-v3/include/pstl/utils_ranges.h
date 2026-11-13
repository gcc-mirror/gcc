// -*- C++ -*-
//===----------------------------------------------------------------------===//
//
// Copyright (C) Intel Corporation
//
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
// This file incorporates work covered by the following copyright and permission
// notice:
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
//
//===----------------------------------------------------------------------===//

#ifndef _ONEDPL_UTILS_RANGES_H
#define _ONEDPL_UTILS_RANGES_H

#include <tuple>       // std::get, make_tuple
#include <cstdint>     // std::uint8_t
#include <cstddef>     // std::size_t, std::ptrdiff_t
#include <utility>     // std::declval
#include <iterator>    // std::iterator_traits
#include <type_traits> // std::decay_t, std::remove_cv_t, std::remove_reference_t, std::invoke_result_t, ...
#include <cassert>     // assert

#if _ONEDPL_CPP20_RANGES_PRESENT
#    include <ranges>   // std::ranges::sized_range, std::ranges::range_size_t
#    include <concepts> // for std::default_initializable
#endif

#include "iterator_defs.h"
#include "iterator_impl.h"

namespace std::__onedpl
{
namespace __ranges
{
#if _ONEDPL_CPP20_RANGES_PRESENT
template <typename _Range>
auto
__begin(_Range&& __rng) -> decltype(std::ranges::begin(std::forward<_Range>(__rng)))
{
    return std::ranges::begin(std::forward<_Range>(__rng));
}
#else
template <typename _Range>
auto
__begin(_Range&& __rng) -> decltype(__rng.begin())
{
    return __rng.begin();
}
#endif

#if _ONEDPL_CPP20_RANGES_PRESENT
template <typename _Range>
auto
__end(_Range&& __rng) -> decltype(std::ranges::end(std::forward<_Range>(__rng)))
{
    return std::ranges::end(std::forward<_Range>(__rng));
}
#else
template <typename _Range>
auto
__end(_Range&& __rng) -> decltype(__rng.end())
{
    return __rng.end();
}
#endif

#if _ONEDPL_CPP20_RANGES_PRESENT
template <typename _Range>
auto
__size(_Range&& __rng) -> decltype(std::ranges::size(std::forward<_Range>(__rng)))
{
    return std::ranges::size(std::forward<_Range>(__rng));
}
#else
template <typename _R, typename = void>
struct __has_size : std::false_type
{
};

template <typename _R>
struct __has_size<_R, std::void_t<decltype(std::declval<_R>().size())>> : std::true_type
{
};

template <typename _Range>
std::enable_if_t<__has_size<_Range>::value, decltype(std::declval<_Range>().size())>
__size(_Range&& __rng)
{
    return __rng.size();
}

template <typename _Range>
std::enable_if_t<!__has_size<_Range>::value, decltype(__end(std::declval<_Range>()) - __begin(std::declval<_Range>()))>
__size(_Range&& __rng)
{
    return __end(__rng) - __begin(__rng);
}
#endif

// Returns std::tuple with begin and end of the range
template <typename _Range>
auto
__bounds(_Range&& __rng)
{
    const auto __n = __size(__rng);
    auto __first = __begin(__rng);

    return std::make_tuple(__first, __first + __n);
}

// Return std::tuple with begin and size of the range
template <typename _Range>
auto
__begin_and_size(_Range&& __rng)
{
    const auto __n = __size(__rng);
    auto __first = __begin(__rng);

    return std::make_tuple(__first, __n);
}

// Returns std::tuple with begin, end and size of the range
template <typename _Range>
auto
__bounds_and_size(_Range&& __rng)
{
    const auto __n = __size(__rng);
    auto __first = __begin(__rng);

    return std::make_tuple(__first, __first + __n, __n);
}

#if _ONEDPL_CPP20_RANGES_PRESENT
template <typename _Range>
bool
__empty(_Range&& __rng)
{
    return std::ranges::empty(__rng);
}
#else
template <typename _R, typename = void>
struct __has_empty : std::false_type
{
};

template <typename _R>
struct __has_empty<_R, std::void_t<decltype(std::declval<_R>().empty())>> : std::true_type
{
};

template <typename _Range>
std::enable_if_t<__has_empty<_Range>::value, bool>
__empty(_Range&& __rng)
{
    return __rng.empty();
}

template <typename _Range>
std::enable_if_t<!__has_empty<_Range>::value, bool>
__empty(_Range&& __rng)
{
    return __size(__rng) == 0;
}
#endif

} // namespace __ranges

namespace __internal
{

template <typename _R>
auto
get_value_type(int) -> typename ::std::decay_t<_R>::value_type;

template <typename _R>
auto
get_value_type(long) -> typename std::iterator_traits<
                         std::decay_t<decltype(__onedpl::__ranges::__begin(std::declval<_R&>()))>>::value_type;

template <typename _It>
auto
get_value_type(long long) -> typename ::std::iterator_traits<_It>::value_type;

template <typename _R>
auto
get_value_type(...)
{
    //static_assert should always fail when this overload is chosen, so its condition must depend on
    //the template parameter and evaluate to false
    static_assert(std::is_same_v<_R, void>,
        "error: the range has no 'value_type'; define an alias or typedef named 'value_type' in the range class");
}

template <typename _R>
using __value_t = decltype(__onedpl::__internal::get_value_type<_R>(0));

template <typename _Proj, typename _R>
using __key_t = ::std::remove_cv_t<::std::remove_reference_t<::std::invoke_result_t<_Proj&, __value_t<_R>>>>;

#if _ONEDPL_CPP20_RANGES_PRESENT
//The following '__range_size' type trait should be used in only the context with std::common_type
//together with a sized range.
template <typename R>
struct __range_size {
    using type = std::uint8_t;
};

template <std::ranges::sized_range R>
struct __range_size<R> {
    using type = std::ranges::range_size_t<R>;
};

template <typename _R>
using __range_size_t = typename __range_size<_R>::type;

#endif //_ONEDPL_CPP20_RANGES_PRESENT

template <typename _R>
auto
__check_size(int) -> decltype(__get_buffer_size(std::declval<_R&>()));

template <typename _R>
auto
__check_size(long) -> decltype(__onedpl::__ranges::__size(std::declval<_R&>()));

template <typename _It>
auto
__check_size(long long) -> typename std::iterator_traits<_It>::difference_type;

template <typename _R>
auto
__check_size(...)
{
    //static_assert should always fail when this overload is chosen, so its condition must depend on
    //the template parameter and evaluate to false
    static_assert(
        std::is_same_v<_R, void>,
        "error: unable to determine the size of the range; the range must provide a 'get_count()' or 'size()' member, "
        "or otherwise support size determination (e.g., via std::ranges::size or by supporting begin/end for distance "
        "calculation)");
}

template <typename _R>
using __difference_t = std::make_signed_t<decltype(__check_size<_R>(0))>;

} //namespace __internal

#if _ONEDPL_CPP20_RANGES_PRESENT
#    if _ONEDPL_CPP26_DEFAULT_VALUE_TYPE_PRESENT
template <std::indirectly_readable I, std::indirectly_regular_unary_invocable<I> Proj>
using projected_value_t = std::projected_value_t<I, Proj>;
#    else
template <std::indirectly_readable I, std::indirectly_regular_unary_invocable<I> Proj>
using projected_value_t = std::remove_cvref_t<std::invoke_result_t<Proj&, std::iter_value_t<I>&>>;
#    endif
#endif //_ONEDPL_CPP20_RANGES_PRESENT

namespace __ranges
{

template <typename... _Rng>
using __common_size_t = std::common_type_t<std::make_unsigned_t<decltype(__size(std::declval<_Rng>()))>...>;

template <std::size_t _RngIndex>
struct __nth_range_size
{
  private:
    template <std::size_t _RngIndexCurrent, typename _Range, typename... _Ranges>
    auto
    __nth_range_size_impl(const _Range& __rng, const _Ranges&... __rngs) const
    {
        if constexpr (_RngIndexCurrent == _RngIndex)
            return __size(__rng);
        else
            return __nth_range_size_impl<_RngIndexCurrent + 1>(__rngs...);
    }

  public:
    template <typename... _Ranges>
    auto
    operator()(const _Ranges&... __rngs) const
    {
        static_assert(_RngIndex < sizeof...(_Ranges));
        return __nth_range_size_impl<0>(__rngs...);
    }
};

using __first_size_calc = __nth_range_size<0>;
using __second_size_calc = __nth_range_size<1>;

struct __min_size_calc
{
    template <typename... _Ranges>
    auto
    operator()(const _Ranges&... __rngs) const
    {
        using _Size = std::make_unsigned_t<std::common_type_t<__onedpl::__internal::__difference_t<_Ranges>...>>;
        return std::min({_Size(__onedpl::__ranges::__size(__rngs))...});
    }
};

// helpers to check implement "has_base"
template <typename U>
auto
__test_pipeline_object(int) -> decltype(::std::declval<U>().base(), ::std::true_type{});

template <typename U>
auto
__test_pipeline_object(...) -> ::std::false_type;

// has_base check definition
template <typename _Range>
struct __is_pipeline_object : decltype(__test_pipeline_object<_Range>(0))
{
};

// Recursive helper
template <typename _Range, typename = void>
struct __pipeline_base
{
    using type = _Range;
};

template <typename _Range>
struct __pipeline_base<_Range, ::std::enable_if_t<__is_pipeline_object<_Range>::value>>
{
    using type = typename __pipeline_base<::std::decay_t<decltype(::std::declval<_Range>().base())>>::type;
};

//__pipeline_base_range
template <typename _Range, typename = void>
struct __pipeline_base_range
{
    _Range _M_rng;
    using next_layer_view_t = _Range;

    __pipeline_base_range(_Range r) : _M_rng(r) {}
    constexpr _Range
    base_range()
    {
        return _M_rng;
    }
};

// use ::std::conditional to understand what class to inherit from
template <typename _Range>
struct __pipeline_base_range<_Range, ::std::enable_if_t<__is_pipeline_object<_Range>::value>>
{
    _Range _M_rng;
    using next_layer_view_t = decltype(std::declval<_Range>().base());

    __pipeline_base_range(_Range r) : _M_rng(r) {}
    constexpr auto
    base_range() -> decltype(__pipeline_base_range<decltype(_M_rng.base())>(_M_rng.base()).base_range())
    {
        return __pipeline_base_range<decltype(_M_rng.base())>(_M_rng.base()).base_range();
    }
};

template <typename _TupleType, typename _F, ::std::size_t... _Ip>
void
invoke(const _TupleType& __t, _F __f, ::std::index_sequence<_Ip...>)
{
    __f(::std::get<_Ip>(__t)...);
}

template <typename... _Ranges>
class __zip_view
{
    static_assert(sizeof...(_Ranges) > 0, "Cannot instantiate __zip_view with empty template parameter pack");

    using __tuple_ranges_t = __onedpl::__internal::tuple<_Ranges...>;

    template <typename _Idx, ::std::size_t... _Ip>
    auto
    make_reference(__tuple_ranges_t __t, _Idx __i, ::std::index_sequence<_Ip...>) const
        -> decltype(__onedpl::__internal::tuple<decltype(::std::declval<_Ranges&>().operator[](__i))...>(
            ::std::get<_Ip>(__t).operator[](__i)...))
    {
        return __onedpl::__internal::tuple<decltype(::std::declval<_Ranges&>().operator[](__i))...>(
            ::std::get<_Ip>(__t).operator[](__i)...);
    }

  public:
    using value_type = __onedpl::__internal::tuple<__onedpl::__internal::__value_t<_Ranges>...>;
    static constexpr ::std::size_t __num_ranges = sizeof...(_Ranges);

    explicit __zip_view(_Ranges... __args) : __m_ranges(__args...) {}

    auto
    size() const
    {
        return __onedpl::__ranges::__size(std::get<0>(__m_ranges));
    }

    //TODO: C++ Standard states that the operator[] index should be the __diff_type of the underlying range.
    template <typename _Idx>
    constexpr auto operator[](_Idx __i) const
        -> decltype(make_reference(::std::declval<__tuple_ranges_t>(), __i, ::std::make_index_sequence<__num_ranges>()))
    {
        return make_reference(__m_ranges, __i, ::std::make_index_sequence<__num_ranges>());
    }

    bool
    empty() const
    {
        return size() == 0;
    }

    __tuple_ranges_t
    base() const
    {
        return __m_ranges;
    }

  private:
    __tuple_ranges_t __m_ranges;
};

template <typename... _Views>
auto
__make_zip_view(_Views... args)
{
    return __zip_view<_Views...>(args...);
}

// a custom view, over a pair of "passed directly" iterators
template <typename _Iterator>
class __guard_view
{
    using __diff_type = typename ::std::iterator_traits<_Iterator>::difference_type;

  public:
    using value_type = typename ::std::iterator_traits<_Iterator>::value_type;

    __guard_view(_Iterator __first = _Iterator(), __diff_type __n = 0) : _M_p(__first), _M_count(__n) {}
    __guard_view(_Iterator __first, _Iterator __last) : _M_p(__first), _M_count(__last - __first) {}

    _Iterator
    begin() const
    {
        return _M_p;
    }

    _Iterator
    end() const
    {
        return begin() + size();
    }

    //TODO: to be consistent with C++ standard, this _Idx should be changed to __diff_type of underlying iterator
    template <typename _Idx>
    auto operator[](_Idx __i) const -> decltype(begin()[__i])
    {
        return begin()[__i];
    }

    __diff_type
    size() const
    {
        return _M_count;
    }
    bool
    empty() const
    {
        return size() == 0;
    }

  private:
    _Iterator _M_p;     // a iterator (pointer)  to data in memory
    __diff_type _M_count; // size of the data
};

//It is kind of pseudo-view for reverse_view support.
template <typename _R>
struct __reverse_view_simple
{
    using value_type = __onedpl::__internal::__value_t<_R>;

    _R __r;

    __reverse_view_simple(_R __rng) : __r(__rng) {}

    //TODO: to be consistent with C++ standard, this _Idx should be changed to __diff_type of underlying range
    template <typename _Idx>
    auto operator[](_Idx __i) const -> decltype(__r[__i])
    {
        return __r[size() - __i - 1];
    }

    auto
    size() const -> decltype(__onedpl::__ranges::__size(__r))
    {
        return __onedpl::__ranges::__size(__r);
    }

    bool
    empty() const
    {
        return __onedpl::__ranges::__empty(__r);
    }

    auto
    base() const -> decltype(__r)
    {
        return __r;
    }
};

//It is kind of pseudo-view for take_view support. We assume that the underlying range will not shrink
//after creation of the view to favor performance.
template <typename _R, typename _Size>
struct __take_view_simple
{
    using value_type = __onedpl::__internal::__value_t<_R>;

    _R __r;
    _Size __n;

    __take_view_simple(_R __rng, _Size __size) : __r(__rng), __n(__size)
    {
        assert(__n >= 0 && __n <= __onedpl::__ranges::__size(__r));
    }

    //TODO: to be consistent with C++ standard, this _Idx should be changed to __diff_type of underlying range
    template <typename _Idx>
    auto operator[](_Idx __i) const -> decltype(__r[__i])
    {
        return __r[__i];
    }

    _Size
    size() const
    {
        assert(__n <= __onedpl::__ranges::__size(__r));
        return __n;
    }

    bool
    empty() const
    {
        return size() == 0;
    }

    auto
    base() const -> decltype(__r)
    {
        return __r;
    }
};

//It is kind of pseudo-view for drop_view support. We assume that the underlying range will not shrink
//after creation of the view to favor performance.
template <typename _R, typename _Size>
struct __drop_view_simple
{
    using value_type = __onedpl::__internal::__value_t<_R>;

    _R __r;
    _Size __n;

    __drop_view_simple(_R __rng, _Size __size) : __r(__rng), __n(__size)
    {
        assert(__n >= 0 && __n <= __onedpl::__ranges::__size(__r));
    }

    template <typename _Rng = _R>
    auto
    begin() const -> decltype(__begin(std::declval<const _Rng&>()) + std::declval<_Size>())
    {
        return __begin(__r) + __n;
    }

    template <typename _Rng = _R>
    auto
    end() const -> decltype(__end(std::declval<const _Rng&>()))
    {
        return __end(__r);
    }

    //TODO: to be consistent with C++ standard, this _Idx should be changed to __diff_type of underlying range
    template <typename _Idx>
    auto operator[](_Idx __i) const -> decltype(__r[__i])
    {
        return __r[__n + __i];
    }

    _Size
    size() const
    {
        assert(__onedpl::__ranges::__size(__r) >= __n);
        return __onedpl::__ranges::__size(__r) - __n;
    }

    bool
    empty() const
    {
        return size() == 0;
    }

    auto
    base() const -> decltype(__r)
    {
        return __r;
    }
};

//__replicate_start_view_simple inserts replicates of the first element m times, then continues with the range as normal.
// For counting iterator range {0,1,2,3,4,5,...}, and __replicate_count = 3, the result is {0,0,0,0,1,2,3,4,5,...}
template <typename _R, typename _Size>
struct __replicate_start_view_simple
{
    using value_type = __onedpl::__internal::__value_t<_R>;

    _R __r;
    _Size __repl_count;

    __replicate_start_view_simple(_R __rng, _Size __replicate_count) : __r(__rng), __repl_count(__replicate_count)
    {
        assert(__repl_count >= 0);
    }

    //TODO: to be consistent with C++ standard, this _Idx should be changed to __diff_type of underlying range
    template <typename _Idx>
    auto operator[](_Idx __i) const -> decltype(__r[__i])
    {
        return (__i < __repl_count) ? __r[0] : __r[__i - __repl_count];
    }

    _Size
    size() const
    {
        // if base range is empty, replication does not extend the valid size
        return __onedpl::__ranges::__empty(__r) ? 0 : __onedpl::__ranges::__size(__r) + __repl_count;
    }

    bool
    empty() const
    {
        return size() == 0;
    }

    auto
    base() const -> decltype(__r)
    {
        return __r;
    }
};

//It is kind of pseudo-view for transfom_iterator support.
template <typename _R, typename _F>
struct __transform_view_simple
{
    using value_type = ::std::decay_t<::std::invoke_result_t<_F&, decltype(::std::declval<_R&>()[0])>>;

    _R __r;
    _F __f;

    //TODO: to be consistent with C++ standard, this _Idx should be changed to __diff_type of underlying range
    template <typename _Idx>
    auto operator[](_Idx __i) const -> decltype(__f(__r[__i]))
    {
        return __f(__r[__i]);
    }

    auto
    size() const -> decltype(__onedpl::__ranges::__size(__r))
    {
        return __onedpl::__ranges::__size(__r);
    }

    bool
    empty() const
    {
        return __onedpl::__ranges::__empty(__r);
    }

    auto
    base() const -> decltype(__r)
    {
        return __r;
    }
};

template <typename _Map>
auto
__test_map_view(int) -> decltype(::std::declval<_Map>()[0], ::std::true_type{});

template <typename _Map>
auto
__test_map_view(...) -> ::std::false_type;

//pseudo-checking on viewable range concept
template <typename _Map>
struct __is_map_view : decltype(__test_map_view<_Map>(0))
{
};

//It is kind of pseudo-view for permutation_iterator support.
template <typename _Source, typename _M, typename = void>
struct _Permutation_view_simple;

//permutation view: specialization for an index map functor
//size of such view  is specified by a caller
template <typename _Source, typename _M>
struct _Permutation_view_simple<_Source, _M, ::std::enable_if_t<__onedpl::__internal::__is_functor<_M>>>
{
    using value_type = __onedpl::__internal::__value_t<_Source>;
    using _Size = __onedpl::__internal::__difference_t<_Source>;

    _Source __src; //Iterator (pointer) or unreachable range
    _M __map_fn;
    _Size __size;

    _Permutation_view_simple(_Source __data, _M __m, _Size __s) : __src(__data), __map_fn(__m), __size(__s) {}

    //TODO: to be consistent with C++ standard, this _Idx should be changed to __diff_type of underlying range
    template <typename _Idx>
    decltype(auto)
    operator[](_Idx __i) const
    {
        return __src[__map_fn(__i)];
    }

    auto
    size() const
    {
        return __size;
    }

    bool
    empty() const
    {
        return size() == 0;
    }

    auto
    base() const
    {
        return __src;
    }
};

//permutation view: specialization for a map view (a viewable range concept)
//size of such view  is specified by size of the map view (permutation range)
template <typename _Source, typename _M>
struct _Permutation_view_simple<_Source, _M, ::std::enable_if_t<__is_map_view<_M>::value>>
{
    using value_type = __onedpl::__internal::__value_t<_Source>;

    _Source __src; //Iterator (pointer) or unreachable range
    _M __map;      //permutation range

    _Permutation_view_simple(_Source __data, _M __m) : __src(__data), __map(__m) {}

    //TODO: to be consistent with C++ standard, this _Idx should be changed to __diff_type of underlying range
    template <typename _Idx>
    decltype(auto)
    operator[](_Idx __i) const
    {
        return __src[__map[__i]];
    }

    auto
    size() const
    {
        return __map.size();
    }

    bool
    empty() const
    {
        return size() == 0;
    }

    auto
    base() const
    {
        return __onedpl::__internal::make_tuple(__src, __map);
    }
};

//permutation discard view:
struct _Permutation_discard_view
{
    using value_type = __onedpl::__internal::_Ignore_copyable;
    using difference_type = ::std::ptrdiff_t;
    difference_type _M_count;

    _Permutation_discard_view(difference_type __n) : _M_count(__n) {}

    __onedpl::__internal::_Ignore_copyable operator[](difference_type) const { return __onedpl::__internal::ignore; }

    difference_type
    size() const
    {
        return _M_count;
    }

    bool
    empty() const
    {
        return size() == 0;
    }
};

template <typename _R, typename = void>
struct __has_subscription_op : std::false_type
{
};

template <typename _R>
struct __has_subscription_op<_R, std::void_t<decltype(std::declval<_R>().operator[](0))>> : std::true_type
{
};

template <typename _Range, typename = std::enable_if_t<__has_subscription_op<_Range>::value>>
_Range&&
__get_subscription_view(_Range&& __rng)
{
    // If the range supports operator[], return it as is
    return std::forward<_Range>(__rng);
}

#if _ONEDPL_CPP20_RANGES_PRESENT
template <std::ranges::view _View>
    requires std::ranges::random_access_range<_View>
struct __subscription_impl_view_simple : std::ranges::view_interface<__subscription_impl_view_simple<_View>>
{
    static_assert(!__has_subscription_op<_View>::value,
                  "The usage of __subscription_impl_view_simple prohibited if _View::operator[] implemented");

    _View __base;

    constexpr __subscription_impl_view_simple()
        requires std::default_initializable<_View>
    = default;

    constexpr explicit __subscription_impl_view_simple(_View __view) : __base(std::move(__view)) {}

    constexpr auto
    begin() const
    {
        return __begin(__base);
    }

    constexpr auto
    end() const
    {
        return __end(__base);
    }

    constexpr auto
    size() const
    {
        return __size(__base);
    }

    constexpr _View
    base() const
    {
        return __base;
    }
};

template <typename _View, typename _ViewInstance = std::remove_cvref_t<_View>>
    requires(!__has_subscription_op<_ViewInstance>::value) && std::ranges::view<_ViewInstance> &&
            std::ranges::random_access_range<_ViewInstance>
auto
__get_subscription_view(_View&& __view)
{
    // If the view doesn't support operator[], wrap it with __subscription_impl_view_simple
    // to provide operator[] access and extend lifetime if necessary (for temporary ranges).
    return __subscription_impl_view_simple<_ViewInstance>(__view);
}
#endif // _ONEDPL_CPP20_RANGES_PRESENT

} // namespace __ranges
} // namespace std::__onedpl

#if _ONEDPL_CPP20_RANGES_PRESENT
template <typename _Rng, typename _Size>
constexpr bool std::ranges::enable_view<std::__onedpl::__ranges::__drop_view_simple<_Rng, _Size>> = true;
#endif

#endif // _ONEDPL_UTILS_RANGES_H
