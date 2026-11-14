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

#ifndef _ONEDPL_GLUE_ALGORITHM_RANGES_IMPL_H
#define _ONEDPL_GLUE_ALGORITHM_RANGES_IMPL_H

#include <utility>
#include <cassert>
#include "functional_impl.h" // for __onedpl::identity
#if _ONEDPL_CPP20_RANGES_PRESENT
#    include <ranges>
#    include <type_traits>
#    include <iterator>
#    include <algorithm> // std::ranges::sort, std::ranges::stable_sort
#    include <concepts>  // for std::copy_constructible, std::indirectly_unary_invocable, std::indirectly_writable
#endif

#include "utils_ranges.h" // __difference_t, __bounds

#include "execution_defs.h"
#include "oneapi/dpl/pstl/ranges_defs.h"
#include "set_algorithms_utils.h" // for __set_difference_return_t

#if _ONEDPL_CPP20_RANGES_PRESENT
#    include "algorithm_ranges_impl.h"
#endif

#if _ONEDPL_HETERO_BACKEND
#    include "hetero/algorithm_ranges_impl_hetero.h"
#    include "hetero/algorithm_impl_hetero.h" //TODO: for __brick_copy
#endif

namespace std::__onedpl
{

#if _ONEDPL_CPP20_RANGES_PRESENT
namespace ranges
{

// [alg.foreach]

struct __internal::__for_each_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirectly_unary_invocable<std::projected<std::ranges::iterator_t<_R>, _Proj>>  _Fun>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Fun __f, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        __onedpl::__internal::__ranges::__pattern_for_each(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __r, __f, __proj);

        return {std::ranges::begin(__r) + std::ranges::size(__r)};
    }
}; //__for_each_fn
inline constexpr __internal::__for_each_fn for_each;

// [alg.transform]

struct __internal::__transform_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R,
             std::ranges::random_access_range _OutRange, std::copy_constructible _F, typename _Proj = std::identity>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
        && std::ranges::sized_range<_OutRange> && std::indirectly_writable<std::ranges::iterator_t<_OutRange>,
                 std::indirect_result_t<_F&, std::projected<std::ranges::iterator_t<_R>, _Proj>>>

    std::ranges::unary_transform_result<std::ranges::borrowed_iterator_t<_R>, std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _OutRange&& __out_r, _F __op, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);

        using _Size = std::common_type_t<std::ranges::range_size_t<_R>, std::ranges::range_size_t<_OutRange>>;
        const _Size __size = std::ranges::min((_Size)std::ranges::size(__r), (_Size)std::ranges::size(__out_r));

        __onedpl::__internal::__ranges::__pattern_transform(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
            std::ranges::take_view(__r, __size), std::ranges::take_view(__out_r, __size), __op, __proj);

        return {std::ranges::begin(__r) + __size, std::ranges::begin(__out_r) +  __size};
    }

    template<typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
             std::ranges::random_access_range _OutRange, std::copy_constructible _F, typename _Proj1 = std::identity,
             typename _Proj2 = std::identity>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && (std::ranges::sized_range<_R1>
        || std::ranges::sized_range<_R2>) && std::ranges::sized_range<_OutRange>
        && std::indirectly_writable<std::ranges::iterator_t<_OutRange>,
            std::indirect_result_t<_F&, std::projected<std::ranges::iterator_t<_R1>, _Proj1>,
            std::projected<std::ranges::iterator_t<_R2>, _Proj2>>>

    std::ranges::binary_transform_result<std::ranges::borrowed_iterator_t<_R1>, std::ranges::borrowed_iterator_t<_R2>,
        std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _OutRange&& __out_r, _F __binary_op,
               _Proj1 __proj1 = {}, _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);

        using _Size = std::common_type_t<__onedpl::__internal::__range_size_t<_R1>,
            __onedpl::__internal::__range_size_t<_R2>, std::ranges::range_size_t<_OutRange>>;
        _Size __size = std::ranges::size(__out_r);
        if constexpr(std::ranges::sized_range<_R1>)
            __size = std::ranges::min(__size, (_Size)std::ranges::size(__r1));
        if constexpr(std::ranges::sized_range<_R2>)
            __size = std::ranges::min(__size, (_Size)std::ranges::size(__r2));

        //take_view doesn't make unsized range sized, so subrange is used below
        __onedpl::__internal::__ranges::__pattern_transform(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
            std::ranges::subrange(std::ranges::begin(__r1), std::ranges::begin(__r1) + __size),
            std::ranges::subrange(std::ranges::begin(__r2), std::ranges::begin(__r2) + __size),
            std::ranges::take_view(__out_r, __size), __binary_op, __proj1, __proj2);

        return {std::ranges::begin(__r1) + __size, std::ranges::begin(__r2) + __size, std::ranges::begin(__out_r) + __size};
    }
}; //__transform_fn
inline constexpr __internal::__transform_fn transform;

// [alg.find]

struct __internal::__find_if_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_find_if(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __pred, __proj);
    }
}; //__find_if_fn
inline constexpr __internal::__find_if_fn find_if;

struct __internal::__find_if_not_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        return __onedpl::ranges::find_if(std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__not_pred<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _Pred>>(__pred),
            __proj);
    }
}; //__find_if_not_fn
inline constexpr __internal::__find_if_not_fn find_if_not;

struct __internal::__find_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              typename _T = __onedpl::projected_value_t<std::ranges::iterator_t<_R>, _Proj>>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> &&
                 std::indirect_binary_predicate<std::ranges::equal_to,
                                                std::projected<std::ranges::iterator_t<_R>, _Proj>, const _T*>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, const _T& __value, _Proj __proj = {}) const
    {
        return __onedpl::ranges::find_if(
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__ranges_equal_value<
                __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _T>, std::identity>{__value},
            __proj);
    }
}; //__find_fn
inline constexpr __internal::__find_fn find;

// [alg.find.last]

struct __internal::__find_last_if_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R>
    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        std::ranges::reverse_view __reverse_r{__r};

        auto __res = __onedpl::ranges::find_if(std::forward<_ExecutionPolicy>(__exec), __reverse_r, __pred, __proj);

        auto __last = std::ranges::begin(__r) + std::ranges::size(__r);
        return {(__res == __reverse_r.end()) ? __last : __res.base() - 1, __last};
    }
}; //__find_last_if_fn
inline constexpr __internal::__find_last_if_fn find_last_if;

struct __internal::__find_last_if_not_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R>
    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        return __onedpl::ranges::find_last_if(std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__not_pred<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _Pred>>(__pred),
            __proj);
    }
}; //__find_last_if_not_fn
inline constexpr __internal::__find_last_if_not_fn find_last_if_not;

struct __internal::__find_last_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              typename _T = __onedpl::projected_value_t<std::ranges::iterator_t<_R>, _Proj>>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> &&
                 std::indirect_binary_predicate<std::ranges::equal_to,
                                                std::projected<std::ranges::iterator_t<_R>, _Proj>, const _T*>
    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, const _T& __value, _Proj __proj = {}) const
    {
        return __onedpl::ranges::find_last_if(
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__ranges_equal_value<
                __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _T>, std::identity>{__value},
            __proj);
    }
}; //__find_last_fn
inline constexpr __internal::__find_last_fn find_last;

// [alg.find.first.of]

struct __internal::__find_first_of_fn
{

    template<typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
             typename _Pred = std::ranges::equal_to, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
        && std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2>
        && std::indirectly_comparable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>, _Pred, _Proj1, _Proj2>

    std::ranges::borrowed_iterator_t<_R1>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Pred __pred = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_find_first_of(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            __pred, __proj1, __proj2);
    }
}; //__find_first_of_fn
inline constexpr __internal::__find_first_of_fn find_first_of;

// [alg.find.end]

struct __internal::__find_end_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
             typename _Pred = std::ranges::equal_to, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
        && std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2>
        && std::indirectly_comparable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>, _Pred, _Proj1, _Proj2>

    std::ranges::borrowed_subrange_t<_R1>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Pred __pred = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_find_end(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            __pred, __proj1, __proj2);
    }
}; //__find_end_fn
inline constexpr __internal::__find_end_fn find_end;

// [alg.any.of]

struct __internal::__any_of_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
    bool
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_any_of(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __pred, __proj);
    }
}; //__any_of_fn
inline constexpr __internal::__any_of_fn any_of;

// [alg.all.of]

struct __internal::__all_of_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
    bool
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        return !__onedpl::ranges::any_of(std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__not_pred<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _Pred>>(__pred),
            __proj);
    }
}; //__all_of_fn
inline constexpr __internal::__all_of_fn all_of;

// [alg.none.of]

struct __internal::__none_of_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
    bool
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        return !__onedpl::ranges::any_of(std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __pred, __proj);
    }
}; //__none_of_fn
inline constexpr __internal::__none_of_fn none_of;

// [alg.adjacent.find]

struct __internal::__adjacent_find_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_binary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>,
                                             std::projected<std::ranges::iterator_t<_R>, _Proj>>
                  _Pred = std::ranges::equal_to>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_adjacent_find_ranges(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __pred, __proj);
    }
}; //__adjacent_find_fn
inline constexpr __internal::__adjacent_find_fn adjacent_find;

// [alg.search]

struct __internal::__search_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              typename _Pred = std::ranges::equal_to, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::indirectly_comparable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>, _Pred, _Proj1,
                                            _Proj2>
    std::ranges::borrowed_subrange_t<_R1>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Pred __pred = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_search(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2), __pred, __proj1,
            __proj2);
    }
}; //__search_fn
inline constexpr __internal::__search_fn search;

struct __internal::__search_n_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Pred = std::ranges::equal_to,
              typename _Proj = std::identity,
              typename _T = __onedpl::projected_value_t<std::ranges::iterator_t<_R>, _Proj>>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> &&
                 std::indirectly_comparable<std::ranges::iterator_t<_R>, const _T*, _Pred, _Proj>
    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, std::ranges::range_difference_t<_R> __count, const _T& __value,
               _Pred __pred = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_search_n(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __count, __value, __pred, __proj);
    }
}; //__search_n_fn
inline constexpr __internal::__search_n_fn search_n;

// [alg.contains]

struct __internal::__contains_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              typename _T = __onedpl::projected_value_t<std::ranges::iterator_t<_R>, _Proj>>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> &&
                 std::indirect_binary_predicate<std::ranges::equal_to,
                                                std::projected<std::ranges::iterator_t<_R>, _Proj>, const _T*>
    bool
    operator()(_ExecutionPolicy&& __exec, _R&& __r, const _T& __value, _Proj __proj = {}) const
    {
        // To ensure no dangling iterator is returned, __r may not be forwarded
        return __onedpl::ranges::find(std::forward<_ExecutionPolicy>(__exec), __r, __value, __proj)
               != std::ranges::end(__r);
    }
};
inline constexpr __internal::__contains_fn contains;

struct __internal::__contains_subrange_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              typename _Pred = std::ranges::equal_to, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::indirectly_comparable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>,
                                            _Pred, _Proj1, _Proj2>
    bool
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Pred __pred = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        // To ensure no dangling subrange is returned, __r1 may not be forwarded
        return std::ranges::empty(__r2) || !(__onedpl::ranges::search(std::forward<_ExecutionPolicy>(__exec), __r1, __r2,
                                                                 __pred, __proj1, __proj2).empty());
    }
};
inline constexpr __internal::__contains_subrange_fn contains_subrange;

// [alg.count]

struct __internal::__count_if_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>

    std::ranges::range_difference_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_count_if(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __pred, __proj);
    }
}; //__count_if_fn
inline constexpr __internal::__count_if_fn count_if;

struct __internal::__count_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             typename _T = __onedpl::projected_value_t<std::ranges::iterator_t<_R>, _Proj>>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
        && std::indirect_binary_predicate<std::ranges::equal_to, std::projected<std::ranges::iterator_t<_R>, _Proj>,
                                          const _T*>
    std::ranges::range_difference_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, const _T& __value, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_count(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __value, __proj);
    }
}; //__count_fn
inline constexpr __internal::__count_fn count;

// [alg.equal]

struct __internal::__equal_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
             typename _Pred = std::ranges::equal_to, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
           && (std::ranges::sized_range<_R1> || std::ranges::sized_range<_R2>)
           && std::indirectly_comparable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>, _Pred, _Proj1,
           _Proj2>
    bool
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Pred __pred = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        if constexpr(!std::ranges::sized_range<_R1> || !std::ranges::sized_range<_R2>)
            return false;
        else
        {
            const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
            return __onedpl::__internal::__ranges::__pattern_equal(__dispatch_tag,
                std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2), __pred,
                __proj1, __proj2);
        }
    }
}; //__equal_fn
inline constexpr __internal::__equal_fn equal;

// [alg.lex.comparison]

struct __internal::__lex_compare_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              typename _Proj1 = std::identity, typename _Proj2 = std::identity,
              std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R1>, _Proj1>,
                                              std::projected<std::ranges::iterator_t<_R2>, _Proj2>>
                  _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2>
    bool
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Comp __comp = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_lexicographical_compare(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            __comp, __proj1, __proj2);
    }
};
inline constexpr __internal::__lex_compare_fn lexicographical_compare;

// [is.sorted]

struct __internal::__is_sorted_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>>
             _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
    bool
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_is_sorted(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj);
    }
}; //__is_sorted_fn
inline constexpr __internal::__is_sorted_fn is_sorted;

struct __internal::__is_sorted_until_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>>
             _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        auto __last = std::ranges::begin(__r) + std::ranges::size(__r);

        auto __it = __onedpl::ranges::adjacent_find(std::forward<_ExecutionPolicy>(__exec), __r,
                                                       __onedpl::__internal::__reorder_pred<_Comp>(__comp), __proj);
        return __it == __last ? __last : ++__it;
    }
}; //__is_sorted_until_fn
inline constexpr __internal::__is_sorted_until_fn is_sorted_until;

// [stable.sort]

struct __internal::__stable_sort_leaf
{
    template <typename... Args>
    auto
    operator()(Args&&... __args) const
    {
        return std::ranges::stable_sort(std::forward<decltype(__args)>(__args)...);
    }
};

struct __internal::__stable_sort_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Comp = std::ranges::less,
              typename _Proj = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::sortable<std::ranges::iterator_t<_R>, _Comp, _Proj>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_sort_ranges(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj,
            __internal::__stable_sort_leaf{});
    }
}; //__stable_sort_fn
inline constexpr __internal::__stable_sort_fn stable_sort;

// [sort]

struct __internal::__sort_leaf
{
    template <typename... Args>
    auto
    operator()(Args&&... __args) const
    {
        return std::ranges::sort(std::forward<Args>(__args)...);
    }
};

struct __internal::__sort_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Comp = std::ranges::less,
              typename _Proj = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::sortable<std::ranges::iterator_t<_R>, _Comp, _Proj>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_sort_ranges(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj,
            __internal::__sort_leaf{});
    }
}; //__sort_fn
inline constexpr __internal::__sort_fn sort;

struct __internal::__partial_sort_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Comp = std::ranges::less,
              typename _Proj = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::sortable<std::ranges::iterator_t<_R>, _Comp, _Proj>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, std::ranges::iterator_t<_R> __middle, _Comp __comp = {},
               _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_partial_sort_ranges(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __middle, __comp, __proj);
    }
}; //__partial_sort_fn
inline constexpr __internal::__partial_sort_fn partial_sort;

struct __internal::__partial_sort_copy_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, std::ranges::random_access_range _OutR,
              typename _Comp = std::ranges::less, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::ranges::sized_range<_OutR> &&
                 std::indirectly_copyable<std::ranges::iterator_t<_R>, std::ranges::iterator_t<_OutR>> &&
                 std::sortable<std::ranges::iterator_t<_OutR>, _Comp, _Proj2> &&
                 std::indirect_strict_weak_order<_Comp, std::projected<std::ranges::iterator_t<_R>, _Proj1>,
                                                 std::projected<std::ranges::iterator_t<_OutR>, _Proj2>>
    std::ranges::partial_sort_copy_result<std::ranges::borrowed_iterator_t<_R>, std::ranges::borrowed_iterator_t<_OutR>>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _OutR&& __result, _Comp __comp = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_partial_sort_copy_ranges(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            std::forward<_OutR>(__result), __comp, __proj1, __proj2);
    }
}; //__partial_sort_copy_fn
inline constexpr __internal::__partial_sort_copy_fn partial_sort_copy;

// [is.heap]

struct __internal::__is_heap_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
        std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R>
    bool
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_is_heap(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj);
    }
}; //__is_heap_fn
inline constexpr __internal::__is_heap_fn is_heap;

struct __internal::__is_heap_until_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
        std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_is_heap_until(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj);
    }
}; //__is_heap_until_fn
inline constexpr __internal::__is_heap_until_fn is_heap_until;

// [alg.min.max]

struct __internal::__min_element_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>>
             _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_min_element(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj);
    }
}; //__min_element_fn
inline constexpr __internal::__min_element_fn min_element;

struct __internal::__max_element_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        return __onedpl::ranges::min_element(std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__reorder_pred(__comp), __proj);
    }
}; //__max_element_fn
inline constexpr __internal::__max_element_fn max_element;

struct __internal::__minmax_element_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
         std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>

    std::ranges::minmax_element_result<std::ranges::borrowed_iterator_t<_R>>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        const auto& [__min, __max] =
            __onedpl::__internal::__ranges::__pattern_minmax_element(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
            std::forward<_R>(__r), __comp, __proj);

        return {__min, __max};
    }
}; //__minmax_element_fn
inline constexpr __internal::__minmax_element_fn minmax_element;

struct __internal::__min_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
             && std::indirectly_copyable_storable<std::ranges::iterator_t<_R>, std::ranges::range_value_t<_R>*>

    std::ranges::range_value_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        assert(std::ranges::size(__r) > 0);

        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_min(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj);
    }

}; //__min_fn
inline constexpr __internal::__min_fn min;

struct __internal::__max_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
             && std::indirectly_copyable_storable<std::ranges::iterator_t<_R>, std::ranges::range_value_t<_R>*>

    std::ranges::range_value_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        assert(std::ranges::size(__r) > 0);

        return __onedpl::ranges::min(std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__reorder_pred(__comp), __proj);
    }

}; //__max_fn
inline constexpr __internal::__max_fn max;

struct __internal::__minmax_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
             std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Comp = std::ranges::less>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> && std::ranges::sized_range<_R>
             && std::indirectly_copyable_storable<std::ranges::iterator_t<_R>, std::ranges::range_value_t<_R>*>

    std::ranges::minmax_result<std::ranges::range_value_t<_R>>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        assert(std::ranges::size(__r) > 0);

        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        const auto& [__min, __max] = __onedpl::__internal::__ranges::__pattern_minmax(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj);

        return {__min, __max};
    }

}; //__minmax_fn
inline constexpr __internal::__minmax_fn minmax;

// [alg.copy]

struct __internal::__copy_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _InRange,
             std::ranges::random_access_range _OutRange>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
        && std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange>
        && std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange>>

    std::ranges::copy_result<std::ranges::borrowed_iterator_t<_InRange>, std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __in_r, _OutRange&& __out_r) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);

        using _Size = std::common_type_t<std::ranges::range_size_t<_InRange>, std::ranges::range_size_t<_OutRange>>;
        const _Size __size = std::ranges::min((_Size)std::ranges::size(__in_r), (_Size)std::ranges::size(__out_r));

        __onedpl::__internal::__ranges::__pattern_copy(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
            std::ranges::take_view(__in_r, __size), std::ranges::take_view(__out_r, __size));

        return {std::ranges::begin(__in_r) + __size, std::ranges::begin(__out_r) +  __size};
    }
}; //__copy_fn
inline constexpr __internal::__copy_fn copy;

struct __internal::__copy_if_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _InRange,
              std::ranges::random_access_range _OutRange, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_InRange>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange> &&
                 std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange>>
    std::ranges::copy_if_result<std::ranges::borrowed_iterator_t<_InRange>, std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __in_r, _OutRange&& __out_r, _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        // No minimum common size is calculated here, because the size of the output range is unknown
        return __onedpl::__internal::__ranges::__pattern_copy_if_ranges(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
            std::forward<_InRange>(__in_r), std::forward<_OutRange>(__out_r), __pred, __proj);
    }
}; //__copy_if_fn
inline constexpr __internal::__copy_if_fn copy_if;

// [alg.merge]

struct __internal::__merge_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              std::ranges::random_access_range _OutRange, typename _Comp = std::ranges::less,
              typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::ranges::sized_range<_OutRange> &&
                 std::mergeable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>,
                                std::ranges::iterator_t<_OutRange>, _Comp, _Proj1, _Proj2>
    std::ranges::merge_result<std::ranges::borrowed_iterator_t<_R1>, std::ranges::borrowed_iterator_t<_R2>,
                              std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _OutRange&& __out_r, _Comp __comp = {},
               _Proj1 __proj1 = {}, _Proj2 __proj2 = {}) const
    {
        // TODO: develop a strategy to get a common minimum size
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_merge_ranges(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            std::forward<_OutRange>(__out_r), __comp, __proj1, __proj2);
    }
}; //__merge_fn
inline constexpr __internal::__merge_fn merge;

struct __internal::__inplace_merge_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Comp = std::ranges::less,
              typename _Proj = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::sortable<std::ranges::iterator_t<_R>, _Comp, _Proj>
    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, std::ranges::iterator_t<_R> __middle, _Comp __comp = {},
               _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_inplace_merge_ranges(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __middle, __comp, __proj);
    }

}; //__inplace_merge_fn
inline constexpr __internal::__inplace_merge_fn inplace_merge;

// [includes]

struct __internal::__includes_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              typename _Proj1 = std::identity, typename _Proj2 = std::identity,
              std::indirect_strict_weak_order<std::projected<std::ranges::iterator_t<_R1>, _Proj1>,
                                              std::projected<std::ranges::iterator_t<_R2>, _Proj2>>
                  _Comp = std::ranges::less>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2>

    bool
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Comp __comp = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_includes(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            __comp, __proj1, __proj2);
    }
}; //__includes_fn
inline constexpr __internal::__includes_fn includes;

// [set.union]

struct __internal::__set_union_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              std::ranges::random_access_range _OutRange, typename _Comp = std::ranges::less,
              typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::ranges::sized_range<_OutRange> &&
                 std::mergeable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>,
                                std::ranges::iterator_t<_OutRange>, _Comp, _Proj1, _Proj2>

    std::ranges::set_union_result<std::ranges::borrowed_iterator_t<_R1>, std::ranges::borrowed_iterator_t<_R2>,
                                  std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _OutRange&& __out_r, _Comp __comp = {},
               _Proj1 __proj1 = {}, _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_set_union(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            std::forward<_OutRange>(__out_r), __comp, __proj1, __proj2);
    }
}; //__set_union_fn
inline constexpr __internal::__set_union_fn set_union;

// [set.intersection]

struct __internal::__set_intersection_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              std::ranges::random_access_range _OutRange, typename _Comp = std::ranges::less,
              typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::ranges::sized_range<_OutRange> &&
                 std::mergeable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>,
                                std::ranges::iterator_t<_OutRange>, _Comp, _Proj1, _Proj2>

    std::ranges::set_intersection_result<std::ranges::borrowed_iterator_t<_R1>, std::ranges::borrowed_iterator_t<_R2>,
                                         std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _OutRange&& __out_r, _Comp __comp = {},
               _Proj1 __proj1 = {}, _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);

#    if ONEDPL_SET_RANGE_ALGS_CPP26_LIKE
        return __onedpl::__internal::__ranges::__pattern_set_intersection(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            std::forward<_OutRange>(__out_r), __comp, __proj1, __proj2);
#    else
        return {std::ranges::begin(__r1) + std::ranges::size(__r1), std::ranges::begin(__r2) + std::ranges::size(__r2),
                __onedpl::__internal::__ranges::__pattern_set_intersection(
                    __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __r1, __r2,
                    std::forward<_OutRange>(__out_r), __comp, __proj1, __proj2)
                    .out};
#    endif
    }
}; //__set_intersection_fn
inline constexpr __internal::__set_intersection_fn set_intersection;

// [set.difference]

struct __internal::__set_difference_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              std::ranges::random_access_range _OutRange, typename _Comp = std::ranges::less,
              typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::ranges::sized_range<_OutRange> &&
                 std::mergeable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>,
                                std::ranges::iterator_t<_OutRange>, _Comp, _Proj1, _Proj2>

    __onedpl::__utils::__set_difference_return_t<_R1, _R2, _OutRange>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _OutRange&& __out_r, _Comp __comp = {},
               _Proj1 __proj1 = {}, _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_set_difference(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            std::forward<_OutRange>(__out_r), __comp, __proj1, __proj2);
    }
}; //__set_difference_fn
inline constexpr __internal::__set_difference_fn set_difference;

// [set.symmetric.difference]

struct __internal::__set_symmetric_difference_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              std::ranges::random_access_range _OutRange, typename _Comp = std::ranges::less,
              typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::ranges::sized_range<_OutRange> &&
                 std::mergeable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>,
                                std::ranges::iterator_t<_OutRange>, _Comp, _Proj1, _Proj2>

    std::ranges::set_symmetric_difference_result<std::ranges::borrowed_iterator_t<_R1>,
                                                 std::ranges::borrowed_iterator_t<_R2>,
                                                 std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _OutRange&& __out_r, _Comp __comp = {},
               _Proj1 __proj1 = {}, _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_set_symmetric_difference(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), std::forward<_R2>(__r2),
            std::forward<_OutRange>(__out_r), __comp, __proj1, __proj2);
    }
}; //__set_symmetric_difference_fn
inline constexpr __internal::__set_symmetric_difference_fn set_symmetric_difference;

// [alg.fill]

struct __internal::__fill_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _T = std::ranges::range_value_t<_R>>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
             std::ranges::sized_range<_R> && std::indirectly_writable<std::ranges::iterator_t<_R>, const _T&>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, const _T& __value) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_fill(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
            std::forward<_R>(__r), __value);
    }
}; //__fill_fn
inline constexpr __internal::__fill_fn fill;

// [alg.move]

struct __internal::__move_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _InRange, std::ranges::random_access_range _OutRange>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
        && std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange>
        && std::indirectly_movable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange>>

    std::ranges::move_result<std::ranges::borrowed_iterator_t<_InRange>, std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __r, _OutRange&& __out_r) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);

        using _Size = std::common_type_t<std::ranges::range_size_t<_InRange>, std::ranges::range_size_t<_OutRange>>;
        const _Size __size = std::ranges::min((_Size)std::ranges::size(__r), (_Size)std::ranges::size(__out_r));

        __onedpl::__internal::__ranges::__pattern_move(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
            std::ranges::take_view(__r, __size), std::ranges::take_view(__out_r, __size));

        return {std::ranges::begin(__r) + __size, std::ranges::begin(__out_r) + __size};
    }
}; //__move_fn
inline constexpr __internal::__move_fn move;

// [alg.swap]

struct __internal::__swap_ranges_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::indirectly_swappable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>>

    std::ranges::swap_ranges_result<std::ranges::borrowed_iterator_t<_R1>, std::ranges::borrowed_iterator_t<_R2>>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2) const
    {
        using _Size = std::common_type_t<std::ranges::range_size_t<_R1>, std::ranges::range_size_t<_R2>>;
        const _Size __size = std::ranges::min((_Size)std::ranges::size(__r1), (_Size)std::ranges::size(__r2));

        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        __onedpl::__internal::__ranges::__pattern_swap_ranges(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
                                                                 std::ranges::take_view(__r1, __size),
                                                                 std::ranges::take_view(__r2, __size));

        return {std::ranges::begin(__r1) + __size, std::ranges::begin(__r2) + __size};
    }
}; //__swap_ranges_fn
inline constexpr __internal::__swap_ranges_fn swap_ranges;

// [alg.replace]

struct __internal::__replace_if_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              typename _T = std::ranges::range_value_t<_R>,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R> && std::indirectly_writable<std::ranges::iterator_t<_R>, const _T&>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, const _T& __new_value, _Proj __proj = {}) const
    {
        return __onedpl::ranges::for_each(
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__replace_functor<
                __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _T>,
                __onedpl::__internal::__unary_op<_Pred, _Proj>>(
                __new_value, __onedpl::__internal::__unary_op<_Pred, _Proj>{__pred, __proj}));
    }
}; //__replace_if_fn
inline constexpr __internal::__replace_if_fn replace_if;

struct __internal::__replace_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              typename _T1 = __onedpl::projected_value_t<std::ranges::iterator_t<_R>, _Proj>,
              typename _T2 = std::ranges::range_value_t<_R>>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R> && std::indirectly_writable<std::ranges::iterator_t<_R>, const _T2&>
             && std::indirect_binary_predicate<std::ranges::equal_to,
                                               std::projected<std::ranges::iterator_t<_R>, _Proj>, const _T1*>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, const _T1& __old_value, const _T2& __new_value,
               _Proj __proj = {}) const
    {
        return __onedpl::ranges::replace_if(
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__ranges_equal_value<
                __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _T1>, std::identity>{__old_value},
            __new_value, __proj);
    }
}; //__replace_fn
inline constexpr __internal::__replace_fn replace;

struct __internal::__replace_copy_if_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _InRange,
              std::ranges::random_access_range _OutRange, class _T = std::ranges::range_value_t<_OutRange>,
              typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_InRange>, _Proj>> _Pred>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange>
             && std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange>>
             && std::indirectly_writable<std::ranges::iterator_t<_OutRange>, const _T&>

    std::ranges::replace_copy_if_result<std::ranges::borrowed_iterator_t<_InRange>,
                                        std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __in_r, _OutRange&& __out_r, _Pred __pred, const _T& __new_value,
               _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        const __onedpl::__ranges::__common_size_t<_InRange, _OutRange> __size =
            __onedpl::__ranges::__min_size_calc{}(__in_r, __out_r);

        __onedpl::__internal::__ranges::__pattern_replace_copy_if(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::ranges::take_view(__in_r, __size),
            std::ranges::take_view(__out_r, __size), __pred,
            __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _T>{__new_value}, __proj);

        return {std::ranges::begin(__in_r) + __size, std::ranges::begin(__out_r) + __size};
    }
}; //__replace_copy_if_fn
inline constexpr __internal::__replace_copy_if_fn replace_copy_if;

struct __internal::__replace_copy_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _InRange,
              std::ranges::random_access_range _OutRange, typename _Proj = std::identity,
              typename _T1 = __onedpl::projected_value_t<std::ranges::iterator_t<_InRange>, _Proj>,
              typename _T2 = std::ranges::range_value_t<_OutRange>>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange>
             && std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange>>
             && std::indirect_binary_predicate<std::ranges::equal_to,
                                               std::projected<std::ranges::iterator_t<_InRange>, _Proj>, const _T1*>
             && std::indirectly_writable<std::ranges::iterator_t<_OutRange>, const _T2&>

    std::ranges::replace_copy_result<std::ranges::borrowed_iterator_t<_InRange>,
                                     std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __in_r, _OutRange&& __out_r, const _T1& __old_value,
               const _T2& __new_value, _Proj __proj = {}) const
    {
        return __onedpl::ranges::replace_copy_if(
            std::forward<_ExecutionPolicy>(__exec), std::forward<_InRange>(__in_r), std::forward<_OutRange>(__out_r),
            __onedpl::__internal::__ranges_equal_value<
                __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _T1>, std::identity>{__old_value},
            __new_value, __proj);
    }
}; //__replace_copy_fn
inline constexpr __internal::__replace_copy_fn replace_copy;

// [alg.reverse]

struct __internal::__reverse_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);

        __onedpl::__internal::__ranges::__pattern_reverse(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
                                                             __r);
        return std::ranges::begin(__r) + std::ranges::size(__r);
    }
}; //__reverse_fn
inline constexpr __internal::__reverse_fn reverse;

struct __internal::__reverse_copy_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _InRange,
              std::ranges::random_access_range _OutRange>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange> &&
                 std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange>>

    std::ranges::in_in_out_result<std::ranges::borrowed_iterator_t<_InRange>,
                                  std::ranges::borrowed_iterator_t<_InRange>,
                                  std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __in_r, _OutRange&& __out_r) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);

        using _Size = std::common_type_t<std::ranges::range_size_t<_InRange>, std::ranges::range_size_t<_OutRange>>;
        const _Size __in_size = std::ranges::size(__in_r);
        const _Size __out_size = std::ranges::size(__out_r);
        const _Size __min_size = std::ranges::min(__in_size, __out_size);

        auto __first_in = std::ranges::begin(__in_r);
        auto __first_out = std::ranges::begin(__out_r);

        auto __last_in = __first_in + __in_size;
        auto __stop_in = __first_in + (__in_size - __min_size);
        auto __stop_out = __first_out + __min_size;

        __onedpl::__internal::__ranges::__pattern_reverse_copy(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::ranges::subrange(__stop_in, __last_in),
            std::ranges::subrange(__first_out, __stop_out));

        return {__last_in, __stop_in, __stop_out};
    }
}; //__reverse_copy_fn
inline constexpr __internal::__reverse_copy_fn reverse_copy;

// [alg.rotate]

struct __internal::__rotate_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>

    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, std::ranges::iterator_t<_R> __middle) const
    {
        using __dispatch_tag_t = decltype(__onedpl::__ranges::__select_backend(__exec));
        if constexpr (std::is_same_v<__dispatch_tag_t, __onedpl::__internal::__serial_tag<std::false_type>>)
            return std::ranges::rotate(std::forward<_R>(__r), __middle);
        else
        {
            auto [__first, __last] = __onedpl::__ranges::__bounds(__r);
#if _ONEDPL_HETERO_BACKEND
            if constexpr (__onedpl::__internal::__is_hetero_backend_tag_v<__dispatch_tag_t>)
            {
                auto __res = __first + (__last - __middle);
                const std::size_t __pivot = __middle - __first;
                __onedpl::__internal::__pattern_rotate(
                    __dispatch_tag_t{}, std::forward<_ExecutionPolicy>(__exec),
                    __onedpl::__ranges::__get_subscription_view(std::forward<_R>(__r)), __pivot);
                return {__res, __last};
            }
#endif
            auto __res = __onedpl::__internal::__pattern_rotate(
                __dispatch_tag_t{}, std::forward<_ExecutionPolicy>(__exec), __first, __middle, __last);
            return {__res, __last};
        }
    }
}; //__rotate_fn
inline constexpr __internal::__rotate_fn rotate;

struct __internal::__rotate_copy_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _InRange,
              std::ranges::random_access_range _OutRange>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange> &&
                 std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange>>

    std::ranges::in_in_out_result<std::ranges::borrowed_iterator_t<_InRange>,
                                  std::ranges::borrowed_iterator_t<_InRange>,
                                  std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __in_r, std::ranges::iterator_t<_InRange> __middle,
               _OutRange&& __out_r) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        auto [__first_in, __last_in, __in_size] = __onedpl::__ranges::__bounds_and_size(__in_r);
        auto __first_out = std::ranges::begin(__out_r);
        const std::size_t __min_size = std::min<std::size_t>(__in_size, std::ranges::size(__out_r));

        auto __stop_out = __onedpl::__internal::__pattern_rotate_copy(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first_in, __middle, __last_in, __first_out,
            __min_size);
        assert(__stop_out == __first_out + __min_size);

        if (__min_size < std::size_t(__last_in - __middle))
            return {__middle + __min_size, __first_in, __stop_out};
        else
            return {__last_in, __middle - (__in_size - __min_size), __stop_out};
    }
}; //__rotate_copy_fn
inline constexpr __internal::__rotate_copy_fn rotate_copy;

// [alg.shift]

struct __internal::__shift_left_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>

    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, std::ranges::range_difference_t<_R> __shift) const
    {
        using __dispatch_tag_t = decltype(__onedpl::__ranges::__select_backend(__exec));
        auto [__first, __last] = __onedpl::__ranges::__bounds(__r);
        if constexpr (std::is_same_v<__dispatch_tag_t, __onedpl::__internal::__serial_tag<std::false_type>>)
        {
            // std::ranges::shift_left is only available since C++23
            return {__first, std::shift_left(__first, __last, __shift)};
        }
        else
        {
#if _ONEDPL_HETERO_BACKEND
            if constexpr (__onedpl::__internal::__is_hetero_backend_tag_v<__dispatch_tag_t>)
            {
                std::ranges::range_difference_t<_R> __res = __onedpl::__internal::__pattern_shift_left(
                    __dispatch_tag_t{}, std::forward<_ExecutionPolicy>(__exec),
                    __onedpl::__ranges::__get_subscription_view(std::forward<_R>(__r)), __shift);
                return {__first, __first + __res};
            }
#endif
            auto __res = __onedpl::__internal::__pattern_shift_left(
                __dispatch_tag_t{}, std::forward<_ExecutionPolicy>(__exec), __first, __last, __shift);
            return {__first, __res};
        }
    }
}; //__shift_left_fn
inline constexpr __internal::__shift_left_fn shift_left;

struct __internal::__shift_right_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>

    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, std::ranges::range_difference_t<_R> __shift) const
    {
        std::ranges::reverse_view __reverse_r{__r};

        auto __res = __onedpl::ranges::shift_left(std::forward<_ExecutionPolicy>(__exec), __reverse_r, __shift);

        auto __last = std::ranges::begin(__r) + std::ranges::size(__r);
        return {__res.end().base(), __last};
    }
}; //__shift_right_fn
inline constexpr __internal::__shift_right_fn shift_right;

// [alg.mismatch]

struct __internal::__mismatch_fn
{
    template<typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
             typename _Pred = std::ranges::equal_to, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
        && (std::ranges::sized_range<_R1> || std::ranges::sized_range<_R2>)
        && std::indirectly_comparable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>, _Pred, _Proj1, _Proj2>

    std::ranges::mismatch_result<std::ranges::borrowed_iterator_t<_R1>, std::ranges::borrowed_iterator_t<_R2>>
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Pred __pred = {}, _Proj1 __proj1 = {}, _Proj2 __proj2 = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        if constexpr (std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2>)
        {
            const auto& [__it_1, __it_2] = __onedpl::__internal::__ranges::__pattern_mismatch(
                __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1),
                std::forward<_R2>(__r2), __pred, __proj1, __proj2);

            return {__it_1, __it_2};
        }
        else if constexpr (!std::ranges::sized_range<_R1>)
        {
            auto __sized_range =
                std::ranges::subrange(std::ranges::begin(__r1), std::ranges::begin(__r1) + std::ranges::size(__r2));
            const auto& [__it_1, __it_2] = __onedpl::__internal::__ranges::__pattern_mismatch(
                __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __sized_range, std::forward<_R2>(__r2), __pred,
                __proj1, __proj2);

            return {std::ranges::begin(__r1) + (__it_1 - __sized_range.begin()), __it_2};
        }
        else
        {
            static_assert(!std::ranges::sized_range<_R2>);

            auto __sized_range =
                std::ranges::subrange(std::ranges::begin(__r2), std::ranges::begin(__r2) + std::ranges::size(__r1));
            const auto& [__it_1, __it_2] = __onedpl::__internal::__ranges::__pattern_mismatch(
                __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R1>(__r1), __sized_range, __pred,
                __proj1, __proj2);

            return {__it_1, std::ranges::begin(__r2) + (__it_2 - __sized_range.begin())};
        }
    }
}; //__mismatch_fn
inline constexpr __internal::__mismatch_fn mismatch;

// [alg.starts.with]

struct __internal::__starts_with_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              typename _Pred = std::ranges::equal_to, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::indirectly_comparable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>,
                                            _Pred, _Proj1, _Proj2>
    bool
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Pred __pred = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        // To ensure no dangling iterator is returned, __r2 may not be forwarded
        return std::ranges::end(__r2) == __onedpl::ranges::mismatch(std::forward<_ExecutionPolicy>(__exec), __r1,
                                                                       __r2, __pred, __proj1, __proj2).in2;
    }
};
inline constexpr __internal::__starts_with_fn starts_with;

// [alg.ends.with]

struct __internal::__ends_with_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R1, std::ranges::random_access_range _R2,
              typename _Pred = std::ranges::equal_to, typename _Proj1 = std::identity, typename _Proj2 = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R1> && std::ranges::sized_range<_R2> &&
                 std::indirectly_comparable<std::ranges::iterator_t<_R1>, std::ranges::iterator_t<_R2>,
                                            _Pred, _Proj1, _Proj2>
    bool
    operator()(_ExecutionPolicy&& __exec, _R1&& __r1, _R2&& __r2, _Pred __pred = {}, _Proj1 __proj1 = {},
               _Proj2 __proj2 = {}) const
    {
        auto __size_diff = std::ranges::distance(__r1) - std::ranges::distance(__r2);
        if (__size_diff < 0)
            return false;

#if _ONEDPL_CPP20_RANGES_ADVANCE_SYCL_INCOMPATIBLE
        __onedpl::__ranges::drop_view_simple __r1_dropped {std::views::all(__r1), __size_diff};
#else
        auto __r1_dropped = std::views::all(__r1) | std::views::drop(__size_diff);
#endif
        return __onedpl::ranges::equal(std::forward<_ExecutionPolicy>(__exec), std::move(__r1_dropped),
                                          std::forward<_R2>(__r2), __pred, __proj1, __proj2);
    }
};
inline constexpr __internal::__ends_with_fn ends_with;

// [alg.remove]

struct __internal::__remove_if_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>

    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_remove_if(__dispatch_tag,
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __pred, __proj);
    }
}; //__remove_if_fn
inline constexpr __internal::__remove_if_fn remove_if;

struct __internal::__remove_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              typename _T = __onedpl::projected_value_t<std::ranges::iterator_t<_R>, _Proj>>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>
             && std::indirect_binary_predicate<std::ranges::equal_to,
                                               std::projected<std::ranges::iterator_t<_R>, _Proj>, const _T*>

    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, const _T& __value, _Proj __proj = {}) const
    {
        return __onedpl::ranges::remove_if(
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r),
            __onedpl::__internal::__ranges_equal_value<
                __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _T>, std::identity>{__value},
            __proj);
    }
}; //__remove_fn
inline constexpr __internal::__remove_fn remove;

struct __internal::__remove_copy_if_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, std::ranges::random_access_range _OutR,
              typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R> && std::ranges::sized_range<_OutR>
             && std::indirectly_copyable<std::ranges::iterator_t<_R>, std::ranges::iterator_t<_OutR>>

    std::ranges::remove_copy_if_result<std::ranges::borrowed_iterator_t<_R>, std::ranges::borrowed_iterator_t<_OutR>>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _OutR&& __out_r, _Pred __pred, _Proj __proj = {}) const
    {
        return __onedpl::ranges::copy_if(
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), std::forward<_OutR>(__out_r),
            __onedpl::__internal::__not_pred<
                __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _Pred>>(__pred), __proj);
    }
}; //__remove_copy_if_fn
inline constexpr __internal::__remove_copy_if_fn remove_copy_if;

struct __internal::__remove_copy_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, std::ranges::random_access_range _OutR,
              typename _Proj = std::identity,
              typename _T = __onedpl::projected_value_t<std::ranges::iterator_t<_R>, _Proj>>
    requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>>
             && std::ranges::sized_range<_R> && std::ranges::sized_range<_OutR>
             && std::indirectly_copyable<std::ranges::iterator_t<_R>, std::ranges::iterator_t<_OutR>>
             && std::indirect_binary_predicate<std::ranges::equal_to,
                                               std::projected<std::ranges::iterator_t<_R>, _Proj>, const _T*>

    std::ranges::remove_copy_result<std::ranges::borrowed_iterator_t<_R>, std::ranges::borrowed_iterator_t<_OutR>>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _OutR&& __out_r, const _T& __value, _Proj __proj = {}) const
    {
        using __equal_to_pred_t = __onedpl::__internal::__ranges_equal_value<
            __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _T>, std::identity>;

        return __onedpl::ranges::copy_if(
            std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), std::forward<_OutR>(__out_r),
            __onedpl::__internal::__not_pred<__equal_to_pred_t>(__equal_to_pred_t{__value}), __proj);
    }
}; //__remove_copy_fn
inline constexpr __internal::__remove_copy_fn remove_copy;

// [alg.unique]

struct __internal::__unique_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_equivalence_relation<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Comp =
                  std::ranges::equal_to>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>

    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Comp __comp = {}, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_unique(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __comp, __proj);
    }
}; //__unique_fn
inline constexpr __internal::__unique_fn unique;

struct __internal::__unique_copy_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _InRange,
              std::ranges::random_access_range _OutRange, typename _Proj = std::identity,
              std::indirect_equivalence_relation<std::projected<std::ranges::iterator_t<_InRange>, _Proj>> _Comp =
                  std::ranges::equal_to>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange> &&
                 std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange>>

    std::ranges::unique_copy_result<std::ranges::borrowed_iterator_t<_InRange>,
                                    std::ranges::borrowed_iterator_t<_OutRange>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __in_r, _OutRange&& __out_r, _Comp __comp = {},
               _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_unique_copy(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_InRange>(__in_r),
            std::forward<_OutRange>(__out_r), __comp, __proj);
    }
}; //__unique_copy_fn
inline constexpr __internal::__unique_copy_fn unique_copy;

// [alg.partitions]

struct __internal::__partition_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>
    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_partition(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __pred, __proj);
    }
}; //__partition_fn
inline constexpr __internal::__partition_fn partition;

struct __internal::__stable_partition_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::permutable<std::ranges::iterator_t<_R>>
    std::ranges::borrowed_subrange_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_stable_partition(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __pred, __proj);
    }
}; //__stable_partition_fn
inline constexpr __internal::__stable_partition_fn stable_partition;

struct __internal::__partition_copy_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _InRange,
              std::ranges::random_access_range _OutRange1, std::ranges::random_access_range _OutRange2,
              typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_InRange>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_InRange> && std::ranges::sized_range<_OutRange1> &&
                 std::ranges::sized_range<_OutRange2> &&
                 std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange1>> &&
                 std::indirectly_copyable<std::ranges::iterator_t<_InRange>, std::ranges::iterator_t<_OutRange2>>

    std::ranges::partition_copy_result<std::ranges::borrowed_iterator_t<_InRange>,
                                       std::ranges::borrowed_iterator_t<_OutRange1>,
                                       std::ranges::borrowed_iterator_t<_OutRange2>>
    operator()(_ExecutionPolicy&& __exec, _InRange&& __in_r, _OutRange1&& __out_true_r, _OutRange2&& __out_false_r,
               _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_partition_copy_ranges(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_InRange>(__in_r),
            std::forward<_OutRange1>(__out_true_r), std::forward<_OutRange2>(__out_false_r), __pred, __proj);
    }
}; //__partition_copy_fn
inline constexpr __internal::__partition_copy_fn partition_copy;

// [alg.nth.element]

struct __internal::__nth_element_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Comp = std::ranges::less,
              typename _Proj = std::identity>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R> && std::sortable<std::ranges::iterator_t<_R>, _Comp, _Proj>

    std::ranges::borrowed_iterator_t<_R>
    operator()(_ExecutionPolicy&& __exec, _R&& __r, std::ranges::iterator_t<_R> __nth, _Comp __comp = {},
               _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_nth_element(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __nth, __comp, __proj);
    }
}; //__nth_element_fn
inline constexpr __internal::__nth_element_fn nth_element;

// [alg.is.partitioned]

struct __internal::__is_partitioned_fn
{
    template <typename _ExecutionPolicy, std::ranges::random_access_range _R, typename _Proj = std::identity,
              std::indirect_unary_predicate<std::projected<std::ranges::iterator_t<_R>, _Proj>> _Pred>
        requires __onedpl::is_execution_policy_v<std::remove_cvref_t<_ExecutionPolicy>> &&
                 std::ranges::sized_range<_R>
    bool
    operator()(_ExecutionPolicy&& __exec, _R&& __r, _Pred __pred, _Proj __proj = {}) const
    {
        const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec);
        return __onedpl::__internal::__ranges::__pattern_is_partitioned(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), std::forward<_R>(__r), __pred, __proj);
    }
}; //__is_partitioned_fn
inline constexpr __internal::__is_partitioned_fn is_partitioned;

} //ranges

#endif //_ONEDPL_CPP20_RANGES_PRESENT

#if _ONEDPL_HETERO_BACKEND
namespace experimental
{
namespace ranges
{

// [alg.any.of]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
any_of(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_any_of(__dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
                                                               views::all_read(::std::forward<_Range>(__rng)), __pred);
}

// [alg.all.of]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
all_of(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred)
{
    return !any_of(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
        __onedpl::__internal::__not_pred<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _Predicate>>(
            __pred));
}

// [alg.none.of]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
none_of(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred)
{
    return !any_of(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng), __pred);
}

// [alg.foreach]

template <typename _ExecutionPolicy, typename _Range, typename _Function>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
for_each(_ExecutionPolicy&& __exec, _Range&& __rng, _Function __f)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    __onedpl::__internal::__ranges::__pattern_walk_n(__dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), __f,
                                                        views::all(::std::forward<_Range>(__rng)));
}

// [alg.find]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
find_if(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_find_if(__dispatch_tag,
                                                                ::std::forward<_ExecutionPolicy>(__exec),
                                                                views::all_read(::std::forward<_Range>(__rng)), __pred);
}

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
find_if_not(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred)
{
    return find_if(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
        __onedpl::__internal::__not_pred<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _Predicate>>(
            __pred));
}

template <typename _ExecutionPolicy, typename _Range, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
find(_ExecutionPolicy&& __exec, _Range&& __rng, const _Tp& __value)
{
    return find_if(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
        __onedpl::__internal::__equal_value<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _Tp>>(
            __value));
}

// [alg.find.end]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
find_end(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _BinaryPredicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng1, __rng2);

    return __onedpl::__internal::__ranges::__pattern_find_end(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range1>(__rng1)),
        views::all_read(::std::forward<_Range2>(__rng2)), __pred);
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
find_end(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2)
{
    return find_end(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng1),
                    ::std::forward<_Range2>(__rng2), __onedpl::__internal::__pstl_equal());
}

// [alg.find.first.of]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
find_first_of(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _BinaryPredicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng1, __rng2);

    return __onedpl::__internal::__ranges::__pattern_find_first_of(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range1>(__rng1)),
        views::all_read(::std::forward<_Range2>(__rng2)), __pred);
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
find_first_of(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2)
{
    return find_first_of(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng1),
                         ::std::forward<_Range2>(__rng2), __onedpl::__internal::__pstl_equal());
}

// [alg.adjacent.find]

template <typename _ExecutionPolicy, typename _Range, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
adjacent_find(_ExecutionPolicy&& __exec, _Range&& __rng, _BinaryPredicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_adjacent_find(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range>(__rng)),
        __pred, __onedpl::__internal::__first_semantic());
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
adjacent_find(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    using _ValueType = __onedpl::__internal::__value_t<_Range>;
    return adjacent_find(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
                         ::std::equal_to<_ValueType>());
}

// [alg.count]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
count_if(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_count(__dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
                                                              views::all_read(::std::forward<_Range>(__rng)), __pred);
}

template <typename _ExecutionPolicy, typename _Range, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
count(_ExecutionPolicy&& __exec, _Range&& __rng, const _Tp& __value)
{
    return count_if(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
        __onedpl::__internal::__equal_value<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _Tp>>(
            __value));
}

// [alg.search]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
search(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _BinaryPredicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng1, __rng2);

    return __onedpl::__internal::__ranges::__pattern_search(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range1>(__rng1)),
        views::all_read(::std::forward<_Range2>(__rng2)), __pred);
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
search(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2)
{
    return search(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng1),
                  ::std::forward<_Range2>(__rng2), __onedpl::__internal::__pstl_equal());
}

template <typename _ExecutionPolicy, typename _Range, typename _Size, typename _Tp, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
search_n(_ExecutionPolicy&& __exec, _Range&& __rng, _Size __count, const _Tp& __value, _BinaryPredicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_search_n(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range>(__rng)),
        __count, __value, __pred);
}

template <typename _ExecutionPolicy, typename _Range, typename _Size, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
search_n(_ExecutionPolicy&& __exec, _Range&& __rng, _Size __count, const _Tp& __value)
{
    return search_n(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng), __count, __value,
                    __onedpl::__internal::__pstl_equal());
}

// [alg.copy]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result)
{
    auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng, __result);

    __onedpl::__internal::__ranges::__pattern_walk_n(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
        __onedpl::__internal::__brick_copy<decltype(__dispatch_tag)>{},
        views::all_read(::std::forward<_Range1>(__rng)), views::all_write(::std::forward<_Range2>(__result)));
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
copy_if(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _Predicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng, __result);

    return __onedpl::__internal::__ranges::__pattern_copy_if(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range1>(__rng)),
        views::all_write(::std::forward<_Range2>(__result)), __pred);
}

// [alg.swap]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
swap_ranges(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng1, __rng2);

    return __onedpl::__internal::__ranges::__pattern_swap(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
                                                             views::all(std::forward<_Range1>(__rng1)),
                                                             views::all(std::forward<_Range2>(__rng2)));
}

// [alg.transform]

namespace __internal
{
template <typename _UnaryOperation>
struct __transform_fn
{
    _UnaryOperation __op;

    // TODO investigate why we can't use __onedpl::__internal::__transform_functor
    // instead this predicate
    template <typename _TArg, typename _TRes>
    void
    operator()(_TArg x, _TRes& z) const
    {
        z = __op(x);
    }
};
} // namespace __internal

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _UnaryOperation>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
transform(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _UnaryOperation __op)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng, __result);

    __onedpl::__internal::__ranges::__pattern_walk_n(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), __internal::__transform_fn<_UnaryOperation>{__op},
        views::all_read(::std::forward<_Range1>(__rng)), views::all_write(::std::forward<_Range2>(__result)));
}

namespace __internal
{
template <typename _BinaryOperation>
struct __transform_fn2
{
    _BinaryOperation __op;

    // TODO investigate why we can't use __onedpl::__internal::__transform_functor
    // instead this predicate
    template <typename _TArg1, typename _TArg2, typename _TRes>
    void
    operator()(_TArg1 x, _TArg2 y, _TRes& z) const
    {
        z = __op(x, y);
    }
};
} // namespace __internal

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _BinaryOperation>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
transform(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _Range3&& __result, _BinaryOperation __op)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng1, __rng2, __result);

    __onedpl::__internal::__ranges::__pattern_walk_n(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), __internal::__transform_fn2<_BinaryOperation>{__op},
        views::all_read(::std::forward<_Range1>(__rng1)), views::all_read(::std::forward<_Range2>(__rng2)),
        views::all_write(::std::forward<_Range3>(__result)));
}

// [alg.remove]

template <typename _ExecutionPolicy, typename _Range, typename _UnaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
remove_if(_ExecutionPolicy&& __exec, _Range&& __rng, _UnaryPredicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_remove_if(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all(::std::forward<_Range>(__rng)), __pred);
}

template <typename _ExecutionPolicy, typename _Range, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
remove(_ExecutionPolicy&& __exec, _Range&& __rng, const _Tp& __value)
{
    return remove_if(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
        __onedpl::__internal::__equal_value<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _Tp>>(
            __value));
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
remove_copy_if(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _Predicate __pred)
{
    return copy_if(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng), ::std::forward<_Range2>(__result),
        __onedpl::__internal::__not_pred<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _Predicate>>(
            __pred));
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
remove_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, const _Tp& __value)
{
    return copy_if(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng), ::std::forward<_Range2>(__result),
        __onedpl::__internal::__not_equal_value<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _Tp>>(
            __value));
}

// [alg.unique]

template <typename _ExecutionPolicy, typename _Range, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
unique(_ExecutionPolicy&& __exec, _Range&& __rng, _BinaryPredicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_unique(__dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
                                                               views::all(::std::forward<_Range>(__rng)), __pred);
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
unique(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    return unique(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
                  __onedpl::__internal::__pstl_equal());
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
unique_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _BinaryPredicate __pred)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng, __result);

    return __onedpl::__internal::__ranges::__pattern_unique_copy(
        __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), views::all_read(std::forward<_Range1>(__rng)),
        views::all_write(std::forward<_Range2>(__result)), __pred);
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
unique_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result)
{
    return unique_copy(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng),
                       ::std::forward<_Range2>(__result), __onedpl::__internal::__pstl_equal());
}

// [alg.reverse]

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
reverse(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    auto __v = views::all(::std::forward<_Range>(__rng));
    auto __n = __v.size();
    auto __n_2 = __n / 2;

    auto __r1 = __v | views::take(__n_2);
    auto __r2 = __v | views::reverse | views::take(__n_2);
    swap_ranges(::std::forward<_ExecutionPolicy>(__exec), __r1, __r2);
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
reverse_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result)
{
    auto __src = views::all_read(::std::forward<_Range1>(__rng));
    copy(::std::forward<_ExecutionPolicy>(__exec), __src | views::reverse, ::std::forward<_Range2>(__result));
    return __src.size();
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
rotate_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, __onedpl::__internal::__difference_t<_Range1> __rotate_value,
            _Range2&& __result)
{
    auto __src = views::all_read(::std::forward<_Range1>(__rng));
    copy(::std::forward<_ExecutionPolicy>(__exec), __src | views::rotate(__rotate_value),
         ::std::forward<_Range2>(__result));
    return __src.size();
}

// [alg.replace]

template <typename _ExecutionPolicy, typename _Range, typename _UnaryPredicate, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
replace_if(_ExecutionPolicy&& __exec, _Range&& __rng, _UnaryPredicate __pred, const _Tp& __new_value)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    __onedpl::__internal::__ranges::__pattern_walk_n(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
        __onedpl::__internal::__replace_functor<
            __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _Tp>,
            __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _UnaryPredicate>>(__new_value, __pred),
        views::all(::std::forward<_Range>(__rng)));
}

template <typename _ExecutionPolicy, typename _Range, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
replace(_ExecutionPolicy&& __exec, _Range&& __rng, const _Tp& __old_value, const _Tp& __new_value)
{
    replace_if(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
        __onedpl::__internal::__equal_value<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _Tp>>(
            __old_value),
        __new_value);
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _UnaryPredicate, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
replace_copy_if(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _UnaryPredicate __pred,
                const _Tp& __new_value)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng, __result);

    auto __src = views::all_read(::std::forward<_Range1>(__rng));
    __onedpl::__internal::__ranges::__pattern_walk_n(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
        __onedpl::__internal::__replace_copy_functor<
            __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _Tp>,
            ::std::conditional_t<__onedpl::__internal::__is_const_callable_object_v<_UnaryPredicate>,
                                 _UnaryPredicate,
                                 __onedpl::__internal::__ref_or_copy<_ExecutionPolicy, _UnaryPredicate>>>(
            __new_value, __pred),
        __src, views::all_write(::std::forward<_Range2>(__result)));
    return __src.size();
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
replace_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, const _Tp& __old_value,
             const _Tp& __new_value)
{
    return replace_copy_if(
        ::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng), ::std::forward<_Range2>(__result),
        __onedpl::__internal::__equal_value<__onedpl::__internal::__ref_or_copy<_ExecutionPolicy, const _Tp>>(
            __old_value),
        __new_value);
}

// [sort]

template <typename _ExecutionPolicy, typename _Range, typename _Compare, typename _Proj>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
sort(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp, _Proj __proj)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    __onedpl::__internal::__ranges::__pattern_stable_sort(__dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
                                                             views::all(::std::forward<_Range>(__rng)), __comp, __proj);
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
sort(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    sort(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
         __onedpl::__internal::__pstl_less());
}

// [stable.sort]

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
stable_sort(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);
    __onedpl::__internal::__ranges::__pattern_stable_sort(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
                                                             views::all(std::forward<_Range>(__rng)), __comp,
                                                             __onedpl::identity{});
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
stable_sort(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    stable_sort(std::forward<_ExecutionPolicy>(__exec), std::forward<_Range>(__rng),
         __onedpl::__internal::__pstl_less());
}

// [is.sorted]

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
is_sorted_until(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    auto __view = views::all_read(::std::forward<_Range>(__rng));
    const auto __res = __onedpl::__internal::__ranges::__pattern_adjacent_find(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), __view,
        __onedpl::__internal::__reorder_pred<_Compare>(__comp), __onedpl::__internal::__first_semantic());

    return __res == __view.size() ? __res : __res + 1;
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
is_sorted_until(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    return is_sorted_until(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
                           __onedpl::__internal::__pstl_less());
}

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
is_sorted(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    auto __view = views::all_read(::std::forward<_Range>(__rng));
    return __onedpl::__internal::__ranges::__pattern_adjacent_find(
               __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), __view,
               __onedpl::__internal::__reorder_pred<_Compare>(__comp),
               __onedpl::__internal::__or_semantic()) == __view.size();
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
is_sorted(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    return is_sorted(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
                     __onedpl::__internal::__pstl_less());
}

// [alg.equal]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
equal(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _BinaryPredicate __p)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng1, __rng2);

    return __onedpl::__internal::__ranges::__pattern_equal(__dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
                                                              views::all_read(::std::forward<_Range1>(__rng1)),
                                                              views::all_read(::std::forward<_Range2>(__rng2)), __p);
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
equal(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2)
{
    return equal(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng1),
                 ::std::forward<_Range2>(__rng2), __onedpl::__internal::__pstl_equal());
}

// [alg.move]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
move(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2)
{
    auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng1, __rng2);

    __onedpl::__internal::__ranges::__pattern_walk_n(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec),
        __onedpl::__internal::__brick_move<decltype(__dispatch_tag)>{},
        views::all_read(::std::forward<_Range1>(__rng1)), views::all_write(::std::forward<_Range2>(__rng2)));
}

// [alg.merge]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
merge(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _Range3&& __rng3, _Compare __comp)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng1, __rng2, __rng3);

    auto __view_res = views::all_write(::std::forward<_Range3>(__rng3));
    __onedpl::__internal::__ranges::__pattern_merge(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
                                                       views::all_read(std::forward<_Range1>(__rng1)),
                                                       views::all_read(std::forward<_Range2>(__rng2)), __view_res,
                                                       __comp, __onedpl::identity{}, __onedpl::identity{});

    return __view_res.size();
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
merge(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _Range3&& __rng3)
{
    return merge(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__rng1),
                 ::std::forward<_Range2>(__rng2), ::std::forward<_Range3>(__rng3),
                 __onedpl::__internal::__pstl_less());
}

// [alg.min.max]

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
min_element(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_min_element(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range>(__rng)),
        __comp);
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
min_element(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    return min_element(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
                       __onedpl::__internal::__pstl_less());
}

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
max_element(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp)
{
    return min_element(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
                       __onedpl::__internal::__reorder_pred<_Compare>(__comp));
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
max_element(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    return min_element(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
                       __onedpl::__internal::__reorder_pred<__onedpl::__internal::__pstl_less>(
                           __onedpl::__internal::__pstl_less()));
}

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<
    _ExecutionPolicy,
    ::std::pair<__onedpl::__internal::__difference_t<_Range>, __onedpl::__internal::__difference_t<_Range>>>
minmax_element(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp)
{
    const auto __dispatch_tag = __onedpl::__ranges::__select_backend(__exec, __rng);

    return __onedpl::__internal::__ranges::__pattern_minmax_element(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range>(__rng)),
        __comp);
}

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<
    _ExecutionPolicy,
    ::std::pair<__onedpl::__internal::__difference_t<_Range>, __onedpl::__internal::__difference_t<_Range>>>
minmax_element(_ExecutionPolicy&& __exec, _Range&& __rng)
{
    return minmax_element(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range>(__rng),
                          __onedpl::__internal::__pstl_less());
}

// oneDPL reduce_by_segment

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _Range4,
          typename _BinaryPredicate, typename _BinaryOperator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
reduce_by_segment(_ExecutionPolicy&& __exec, _Range1&& __keys, _Range2&& __values, _Range3&& __out_keys,
                  _Range4&& __out_values, _BinaryPredicate __binary_pred, _BinaryOperator __binary_op)
{
    const auto __dispatch_tag =
        __onedpl::__ranges::__select_backend(__exec, __keys, __values, __out_keys, __out_values);

    return __onedpl::__internal::__ranges::__pattern_reduce_by_segment(
        __dispatch_tag, ::std::forward<_ExecutionPolicy>(__exec), views::all_read(::std::forward<_Range1>(__keys)),
        views::all_read(::std::forward<_Range2>(__values)), views::all_write(::std::forward<_Range3>(__out_keys)),
        views::all_write(::std::forward<_Range4>(__out_values)), __binary_pred, __binary_op);
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _Range4,
          typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
reduce_by_segment(_ExecutionPolicy&& __exec, _Range1&& __keys, _Range2&& __values, _Range3&& __out_keys,
                  _Range4&& __out_values, _BinaryPredicate __binary_pred)
{
    return reduce_by_segment(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__keys),
                             ::std::forward<_Range2>(__values), ::std::forward<_Range3>(__out_keys),
                             ::std::forward<_Range4>(__out_values), __binary_pred,
                             __onedpl::__internal::__pstl_plus());
}

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _Range4>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
reduce_by_segment(_ExecutionPolicy&& __exec, _Range1&& __keys, _Range2&& __values, _Range3&& __out_keys,
                  _Range4&& __out_values)
{
    return reduce_by_segment(::std::forward<_ExecutionPolicy>(__exec), ::std::forward<_Range1>(__keys),
                             ::std::forward<_Range2>(__values), ::std::forward<_Range3>(__out_keys),
                             ::std::forward<_Range4>(__out_values), __onedpl::__internal::__pstl_equal());
}

} // namespace ranges
} // namespace experimental

#endif //_ONEDPL_HETERO_BACKEND

} // namespace std::__onedpl

#endif // _ONEDPL_GLUE_ALGORITHM_RANGES_IMPL_H
