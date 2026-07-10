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

#ifndef _ONEDPL_GLUE_MEMORY_IMPL_H
#define _ONEDPL_GLUE_MEMORY_IMPL_H

#include "execution_defs.h"
#include "utils.h"

#if _ONEDPL_HETERO_BACKEND
#    include "hetero/algorithm_impl_hetero.h"
#    include "hetero/memory_impl_hetero.h"
#endif

#include "memory_fwd.h"
#include "algorithm_fwd.h"

#include "execution_impl.h"

#include <type_traits>

namespace std::__onedpl
{

// [uninitialized.copy]

template <class _ExecutionPolicy, class _InputIterator, class _ForwardIterator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, _ForwardIterator>
uninitialized_copy(_ExecutionPolicy&& __exec, _InputIterator __first, _InputIterator __last, _ForwardIterator __result)
{
    using _OutValueType = typename std::iterator_traits<_ForwardIterator>::value_type;
    using _OutRefType = typename std::iterator_traits<_ForwardIterator>::reference;
    using _InRefType = typename std::iterator_traits<_InputIterator>::reference;

    auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first, __result);

    if constexpr (__onedpl::__internal::__trivial_uninitialized_copy<_OutValueType, _OutRefType, _InRefType>)
    {
        return __onedpl::__internal::__pattern_walk2_brick(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last, __result,
            __onedpl::__internal::__brick_copy<decltype(__dispatch_tag)>{});
    }
    else
    {
        return __onedpl::__internal::__pattern_walk2(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last, __result,
            __onedpl::__internal::__op_uninitialized_copy<std::decay_t<_ExecutionPolicy>>{});
    }
}

template <class _ExecutionPolicy, class _InputIterator, class _Size, class _ForwardIterator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, _ForwardIterator>
uninitialized_copy_n(_ExecutionPolicy&& __exec, _InputIterator __first, _Size __n, _ForwardIterator __result)
{
    using _OutValueType = typename std::iterator_traits<_ForwardIterator>::value_type;
    using _OutRefType = typename std::iterator_traits<_ForwardIterator>::reference;
    using _InRefType = typename std::iterator_traits<_InputIterator>::reference;

    auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first, __result);

    if constexpr (__onedpl::__internal::__trivial_uninitialized_copy<_OutValueType, _OutRefType, _InRefType>)
    {
        return __onedpl::__internal::__pattern_walk2_brick_n(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __n, __result,
            __onedpl::__internal::__brick_copy_n<decltype(__dispatch_tag)>{});
    }
    else
    {
        return __onedpl::__internal::__pattern_walk2_n(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __n, __result,
            __onedpl::__internal::__op_uninitialized_copy<std::decay_t<_ExecutionPolicy>>{});
    }
}

// [uninitialized.move]

template <class _ExecutionPolicy, class _InputIterator, class _ForwardIterator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, _ForwardIterator>
uninitialized_move(_ExecutionPolicy&& __exec, _InputIterator __first, _InputIterator __last, _ForwardIterator __result)
{
    using _OutValueType = typename std::iterator_traits<_ForwardIterator>::value_type;
    using _OutRefType = typename std::iterator_traits<_ForwardIterator>::reference;
    using _InRefType = typename std::iterator_traits<_InputIterator>::reference;

    auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first, __result);

    if constexpr (__onedpl::__internal::__trivial_uninitialized_move<_OutValueType, _OutRefType, _InRefType>)
    {
        return __onedpl::__internal::__pattern_walk2_brick(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last, __result,
            __onedpl::__internal::__brick_copy<decltype(__dispatch_tag)>{});
    }
    else
    {
        return __onedpl::__internal::__pattern_walk2(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last, __result,
            __onedpl::__internal::__op_uninitialized_move<std::decay_t<_ExecutionPolicy>>{});
    }
}

template <class _ExecutionPolicy, class _InputIterator, class _Size, class _ForwardIterator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, _ForwardIterator>
uninitialized_move_n(_ExecutionPolicy&& __exec, _InputIterator __first, _Size __n, _ForwardIterator __result)
{
    using _OutValueType = typename std::iterator_traits<_ForwardIterator>::value_type;
    using _OutRefType = typename std::iterator_traits<_ForwardIterator>::reference;
    using _InRefType = typename std::iterator_traits<_InputIterator>::reference;

    auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first, __result);

    if constexpr (__onedpl::__internal::__trivial_uninitialized_move<_OutValueType, _OutRefType, _InRefType>)
    {
        return __onedpl::__internal::__pattern_walk2_brick_n(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __n, __result,
            __onedpl::__internal::__brick_copy_n<decltype(__dispatch_tag)>{});
    }
    else
    {
        return __onedpl::__internal::__pattern_walk2_n(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __n, __result,
            __onedpl::__internal::__op_uninitialized_move<std::decay_t<_ExecutionPolicy>>{});
    }
}

// [uninitialized.fill]

template <class _ExecutionPolicy, class _ForwardIterator, class _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
uninitialized_fill(_ExecutionPolicy&& __exec, _ForwardIterator __first, _ForwardIterator __last, const _Tp& __value)
{
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first);

    if constexpr (__onedpl::__internal::__trivial_uninitialized_fill<_ValueType, _Tp>)
    {
        __onedpl::__internal::__pattern_fill(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last,
                                                _ValueType(__value));
    }
    else
    {
        __onedpl::__internal::__pattern_uninitialized_walk1(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last,
            __onedpl::__internal::__op_uninitialized_fill<_Tp, std::decay_t<_ExecutionPolicy>>{__value});
    }
}

template <class _ExecutionPolicy, class _ForwardIterator, class _Size, class _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, _ForwardIterator>
uninitialized_fill_n(_ExecutionPolicy&& __exec, _ForwardIterator __first, _Size __n, const _Tp& __value)
{
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first);

    if constexpr (__onedpl::__internal::__trivial_uninitialized_fill<_ValueType, _Tp>)
    {
        return __onedpl::__internal::__pattern_fill_n(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
                                                         __first, __n, _ValueType(__value));
    }
    else
    {
        return __onedpl::__internal::__pattern_uninitialized_walk1_n(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __n,
            __onedpl::__internal::__op_uninitialized_fill<_Tp, std::decay_t<_ExecutionPolicy>>{__value});
    }
}

// [specialized.destroy]

template <class _ExecutionPolicy, class _ForwardIterator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
destroy(_ExecutionPolicy&& __exec, _ForwardIterator __first, _ForwardIterator __last)
{
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    if constexpr (!std::is_trivially_destructible_v<_ValueType>)
    {
        const auto __dispatch_tag =
#if (_PSTL_ICPX_OMP_SIMD_DESTROY_WINDOWS_BROKEN || _ONEDPL_ICPX_OMP_SIMD_DESTROY_WINDOWS_BROKEN)
            __onedpl::__internal::__select_backend(__onedpl::__internal::__get_unvectorized_policy(__exec),
                                                      __first);
#else
            __onedpl::__internal::__select_backend(__exec, __first);
#endif

        __onedpl::__internal::__pattern_walk1(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last,
            __onedpl::__internal::__op_destroy<std::decay_t<_ExecutionPolicy>>{});
    }
}

template <class _ExecutionPolicy, class _ForwardIterator, class _Size>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, _ForwardIterator>
destroy_n(_ExecutionPolicy&& __exec, _ForwardIterator __first, _Size __n)
{
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    if constexpr (std::is_trivially_destructible_v<_ValueType>)
    {
        return __onedpl::__internal::__pstl_next(__first, __n);
    }
    else
    {
        const auto __dispatch_tag =
#if (_PSTL_ICPX_OMP_SIMD_DESTROY_WINDOWS_BROKEN || _ONEDPL_ICPX_OMP_SIMD_DESTROY_WINDOWS_BROKEN)
            __onedpl::__internal::__select_backend(__onedpl::__internal::__get_unvectorized_policy(__exec),
                                                      __first);
#else
            __onedpl::__internal::__select_backend(__exec, __first);
#endif

        return __onedpl::__internal::__pattern_walk1_n(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __n,
            __onedpl::__internal::__op_destroy<std::decay_t<_ExecutionPolicy>>{});
    }
}

// [uninitialized.construct.default]

template <class _ExecutionPolicy, class _ForwardIterator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
uninitialized_default_construct(_ExecutionPolicy&& __exec, _ForwardIterator __first, _ForwardIterator __last)
{
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    if constexpr (!std::is_trivially_default_constructible_v<_ValueType>)
    {
        const auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first);

        __onedpl::__internal::__pattern_uninitialized_walk1(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last,
            __onedpl::__internal::__op_uninitialized_default_construct<std::decay_t<_ExecutionPolicy>>{});
    }
}

template <class _ExecutionPolicy, class _ForwardIterator, class _Size>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, _ForwardIterator>
uninitialized_default_construct_n(_ExecutionPolicy&& __exec, _ForwardIterator __first, _Size __n)
{
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    if constexpr (std::is_trivially_default_constructible_v<_ValueType>)
    {
        return __onedpl::__internal::__pstl_next(__first, __n);
    }
    else
    {
        const auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first);

        return __onedpl::__internal::__pattern_uninitialized_walk1_n(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __n,
            __onedpl::__internal::__op_uninitialized_default_construct<std::decay_t<_ExecutionPolicy>>{});
    }
}

// [uninitialized.construct.value]

template <class _ExecutionPolicy, class _ForwardIterator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
uninitialized_value_construct(_ExecutionPolicy&& __exec, _ForwardIterator __first, _ForwardIterator __last)
{
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first);

    if constexpr (__onedpl::__internal::__trivial_uninitialized_value_construct<_ValueType>)
    {
        __onedpl::__internal::__pattern_fill(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last,
                                                _ValueType());
    }
    else
    {
        __onedpl::__internal::__pattern_uninitialized_walk1(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __last,
            __onedpl::__internal::__op_uninitialized_value_construct<std::decay_t<_ExecutionPolicy>>{});
    }
}

template <class _ExecutionPolicy, class _ForwardIterator, class _Size>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, _ForwardIterator>
uninitialized_value_construct_n(_ExecutionPolicy&& __exec, _ForwardIterator __first, _Size __n)
{
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    auto __dispatch_tag = __onedpl::__internal::__select_backend(__exec, __first);

    if constexpr (__onedpl::__internal::__trivial_uninitialized_value_construct<_ValueType>)
    {
        return __onedpl::__internal::__pattern_fill_n(__dispatch_tag, std::forward<_ExecutionPolicy>(__exec),
                                                         __first, __n, _ValueType());
    }
    else
    {
        return __onedpl::__internal::__pattern_uninitialized_walk1_n(
            __dispatch_tag, std::forward<_ExecutionPolicy>(__exec), __first, __n,
            __onedpl::__internal::__op_uninitialized_value_construct<std::decay_t<_ExecutionPolicy>>{});
    }
}

} // namespace std::__onedpl

#endif // _ONEDPL_GLUE_MEMORY_IMPL_H
