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

#ifndef _ONEDPL_UNSEQ_BACKEND_SIMD_H
#define _ONEDPL_UNSEQ_BACKEND_SIMD_H

#include <type_traits>

#include "utils.h"

// This header defines the minimum set of vector routines required
// to support Parallel STL.
namespace std::__onedpl
{
namespace __unseq_backend
{

// Expect vector width up to 64 (or 512 bit)
inline constexpr ::std::size_t __lane_size = 64;

template <typename _DifferenceType, typename _Function, typename... _Iterators>
auto
__simd_walk_n(_DifferenceType __n, _Function __f, _Iterators... __it)
{
    _ONEDPL_PRAGMA_SIMD
    for (_DifferenceType __i = 0; __i < __n; ++__i)
        __f(__it[__i]...);

    //A conciser writing (__it, ...) produces a warning in -Wunused-value mode.
    return __internal::__get_last_arg(__it...) + __n;
}

// TODO: check whether __simd_first() can be used here
template <class _Index, class _DifferenceType, class _Pred>
bool
__simd_or_impl(_Index __first, _DifferenceType __n, _Pred __pred) noexcept
{
#if (_PSTL_EARLYEXIT_PRESENT || _ONEDPL_EARLYEXIT_PRESENT)
    _DifferenceType __i;
    _ONEDPL_PRAGMA_VECTOR_UNALIGNED
    _ONEDPL_PRAGMA_SIMD_EARLYEXIT
    for (__i = 0; __i < __n; ++__i)
        if (__pred(__first + __i))
            break;
    return __i < __n;
#else
    _DifferenceType __block_size = 4 < __n ? 4 : __n;
    const _Index __last = __first + __n;
    while (__last != __first)
    {
        // Some compilers may have issue with reduction(||:...) and reduction(&&:...),
        // so use DeMorgan dual
        int32_t __flag = 1;
        _ONEDPL_PRAGMA_SIMD_REDUCTION(& : __flag)
        for (_DifferenceType __i = 0; __i < __block_size; ++__i)
            if (__pred(__first + __i))
                __flag = 0;
        if (!__flag)
            return true;

        __first += __block_size;
        if (__last - __first >= __block_size << 1)
        {
            // Double the block _Size.  Any unnecessary iterations can be amortized against work done so far.
            __block_size <<= 1;
        }
        else
        {
            __block_size = __last - __first;
        }
    }
    return false;
#endif
}

template <class _Index, class _DifferenceType, class _Pred>
bool
__simd_or(_Index __first, _DifferenceType __n, _Pred __pred) noexcept
{
    return __unseq_backend::__simd_or_impl(__first, __n, [&__pred](_Index __it) { return __pred(*__it); });
}

template <class _Index, class _DifferenceType, class _Pred>
bool
__simd_or_iter(_Index __first, _DifferenceType __n, _Pred __pred) noexcept
{
    return __unseq_backend::__simd_or_impl(__first, __n, __pred);
}

template <class _Index, class _DifferenceType, class _Compare>
_Index
__simd_first(_Index __first, _DifferenceType __begin, _DifferenceType __end, _Compare __comp) noexcept
{
#if (_PSTL_EARLYEXIT_PRESENT || _ONEDPL_EARLYEXIT_PRESENT)
    _DifferenceType __i = __begin;
    _ONEDPL_PRAGMA_VECTOR_UNALIGNED // Do not generate peel loop part
        _ONEDPL_PRAGMA_SIMD_EARLYEXIT for (; __i < __end; ++__i)
    {
        if (std::invoke(__comp, __first, __i))
        {
            break;
        }
    }
    return __first + __i;
#else
    // Experiments show good block sizes like this
    const _DifferenceType __block_size = 8;
    alignas(__lane_size) _DifferenceType __lane[__block_size] = {0};
    while (__end - __begin >= __block_size)
    {
        _DifferenceType __found = 0;
        _ONEDPL_PRAGMA_VECTOR_UNALIGNED // Do not generate peel loop part
            _ONEDPL_PRAGMA_SIMD_REDUCTION(|
                                          : __found) for (_DifferenceType __i = __begin; __i < __begin + __block_size;
                                                          ++__i)
        {
            const _DifferenceType __t = std::invoke(__comp, __first, __i);
            __lane[__i - __begin] = __t;
            __found |= __t;
        }
        if (__found)
        {
            _DifferenceType __i;
            // This will vectorize
            for (__i = 0; __i < __block_size; ++__i)
            {
                if (__lane[__i])
                {
                    break;
                }
            }
            return __first + __begin + __i;
        }
        __begin += __block_size;
    }

    //Keep remainder scalar
    while (__begin != __end)
    {
        if (std::invoke(__comp, __first, __begin))
        {
            return __first + __begin;
        }
        ++__begin;
    }
    return __first + __end;
#endif //_PSTL_EARLYEXIT_PRESENT || _ONEDPL_EARLYEXIT_PRESENT
}

template <class _Index1, class _DifferenceType, class _Index2, class _Pred>
::std::pair<_Index1, _Index2>
__simd_first(_Index1 __first1, _DifferenceType __n, _Index2 __first2, _Pred __pred) noexcept
{
#if (_PSTL_EARLYEXIT_PRESENT || _ONEDPL_EARLYEXIT_PRESENT)
    _DifferenceType __i = 0;
    _ONEDPL_PRAGMA_VECTOR_UNALIGNED
    _ONEDPL_PRAGMA_SIMD_EARLYEXIT
    for (; __i < __n; ++__i)
        if (__pred(__first1[__i], __first2[__i]))
            break;
    return ::std::make_pair(__first1 + __i, __first2 + __i);
#else
    const _Index1 __last1 = __first1 + __n;
    const _Index2 __last2 = __first2 + __n;
    // Experiments show good block sizes like this
    const _DifferenceType __block_size = 8;
    alignas(__lane_size) _DifferenceType __lane[__block_size] = {0};
    while (__last1 - __first1 >= __block_size)
    {
        _DifferenceType __found = 0;
        _DifferenceType __i;
        _ONEDPL_PRAGMA_VECTOR_UNALIGNED // Do not generate peel loop part
            _ONEDPL_PRAGMA_SIMD_REDUCTION(|
                                          : __found) for (__i = 0; __i < __block_size; ++__i)
        {
            const _DifferenceType __t = __pred(__first1[__i], __first2[__i]);
            __lane[__i] = __t;
            __found |= __t;
        }
        if (__found)
        {
            _DifferenceType __i;
            // This will vectorize
            for (__i = 0; __i < __block_size; ++__i)
            {
                if (__lane[__i])
                    break;
            }
            return ::std::make_pair(__first1 + __i, __first2 + __i);
        }
        __first1 += __block_size;
        __first2 += __block_size;
    }

    //Keep remainder scalar
    for (; __last1 != __first1; ++__first1, (void)++__first2)
        if (__pred(*(__first1), *(__first2)))
            return ::std::make_pair(__first1, __first2);

    return ::std::make_pair(__last1, __last2);
#endif //_PSTL_EARLYEXIT_PRESENT || _ONEDPL_EARLYEXIT_PRESENT
}

template <class _Index, class _DifferenceType, class _Pred>
_DifferenceType
__simd_count(_Index __index, _DifferenceType __n, _Pred __pred) noexcept
{
    _DifferenceType __count = 0;
    _ONEDPL_PRAGMA_SIMD_REDUCTION(+ : __count)
    for (_DifferenceType __i = 0; __i < __n; ++__i)
        if (__pred(*(__index + __i)))
            ++__count;

    return __count;
}

template <class _InputIterator, class _DifferenceType, class _OutputIterator, class _Assigner>
_OutputIterator
__simd_assign(_InputIterator __first, _DifferenceType __n, _OutputIterator __result, _Assigner __assigner) noexcept
{
    _PSTL_USE_NONTEMPORAL_STORES_IF_ALLOWED
    _ONEDPL_PRAGMA_SIMD
    for (_DifferenceType __i = 0; __i < __n; ++__i)
        __assigner(__first + __i, __result + __i);
    return __result + __n;
}

template <bool __Bounded, class _InIterator, class _DifferenceType, class _OutIterator, class _IndexPredicate>
std::pair<_DifferenceType, _DifferenceType>
__simd_selective_copy(_InIterator __first, _DifferenceType __n, _OutIterator __result, _DifferenceType __n_out,
                      _IndexPredicate __pred) noexcept
{
    static_assert(std::is_signed_v<_DifferenceType>);
    _DifferenceType __stop = -1, __write_pos = -1; // to use inclusive scan
    bool __suitable;

#if _ONEDPL_OMP_SIMD_LASTPRIVATE_CONDITIONAL_BROKEN
    _ONEDPL_PRAGMA_SIMD_SCAN_EX(+ : __write_pos, private(__suitable))
#else
    _ONEDPL_PRAGMA_SIMD_SCAN_EX(+ : __write_pos, private(__suitable) lastprivate(conditional : __stop))
#endif
    for (_DifferenceType __i = 0; __i < __n; ++__i)
    {
        __suitable = __pred(__first, __i);
        __write_pos += __suitable;
        _ONEDPL_PRAGMA_SIMD_INCLUSIVE_SCAN(__write_pos)
        if (__suitable)
        {
            if constexpr (__Bounded)
            {
                if (__write_pos < __n_out)
                    __result[__write_pos] = __first[__i];
                if (__write_pos == __n_out) // together with __suitable, the conditions are true for only one index
                    __stop = __i;
            }
            else
                __result[__write_pos] = __first[__i];
        }
    }
    _DifferenceType __cnt = __write_pos + 1;
    return {__stop < 0 ? __n : __stop, __cnt < __n_out ? __cnt : __n_out};
}

template <typename _Iterator, typename _DifferenceType, typename _IndexPredicate>
_DifferenceType
__simd_compute_mask(_Iterator __first, _DifferenceType __n, _IndexPredicate __pred, bool* __mask) noexcept
{
    _DifferenceType __count = 0;

    _ONEDPL_PRAGMA_SIMD_REDUCTION(+ : __count)
    for (_DifferenceType __i = 0; __i < __n; ++__i)
    {
        __mask[__i] = __pred(__first, __i);
        __count += __mask[__i];
    }
    return __count;
}

template <bool __Bounded, class _InputIterator, class _DifferenceType, class _OutputIterator, class _Assigner>
_DifferenceType
__simd_copy_by_mask(_InputIterator __first, _DifferenceType __n, _OutputIterator __result, _DifferenceType __n_out,
                    bool* __mask, _Assigner __assign) noexcept
{
    std::make_signed_t<_DifferenceType> __stop = -1, __write_pos = -1; // to use inclusive scan of the mask

#if _ONEDPL_OMP_SIMD_LASTPRIVATE_CONDITIONAL_BROKEN
    _ONEDPL_PRAGMA_SIMD_SCAN_EX(+ : __write_pos)
#else
    _ONEDPL_PRAGMA_SIMD_SCAN_EX(+ : __write_pos, lastprivate(conditional : __stop))
#endif
    for (_DifferenceType __i = 0; __i < __n; ++__i)
    {
        __write_pos += __mask[__i];
        _ONEDPL_PRAGMA_SIMD_INCLUSIVE_SCAN(__write_pos)
        if (__mask[__i])
        {
            if constexpr (__Bounded)
            {
                if (__write_pos < __n_out)
                    __assign(__first + __i, __result + __write_pos);
                if (__write_pos == __n_out) // together with the mask, the conditions are true for only one index
                    __stop = __i;
            }
            else
                __assign(__first + __i, __result + __write_pos);
        }
    }
    return __stop < 0 ? __n : __stop;
}

template <class _InputIterator, class _DifferenceType, class _OutputIterator1, class _OutputIterator2>
void
__simd_partition_by_mask(_InputIterator __first, _DifferenceType __n, _OutputIterator1 __out_true,
                         _OutputIterator2 __out_false, bool* __mask) noexcept
{
    _DifferenceType __cnt_true = 0, __cnt_false = 0;
    _ONEDPL_PRAGMA_SIMD
    for (_DifferenceType __i = 0; __i < __n; ++__i)
    {
        _ONEDPL_PRAGMA_SIMD_ORDERED_MONOTONIC_2ARGS(__cnt_true : 1, __cnt_false : 1)
        if (__mask[__i])
        {
            __out_true[__cnt_true] = __first[__i];
            ++__cnt_true;
        }
        else
        {
            __out_false[__cnt_false] = __first[__i];
            ++__cnt_false;
        }
    }
}

template <class _Index, class _DifferenceType, class _Tp>
_Index
__simd_fill_n(_Index __first, _DifferenceType __n, const _Tp& __value) noexcept
{
    _PSTL_USE_NONTEMPORAL_STORES_IF_ALLOWED
    _ONEDPL_PRAGMA_SIMD
    for (_DifferenceType __i = 0; __i < __n; ++__i)
        __first[__i] = __value;
    return __first + __n;
}

template <class _Index, class _DifferenceType, class _Generator>
_Index
__simd_generate_n(_Index __first, _DifferenceType __size, _Generator __g) noexcept
{
    _PSTL_USE_NONTEMPORAL_STORES_IF_ALLOWED
    _ONEDPL_PRAGMA_SIMD
    for (_DifferenceType __i = 0; __i < __size; ++__i)
        __first[__i] = __g();
    return __first + __size;
}

template <class _Index, class _BinaryPredicate>
_Index
__simd_adjacent_find(_Index __first, _Index __last, _BinaryPredicate __pred, bool __or_semantic) noexcept
{
    if (__last - __first < 2)
        return __last;

    using _DifferenceType = typename std::iterator_traits<_Index>::difference_type;
    _DifferenceType __i = 0;

#if (_PSTL_EARLYEXIT_PRESENT || _ONEDPL_EARLYEXIT_PRESENT)
    //Some compiler versions fail to compile the following loop when iterators are used. Indices are used instead
    const _DifferenceType __n = __last - __first - 1;
    _ONEDPL_PRAGMA_VECTOR_UNALIGNED
    _ONEDPL_PRAGMA_SIMD_EARLYEXIT
    for (; __i < __n; ++__i)
        if (__pred(__first[__i], __first[__i + 1]))
            break;

    return __i < __n ? __first + __i : __last;
#else
    // Experiments show good block sizes like this
    //TODO: to consider tuning block_size for various data types
    const _DifferenceType __block_size = 8;
    alignas(__lane_size) _DifferenceType __lane[__block_size] = {0};
    while (__last - __first >= __block_size)
    {
        _DifferenceType __found = 0;
        _ONEDPL_PRAGMA_VECTOR_UNALIGNED // Do not generate peel loop part
            _ONEDPL_PRAGMA_SIMD_REDUCTION(|
                                          : __found) for (__i = 0; __i < __block_size - 1; ++__i)
        {
            //TODO: to improve SIMD vectorization
            const _DifferenceType __t = __pred(*(__first + __i), *(__first + __i + 1));
            __lane[__i] = __t;
            __found |= __t;
        }

        //Process a pair of elements on a boundary of a data block
        if (__first + __block_size < __last && __pred(*(__first + __i), *(__first + __i + 1)))
            __lane[__i] = __found = 1;

        if (__found)
        {
            if (__or_semantic)
                return __first;

            // This will vectorize
            for (__i = 0; __i < __block_size; ++__i)
                if (__lane[__i])
                    break;
            return __first + __i; //As far as found is true a __result (__lane[__i] is true) is guaranteed
        }
        __first += __block_size;
    }
    //Process the rest elements
    for (; __last - __first > 1; ++__first)
        if (__pred(*__first, *(__first + 1)))
            return __first;

    return __last;
#endif
}

// It was created to reduce the code inside ::std::enable_if
template <typename _Tp, typename _BinaryOperation>
using __is_arithmetic_plus = ::std::integral_constant<bool, ::std::is_arithmetic_v<_Tp> &&
                                                              (::std::is_same_v<_BinaryOperation, ::std::plus<_Tp>> ||
                                                               ::std::is_same_v<_BinaryOperation, ::std::plus<void>>)>;

template <typename _Tp, typename _BinaryOperation>
inline constexpr bool __is_arithmetic_plus_v = __is_arithmetic_plus<_Tp, _BinaryOperation>::value;

template <typename _DifferenceType, typename _Tp, typename _BinaryOperation, typename _UnaryOperation>
::std::enable_if_t<__is_arithmetic_plus_v<_Tp, _BinaryOperation> && std::is_copy_constructible_v<_Tp>, _Tp>
__simd_transform_reduce(_DifferenceType __n, _Tp __init, _BinaryOperation, _UnaryOperation __f) noexcept
{
    _ONEDPL_PRAGMA_SIMD_REDUCTION(+ : __init)
    for (_DifferenceType __i = 0; __i < __n; ++__i)
        __init += __f(__i);
    return __init;
}

template <typename _Size, typename _Tp, typename _BinaryOperation, typename _UnaryOperation>
::std::enable_if_t<!__is_arithmetic_plus_v<_Tp, _BinaryOperation>, _Tp>
__simd_transform_reduce(_Size __n, _Tp __init, _BinaryOperation __binary_op, _UnaryOperation __f) noexcept
{
    const _Size __block_size = __lane_size / sizeof(_Tp);
    if (__n > 2 * __block_size && __block_size > 1)
    {
        alignas(__lane_size) char __lane_[__lane_size];
        _Tp* __lane = reinterpret_cast<_Tp*>(__lane_);

        // initializer
        _ONEDPL_PRAGMA_SIMD
        for (_Size __i = 0; __i < __block_size; ++__i)
        {
            ::new (__lane + __i) _Tp(__binary_op(__f(__i), __f(__block_size + __i)));
        }
        // main loop
        _Size __i = 2 * __block_size;
        const _Size __last_iteration = __block_size * (__n / __block_size);
        for (; __i < __last_iteration; __i += __block_size)
        {
            _ONEDPL_PRAGMA_SIMD
            for (_Size __j = 0; __j < __block_size; ++__j)
            {
                __lane[__j] = __binary_op(__lane[__j], __f(__i + __j));
            }
        }
        // remainder
        _ONEDPL_PRAGMA_SIMD
        for (_Size __j = 0; __j < __n - __last_iteration; ++__j)
        {
            __lane[__j] = __binary_op(__lane[__j], __f(__last_iteration + __j));
        }
        // combiner
        for (_Size __i = 0; __i < __block_size; ++__i)
        {
            __init = __binary_op(std::move(__init), __lane[__i]);
        }
        // destroyer
        _ONEDPL_PRAGMA_SIMD
        for (_Size __i = 0; __i < __block_size; ++__i)
        {
            __lane[__i].~_Tp();
        }
    }
    else
    {
        for (_Size __i = 0; __i < __n; ++__i)
        {
            __init = __binary_op(std::move(__init), __f(__i));
        }
    }
    return std::move(__init);
}

// Exclusive scan for "+" and arithmetic types
template <class _InputIterator, class _Size, class _OutputIterator, class _UnaryOperation, class _Tp,
          class _BinaryOperation>
::std::enable_if_t<__is_arithmetic_plus_v<_Tp, _BinaryOperation>, ::std::pair<_OutputIterator, _Tp>>
__simd_scan(_InputIterator __first, _Size __n, _OutputIterator __result, _UnaryOperation __unary_op, _Tp __init,
            _BinaryOperation, /*Inclusive*/ ::std::false_type)
{
    _ONEDPL_PRAGMA_SIMD_SCAN(+ : __init)
    for (_Size __i = 0; __i < __n; ++__i)
    {
        __result[__i] = __init;
        _ONEDPL_PRAGMA_SIMD_EXCLUSIVE_SCAN(__init)
        __init += __unary_op(__first[__i]);
    }
    return ::std::make_pair(__result + __n, __init);
}

// As soon as we cannot call __binary_op in "combiner" we create a wrapper over _Tp to encapsulate __binary_op
template <typename _Tp, typename _BinaryOp>
struct _Combiner
{
    _Tp __value;
    _BinaryOp* __bin_op; // Here is a pointer to function because of default ctor

    _Combiner() : __value{}, __bin_op(nullptr) {}
    _Combiner(const _Tp& value, const _BinaryOp* __bin_op) : __value(value), __bin_op(const_cast<_BinaryOp*>(__bin_op)) {}
    // TODO: That copy constructor breaks a private accumulator initialization according to the OpenMP spec:
    // "initializer(omp_priv = omp_orig). That solution was done just for UDR simd bricks, when an identity
    // value unknown and it assumes getting an identity by _Tp value initialization - _Tp{}.
    _Combiner(const _Combiner& __obj) : __value{}, __bin_op(__obj.__bin_op) {}

    // This assignment operator copies the reduced value back to the caller
    // It does not participate in the creation of an initial value,
    // hence its behaviour is different from the copy constructor above
    _Combiner&
    operator=(const _Combiner& __obj) = default;

    void
    operator()(const _Combiner& __obj)
    {
        __value = (*__bin_op)(__value, __obj.__value);
    }
};

// Exclusive scan for other binary operations and types
template <class _InputIterator, class _Size, class _OutputIterator, class _UnaryOperation, class _Tp,
          class _BinaryOperation>
::std::enable_if_t<!__is_arithmetic_plus_v<_Tp, _BinaryOperation>, ::std::pair<_OutputIterator, _Tp>>
__simd_scan(_InputIterator __first, _Size __n, _OutputIterator __result, _UnaryOperation __unary_op, _Tp __init,
            _BinaryOperation __binary_op, /*Inclusive*/ ::std::false_type)
{
    using _CombinerType = _Combiner<_Tp, _BinaryOperation>;
    _CombinerType __init_{__init, &__binary_op};

    _ONEDPL_PRAGMA_DECLARE_REDUCTION(__bin_op, _CombinerType)

    _ONEDPL_PRAGMA_SIMD_SCAN(__bin_op : __init_)
    for (_Size __i = 0; __i < __n; ++__i)
    {
        __result[__i] = __init_.__value;
        _ONEDPL_PRAGMA_SIMD_EXCLUSIVE_SCAN(__init_)
        _ONEDPL_PRAGMA_FORCEINLINE
        __init_.__value = __binary_op(__init_.__value, __unary_op(__first[__i]));
    }
    return ::std::make_pair(__result + __n, __init_.__value);
}

// Inclusive scan for "+" and arithmetic types
template <class _InputIterator, class _Size, class _OutputIterator, class _UnaryOperation, class _Tp,
          class _BinaryOperation>
::std::enable_if_t<__is_arithmetic_plus_v<_Tp, _BinaryOperation>, ::std::pair<_OutputIterator, _Tp>>
__simd_scan(_InputIterator __first, _Size __n, _OutputIterator __result, _UnaryOperation __unary_op, _Tp __init,
            _BinaryOperation, /*Inclusive*/ ::std::true_type)
{
    _ONEDPL_PRAGMA_SIMD_SCAN(+ : __init)
    for (_Size __i = 0; __i < __n; ++__i)
    {
        __init += __unary_op(__first[__i]);
        _ONEDPL_PRAGMA_SIMD_INCLUSIVE_SCAN(__init)
        __result[__i] = __init;
    }
    return ::std::make_pair(__result + __n, __init);
}

// Inclusive scan for other binary operations and types
template <class _InputIterator, class _Size, class _OutputIterator, class _UnaryOperation, class _Tp,
          class _BinaryOperation>
::std::enable_if_t<!__is_arithmetic_plus_v<_Tp, _BinaryOperation>, ::std::pair<_OutputIterator, _Tp>>
__simd_scan(_InputIterator __first, _Size __n, _OutputIterator __result, _UnaryOperation __unary_op, _Tp __init,
            _BinaryOperation __binary_op, ::std::true_type)
{
    using _CombinerType = _Combiner<_Tp, _BinaryOperation>;
    _CombinerType __init_{__init, &__binary_op};

    _ONEDPL_PRAGMA_DECLARE_REDUCTION(__bin_op, _CombinerType)

    _ONEDPL_PRAGMA_SIMD_SCAN(__bin_op : __init_)
    for (_Size __i = 0; __i < __n; ++__i)
    {
        _ONEDPL_PRAGMA_FORCEINLINE
        __init_.__value = __binary_op(__init_.__value, __unary_op(__first[__i]));
        _ONEDPL_PRAGMA_SIMD_INCLUSIVE_SCAN(__init_)
        __result[__i] = __init_.__value;
    }
    return ::std::make_pair(__result + __n, __init_.__value);
}

// [restriction] - ::std::iterator_traits<_ForwardIterator>::value_type should be DefaultConstructible.
// complexity [violation] - We will have at most (__n-1 + number_of_lanes) comparisons instead of at most __n-1.
template <typename _ForwardIterator, typename _Size, typename _Compare>
_ForwardIterator
__simd_min_element(_ForwardIterator __first, _Size __n, _Compare __comp) noexcept
{
    if (__n == 0)
    {
        return __first;
    }

    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;
    struct _ComplexType
    {
        _ValueType __min_val;
        _Size __min_ind;
        _Compare* __min_comp;
        // The default constructor is not used during the algorithm, so it is not required for it.
        // However, some compilers may require it.

        _ComplexType() : __min_val{}, __min_ind{}, __min_comp(nullptr) {}
        _ComplexType(const _ValueType& val, const _Compare* __comp)
            : __min_val(val), __min_ind(0), __min_comp(const_cast<_Compare*>(__comp))
        {
        }
        _ComplexType(const _ComplexType& __obj) = default;

        _ONEDPL_PRAGMA_DECLARE_SIMD
        void
        operator()(const _ComplexType& __obj)
        {
            if (!std::invoke(*__min_comp, __min_val, __obj.__min_val) &&
                (std::invoke(*__min_comp, __obj.__min_val, __min_val) || __obj.__min_ind - __min_ind < 0))
            {
                __min_val = __obj.__min_val;
                __min_ind = __obj.__min_ind;
            }
        }
    };

    _ComplexType __init{*__first, &__comp};

    _ONEDPL_PRAGMA_DECLARE_REDUCTION(__min_func, _ComplexType)

    _ONEDPL_PRAGMA_SIMD_REDUCTION(__min_func : __init)
    for (_Size __i = 1; __i < __n; ++__i)
    {
        const _ValueType __min_val = __init.__min_val;
        const _ValueType __current = __first[__i];
        if (std::invoke(__comp, __current, __min_val))
        {
            __init.__min_val = __current;
            __init.__min_ind = __i;
        }
    }
    return __first + __init.__min_ind;
}

// [restriction] - ::std::iterator_traits<_ForwardIterator>::value_type should be DefaultConstructible.
// complexity [violation] - We will have at most (2*(__n-1) + 4*number_of_lanes) comparisons instead of at most [1.5*(__n-1)].
template <typename _ForwardIterator, typename _Size, typename _Compare>
::std::pair<_ForwardIterator, _ForwardIterator>
__simd_minmax_element(_ForwardIterator __first, _Size __n, _Compare __comp) noexcept
{
    if (__n == 0)
    {
        return ::std::make_pair(__first, __first);
    }
    using _ValueType = typename std::iterator_traits<_ForwardIterator>::value_type;

    struct _ComplexType
    {
        _ValueType __min_val;
        _ValueType __max_val;
        _Size __min_ind;
        _Size __max_ind;
        _Compare* __minmax_comp;
        // The default constructor is not used during the algorithm, so it is not required for it.
        // However, some compilers may require it.

        _ComplexType() : __min_val{}, __max_val{}, __min_ind{}, __max_ind{}, __minmax_comp(nullptr) {}
        _ComplexType(const _ValueType& __min_val, const _ValueType& __max_val, const _Compare* __comp)
            : __min_val(__min_val), __max_val(__max_val), __min_ind(0), __max_ind(0),
              __minmax_comp(const_cast<_Compare*>(__comp))
        {
        }
        _ComplexType(const _ComplexType& __obj) = default;

        _ONEDPL_PRAGMA_DECLARE_SIMD
        void
        operator()(const _ComplexType& __obj)
        {
            // min
            if (std::invoke(*__minmax_comp, __obj.__min_val, __min_val))
            {
                __min_val = __obj.__min_val;
                __min_ind = __obj.__min_ind;
            }
            else if (!std::invoke(*__minmax_comp, __min_val, __obj.__min_val))
            {
                __min_val = __obj.__min_val;
                __min_ind = (__min_ind - __obj.__min_ind < 0) ? __min_ind : __obj.__min_ind;
            }

            // max
            if (std::invoke(*__minmax_comp, __max_val, __obj.__max_val))
            {
                __max_val = __obj.__max_val;
                __max_ind = __obj.__max_ind;
            }
            else if (!std::invoke(*__minmax_comp, __obj.__max_val, __max_val))
            {
                __max_val = __obj.__max_val;
                __max_ind = (__max_ind - __obj.__max_ind < 0) ? __obj.__max_ind : __max_ind;
            }
        }
    };

    _ComplexType __init{*__first, *__first, &__comp};

    _ONEDPL_PRAGMA_DECLARE_REDUCTION(__min_func, _ComplexType);

    _ONEDPL_PRAGMA_SIMD_REDUCTION(__min_func : __init)
    for (_Size __i = 1; __i < __n; ++__i)
    {
        auto __min_val = __init.__min_val;
        auto __max_val = __init.__max_val;
        auto __current = __first[__i];
        if (std::invoke(__comp, __current, __min_val))
        {
            __init.__min_val = __current;
            __init.__min_ind = __i;
        }
        else if (!std::invoke(__comp, __current, __max_val))
        {
            __init.__max_val = __current;
            __init.__max_ind = __i;
        }
    }
    return ::std::make_pair(__first + __init.__min_ind, __first + __init.__max_ind);
}

template <class _InputIterator, class _DifferenceType, class _OutputIterator1, class _OutputIterator2,
          class _UnaryPredicate>
::std::pair<_OutputIterator1, _OutputIterator2>
__simd_partition_copy(_InputIterator __first, _DifferenceType __n, _OutputIterator1 __out_true,
                      _OutputIterator2 __out_false, _UnaryPredicate __pred) noexcept
{
    _DifferenceType __cnt_true = 0, __cnt_false = 0;

    _ONEDPL_PRAGMA_SIMD
    for (_DifferenceType __i = 0; __i < __n; ++__i)
    {
        _ONEDPL_PRAGMA_SIMD_ORDERED_MONOTONIC_2ARGS(__cnt_true : 1, __cnt_false : 1)
        if (__pred(__first[__i]))
        {
            __out_true[__cnt_true] = __first[__i];
            ++__cnt_true;
        }
        else
        {
            __out_false[__cnt_false] = __first[__i];
            ++__cnt_false;
        }
    }
    return ::std::make_pair(__out_true + __cnt_true, __out_false + __cnt_false);
}

template <class _ForwardIterator1, class _ForwardIterator2, class _BinaryPredicate>
_ForwardIterator1
__simd_find_first_of(_ForwardIterator1 __first, _ForwardIterator1 __last, _ForwardIterator2 __s_first,
                     _ForwardIterator2 __s_last, _BinaryPredicate __pred) noexcept
{
    using _DifferencType = typename std::iterator_traits<_ForwardIterator1>::difference_type;

    const _DifferencType __n1 = __last - __first;
    const _DifferencType __n2 = __s_last - __s_first;
    if (__n1 == 0 || __n2 == 0)
    {
        return __last; // according to the standard
    }

    // Common case
    // If first sequence larger than second then we'll run simd_first with parameters of first sequence.
    // Otherwise, vice versa.
    if (__n1 < __n2)
    {
        auto __u_pred =
            [__pred, __first](auto&& __val) mutable { return __pred(std::forward<decltype(__val)>(__val), *__first); };
        for (; __first != __last; ++__first)
        {
            if (__unseq_backend::__simd_or(__s_first, __n2, __u_pred))
            {
                return __first;
            }
        }
    }
    else
    {
        for (; __s_first != __s_last; ++__s_first)
        {
            const auto __result = __unseq_backend::__simd_first(
                __first, _DifferencType(0), __n1, [__s_first, &__pred](_ForwardIterator1 __it, _DifferencType __i) {
                    return __pred(__it[__i], *__s_first);
                });
            if (__result != __last)
            {
                return __result;
            }
        }
    }
    return __last;
}

template <class _RandomAccessIterator, class _DifferenceType, class _UnaryPredicate>
_RandomAccessIterator
__simd_remove_if(_RandomAccessIterator __first, _DifferenceType __n, _UnaryPredicate __pred) noexcept
{
    // find first element we need to remove
    auto __start = __unseq_backend::__simd_first(__first, _DifferenceType(0), __n, __internal::__pred_at_index{__pred});
    __n -= __start - __first;

    // if we have in sequence only one element that pred(__start[1]) != false we can exit the function
    if (__n < 2)
    {
        return __start;
    }

    _DifferenceType __cnt = 0;
    _ONEDPL_PRAGMA_SIMD
    for (_DifferenceType __i = 1; __i < __n; ++__i)
    {
        _ONEDPL_PRAGMA_SIMD_ORDERED_MONOTONIC(__cnt : 1)
        if (!__pred(__start[__i]))
        {
            __start[__cnt] = ::std::move(__start[__i]);
            ++__cnt;
        }
    }
    return __start + __cnt;
}
} // namespace __unseq_backend
} // namespace std::__onedpl

#endif // _ONEDPL_UNSEQ_BACKEND_SIMD_H
