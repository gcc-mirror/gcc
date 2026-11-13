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

#ifndef _ONEDPL_UTILS_H
#define _ONEDPL_UTILS_H

#include "onedpl_config.h"
#include "tuple_impl.h" // Internal tuple and get specializations needed by __segmented_scan_fun

#include <new>
#include <tuple>
#include <utility>
#include <limits>
#include <climits> // for CHAR_BIT
#include <iterator>
#include <functional>
#include <type_traits>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <exception>

#if _ONEDPL_BACKEND_SYCL
#    include "hetero/dpcpp/sycl_defs.h"
#    include "hetero/dpcpp/sycl_iterator.h"
#endif

#if __has_include(<bit>)
#    include <bit>
#endif

#if !(__cpp_lib_bit_cast >= 201806L)
#    ifndef __has_builtin
#        define __has_builtin(__x) 0
#    endif
#    include <cstring> // memcpy
#endif

#if _ONEDPL_CPP20_CONCEPTS_PRESENT
#    include <concepts> // for std::equality_comparable_with
#endif

#include "functional_impl.h"

namespace std::__onedpl
{
namespace __internal
{

template <typename _Iterator>
using __is_const_iterator =
    typename ::std::is_const<::std::remove_pointer_t<typename ::std::iterator_traits<_Iterator>::pointer>>;

template <typename _Fp>
auto
__except_handler(_Fp __f) -> decltype(__f())
{
    try
    {
        return __f();
    }
    catch (const ::std::bad_alloc&)
    {
        throw; // re-throw bad_alloc according to the standard [algorithms.parallel.exceptions]
    }
    catch (...)
    {
        ::std::terminate(); // Good bye according to the standard [algorithms.parallel.exceptions]
    }
}

//! Logical negation of a predicate
template <typename _Pred>
class __not_pred
{
    _Pred _M_pred;

  public:
    explicit __not_pred(_Pred __pred) : _M_pred(__pred) {}

    template <typename... _Args>
    bool
    operator()(_Args&&... __args) const
    {
        return !std::invoke(_M_pred, std::forward<_Args>(__args)...);
    }
};

//! Change the order of arguments when invoking a binary predicate
template <typename _Pred>
class __reorder_pred
{
    mutable _Pred _M_pred;

  public:
    explicit __reorder_pred(_Pred __pred) : _M_pred(__pred) {}

    template <typename _FTp, typename _STp>
    bool
    operator()(_FTp&& __a, _STp&& __b) const
    {
        return std::invoke(_M_pred, std::forward<_STp>(__b), std::forward<_FTp>(__a));
    }
};

//! Apply a predicate to an element at a given index of a random-access sequence
template <typename _Pred>
class __pred_at_index
{
    mutable _Pred _M_pred;

  public:
    explicit __pred_at_index(_Pred __pred) : _M_pred(__pred) {}

    template <typename _RandomAccessTp, typename _IndexTp>
    bool
    operator()(_RandomAccessTp&& __arr, _IndexTp __i) const
    {
        return _M_pred(__arr[__i]);
    }
};

//! Apply a predicate to two consecutive elements of a random-access sequence to find non-equivalent (unique) ones
template <typename _Pred, bool _CheckZero = false>
class __unique_at_index
{
    mutable _Pred _M_pred;

  public:
    explicit __unique_at_index(_Pred __pred) : _M_pred(__pred) {}

    template <typename _RandomAccessTp, typename _IndexTp>
    bool
    operator()(_RandomAccessTp&& __arr, _IndexTp __i) const
    {
        if constexpr (_CheckZero)
        {
            if (__i == 0)
                return true;
        }
        else
            static_assert(std::is_signed_v<_IndexTp>, "The index of an unsigned type can cause a wraparound error.");

        return !_M_pred(__arr[__i], __arr[__i - 1]);
    }
};

//! Custom assignment operator used in copy_if and other algorithms using predicates
class __pstl_assign
{
  public:
    // rvalue reference used for output parameter to allow assignment of std::tuple of references.
    // The output is the second argument because the output range is passed to the algorithm as the second range.
    template <typename _Xp, typename _Yp>
    void
    operator()(const _Xp& __x, _Yp&& __y) const
    {
        ::std::forward<_Yp>(__y) = __x;
    }
};

template <typename _F, typename _Proj>
struct __unary_op
{
    //'mutable' is to relax the requirements for a user functor or/and projection type operator() may be non-const
    mutable _F __f;
    mutable _Proj __proj;

    template <typename _TValue>
    decltype(auto)
    operator()(_TValue&& __val) const
    {
        return std::invoke(__f, std::invoke(__proj, std::forward<_TValue>(__val)));
    }
};

template <typename _F, typename _Proj1, typename _Proj2>
struct __binary_op
{
    //'mutable' is to relax the requirements for a user functor or/and projection type operator() may be non-const
    mutable _F __f;
    mutable _Proj1 __proj1;
    mutable _Proj2 __proj2;

    template <typename _TValue1, typename _TValue2>
    decltype(auto)
    operator()(_TValue1&& __val1, _TValue2&& __val2) const
    {
        return std::invoke(__f, std::invoke(__proj1, std::forward<_TValue1>(__val1)),
                           std::invoke(__proj2, std::forward<_TValue2>(__val2)));
    }
};

//! Specialization of __reorder_pred over __binary_op should change the order of calls
template <typename _Pred, typename _Proj1, typename _Proj2>
class __reorder_pred<__binary_op<_Pred, _Proj1, _Proj2>> : public __binary_op<__reorder_pred<_Pred>, _Proj1, _Proj2>
{
  public:
    using __base = __binary_op<__reorder_pred<_Pred>, _Proj1, _Proj2>;
    explicit __reorder_pred(__binary_op<_Pred, _Proj1, _Proj2> __op)
        : __base(__reorder_pred<_Pred>{__op.__f}, __op.__proj1, __op.__proj2) {}
};

//! "==" comparison.
/** Not called "equal" to avoid (possibly unfounded) concerns about accidental invocation via
    argument-dependent name lookup by code expecting to find the usual ::std::equal. */
class __pstl_equal
{
  public:
    template <typename _Xp, typename _Yp>
    bool
    operator()(_Xp&& __x, _Yp&& __y) const
    {
        return ::std::forward<_Xp>(__x) == ::std::forward<_Yp>(__y);
    }
};

//! "<" comparison.
class __pstl_less
{
  public:
    template <typename _Xp, typename _Yp>
    bool
    operator()(_Xp&& __x, _Yp&& __y) const
    {
        return ::std::forward<_Xp>(__x) < ::std::forward<_Yp>(__y);
    }
};

//! ">" comparison.
class __pstl_greater
{
  public:
    template <typename _Xp, typename _Yp>
    bool
    operator()(_Xp&& __x, _Yp&& __y) const
    {
        return ::std::forward<_Xp>(__x) > ::std::forward<_Yp>(__y);
    }
};

//! General "+" operation
class __pstl_plus
{
  public:
    template <typename _Xp, typename _Yp>
    auto
    operator()(_Xp&& __x, _Yp&& __y) const -> decltype(::std::forward<_Xp>(__x) + ::std::forward<_Yp>(__y))
    {
        return ::std::forward<_Xp>(__x) + ::std::forward<_Yp>(__y);
    }
};

//! min calculation.
class __pstl_min
{
  public:
    template <typename _Xp, typename _Yp>
    auto
    operator()(_Xp&& __x, _Yp&& __y) const
        -> decltype((::std::forward<_Xp>(__x) < ::std::forward<_Yp>(__y)) ? ::std::forward<_Xp>(__x)
                                                                          : ::std::forward<_Yp>(__y))
    {
        return (::std::forward<_Xp>(__x) < ::std::forward<_Yp>(__y)) ? ::std::forward<_Xp>(__x)
                                                                     : ::std::forward<_Yp>(__y);
    }
};

//! max calculation.
class __pstl_max
{
  public:
    template <typename _Xp, typename _Yp>
    auto
    operator()(_Xp&& __x, _Yp&& __y) const
        -> decltype((::std::forward<_Xp>(__x) > ::std::forward<_Yp>(__y)) ? ::std::forward<_Xp>(__x)
                                                                          : ::std::forward<_Yp>(__y))
    {
        return (::std::forward<_Xp>(__x) > ::std::forward<_Yp>(__y)) ? ::std::forward<_Xp>(__x)
                                                                     : ::std::forward<_Yp>(__y);
    }
};

//! Like a polymorphic lambda for ==value
template <typename _Tp>
class __equal_value
{
    const _Tp _M_value;

  public:
    explicit __equal_value(const _Tp& __value) : _M_value(__value) {}

    template <typename _Arg>
    bool
    operator()(_Arg&& __arg) const
    {
        return ::std::forward<_Arg>(__arg) == _M_value;
    }
};

//! Logical negation of ==value
template <typename _Tp>
class __not_equal_value
{
    const _Tp _M_value;

  public:
    explicit __not_equal_value(const _Tp& __value) : _M_value(__value) {}

    template <typename _Arg>
    bool
    operator()(_Arg&& __arg) const
    {
        return !(::std::forward<_Arg>(__arg) == _M_value);
    }
};

template <typename _Tp>
class __set_value
{
    const _Tp _M_value;

  public:
    explicit __set_value(const _Tp& __value) : _M_value(__value) {}

    template <typename _Arg>
    void
    operator()(_Arg&& __arg) const
    {
        std::forward<_Arg>(__arg) = _M_value;
    }
};

//TODO: to do the same fix  for output type (by re-using __transform_functor if applicable) for the other functor below:
// __transform_if_unary_functor, __transform_if_binary_functor, __replace_functor
template <typename _F, typename _RevTag = std::false_type>
class __transform_functor
{
    mutable _F __f;

  public:
    explicit __transform_functor(_F __f) : __f(std::move(__f)) {}

    template <typename _Input1Type, typename _Input2Type, typename _OutputType>
    void
    operator()(_Input1Type&& __x, _Input2Type&& __y, _OutputType&& __output) const
    {
        if constexpr (_RevTag())
            __transform_impl(std::forward<_OutputType>(__output), std::forward<_Input1Type>(__y),
                             std::forward<_Input2Type>(__x));
        else
            __transform_impl(std::forward<_OutputType>(__output), std::forward<_Input1Type>(__x),
                             std::forward<_Input2Type>(__y));
    }

    template <typename _InputType, typename _OutputType>
    void
    operator()(_InputType&& __x, _OutputType&& __output) const
    {
        __transform_impl(std::forward<_OutputType>(__output), std::forward<_InputType>(__x));
    }

  private:
    template <typename _OutputType, typename... _Args>
    void
    __transform_impl(_OutputType&& __output, _Args&&... __args) const
    {
        static_assert(sizeof...(_Args) < 3, "A functor supports either unary or binary transformation");
        static_assert(::std::is_invocable_v<_F, _Args...>, "A functor cannot be called with the passed arguments");
        std::forward<_OutputType>(__output) = __f(std::forward<_Args>(__args)...);
    }
};

template <typename _UnaryOper, typename _UnaryPred>
class __transform_if_unary_functor
{
    mutable _UnaryOper _M_oper;
    mutable _UnaryPred _M_pred;

  public:
    explicit __transform_if_unary_functor(_UnaryOper __op, _UnaryPred __pred)
        : _M_oper(std::move(__op)), _M_pred(std::move(__pred))
    {
    }

    template <typename _Input1Type, typename _OutputType>
    void
    operator()(const _Input1Type& __x, _OutputType& __y) const
    {
        if (_M_pred(__x))
            __y = _M_oper(__x);
    }
};

template <typename _BinaryOper, typename _BinaryPred>
class __transform_if_binary_functor
{
    mutable _BinaryOper _M_oper;
    mutable _BinaryPred _M_pred;

  public:
    explicit __transform_if_binary_functor(_BinaryOper __op, _BinaryPred __pred)
        : _M_oper(std::move(__op)), _M_pred(std::move(__pred))
    {
    }

    template <typename _Input1Type, typename _Input2Type, typename _OutputType>
    void
    operator()(const _Input1Type& __x, const _Input2Type& __y, _OutputType& __z) const
    {
        if (_M_pred(__x, __y))
            __z = _M_oper(__x, __y);
    }
};

template <typename _Tp, typename _Pred>
class __replace_functor
{
    const _Tp _M_value;
    _Pred _M_pred;

  public:
    __replace_functor(const _Tp& __value, _Pred __pred) : _M_value(__value), _M_pred(__pred) {}

    template <typename _OutputType>
    void
    operator()(_OutputType& __elem) const
    {
        if (_M_pred(__elem))
            __elem = _M_value;
    }
};

template <typename _Tp, typename _Pred>
class __replace_copy_functor
{
    const _Tp _M_value;
    _Pred _M_pred;

  public:
    __replace_copy_functor(const _Tp& __value, _Pred __pred) : _M_value(__value), _M_pred(__pred) {}

    template <typename _InputType, typename _OutputType>
    void
    operator()(_InputType&& __x, _OutputType&& __y) const
    {
        if (_M_pred(__x))
            std::forward<_OutputType>(__y) = _M_value;
        else
            std::forward<_OutputType>(__y) = std::forward<_InputType>(__x);
    }
};

//! Like ::std::next, but with specialization for dpcpp case
template <typename _Iter>
_Iter
__pstl_next(_Iter __iter, typename ::std::iterator_traits<_Iter>::difference_type __n = 1)
{
    return ::std::next(__iter, __n);
}

#if _ONEDPL_BACKEND_SYCL
template <sycl::access::mode _Mode, typename... _Params>
__onedpl::__internal::sycl_iterator<_Mode, _Params...>
__pstl_next(
    __onedpl::__internal::sycl_iterator<_Mode, _Params...> __iter,
    typename ::std::iterator_traits<__onedpl::__internal::sycl_iterator<_Mode, _Params...>>::difference_type __n = 1)
{
    return __iter + __n;
}
#endif

template <typename _ForwardIterator, typename _Compare, typename _CompareIt>
_ForwardIterator
__cmp_iterators_by_values(_ForwardIterator __a, _ForwardIterator __b, _Compare __comp, _CompareIt __comp_it)
{
    if (__comp_it(__a, __b))
    { // we should return closer iterator
        return std::invoke(__comp, *__b, *__a) ? __b : __a;
    }
    else
    {
        return std::invoke(__comp, *__a, *__b) ? __a : __b;
    }
}

// Aliases for adjacent_find compile-time dispatching
using __or_semantic = ::std::true_type;
using __first_semantic = ::std::false_type;

// is_callable_object
template <typename _Tp, typename = void>
struct __is_callable_object : ::std::false_type
{
};

template <typename _Tp>
struct __is_callable_object<_Tp, ::std::void_t<decltype(&_Tp::operator())>> : ::std::true_type
{
};

// is_pointer_to_const_member
template <typename _Tp>
struct __is_pointer_to_const_member_impl : ::std::false_type
{
};

template <typename _Ret, typename _Up, typename... _Args>
struct __is_pointer_to_const_member_impl<_Ret (_Up::*)(_Args...) const> : ::std::true_type
{
};

template <typename _Ret, typename _Up, typename... _Args>
struct __is_pointer_to_const_member_impl<_Ret (_Up::*)(_Args...) const noexcept> : ::std::true_type
{
};

template <typename _Tp, bool = __is_callable_object<_Tp>::value>
struct __is_pointer_to_const_member : ::std::false_type
{
};

template <typename _Tp>
struct __is_pointer_to_const_member<_Tp, true> : __is_pointer_to_const_member_impl<decltype(&_Tp::operator())>
{
};

// is_const_callable_object to check whether we call const or non-const object
template <typename _Tp>
using __is_const_callable_object =
    ::std::integral_constant<bool, __is_callable_object<_Tp>::value && __is_pointer_to_const_member<_Tp>::value>;

template <typename _Tp>
inline constexpr bool __is_const_callable_object_v = __is_const_callable_object<_Tp>::value;

struct __next_to_last
{
    template <typename _Iterator>
    ::std::enable_if_t<::std::is_base_of_v<::std::random_access_iterator_tag,
                                           typename ::std::iterator_traits<_Iterator>::iterator_category>,
                       _Iterator>
    operator()(_Iterator __it, _Iterator __last, typename ::std::iterator_traits<_Iterator>::difference_type __n)
    {
        return __n > __last - __it ? __last : __it + __n;
    }

    template <typename _Iterator>
    ::std::enable_if_t<!::std::is_base_of_v<::std::random_access_iterator_tag,
                                            typename ::std::iterator_traits<_Iterator>::iterator_category>,
                       _Iterator>
    operator()(_Iterator __it, _Iterator __last, typename ::std::iterator_traits<_Iterator>::difference_type __n)
    {
        for (; --__n >= 0 && __it != __last; ++__it)
            ;
        return __it;
    }
};

template <typename _Tp, class _Enable = void>
class __future;

// empty base class for type erasure
struct __lifetime_keeper_base
{
    virtual ~__lifetime_keeper_base() = default;
};

// derived class to keep temporaries (e.g. buffer) alive
template <typename... _Ts>
struct __lifetime_keeper : public __lifetime_keeper_base
{
    ::std::tuple<_Ts...> __my_tmps;
    __lifetime_keeper(_Ts... __t) : __my_tmps(::std::make_tuple(__t...)) {}
};

//-----------------------------------------------------------------------
// Generic bit- and number-manipulation routines
//-----------------------------------------------------------------------

// Bitwise type casting, same as C++20 std::bit_cast
template <typename _Dst, typename _Src>
::std::enable_if_t<
    sizeof(_Dst) == sizeof(_Src) && ::std::is_trivially_copyable_v<_Dst> && ::std::is_trivially_copyable_v<_Src>, _Dst>
__dpl_bit_cast(const _Src& __src) noexcept
{
#if __cpp_lib_bit_cast >= 201806L
    return ::std::bit_cast<_Dst>(__src);
#elif _ONEDPL_BACKEND_SYCL && _ONEDPL_SYCL2020_BITCAST_PRESENT
    return sycl::bit_cast<_Dst>(__src);
#elif __has_builtin(__builtin_bit_cast)
    return __builtin_bit_cast(_Dst, __src);
#else
    _Dst __result;
    ::std::memcpy(&__result, &__src, sizeof(_Dst));
    return __result;
#endif
}

// The max power of 2 not exceeding the given value, same as C++20 std::bit_floor
template <typename _Tp>
::std::enable_if_t<::std::is_integral_v<_Tp> && ::std::is_unsigned_v<_Tp>, _Tp>
__dpl_bit_floor(_Tp __x) noexcept
{
    if (__x == 0)
        return 0;
#if __cpp_lib_int_pow2 >= 202002L && !_ONEDPL_STD_BIT_FLOOR_BROKEN
    return ::std::bit_floor(__x);
#elif _ONEDPL_BACKEND_SYCL
    // Use the count-leading-zeros function
    return _Tp{1} << (sizeof(_Tp) * CHAR_BIT - sycl::clz(__x) - 1);
#else
    // Fill all the lower bits with 1s
    __x |= (__x >> 1);
    __x |= (__x >> 2);
    __x |= (__x >> 4);
    if constexpr (sizeof(_Tp) > 1) __x |= (__x >> 8);
    if constexpr (sizeof(_Tp) > 2) __x |= (__x >> 16);
    if constexpr (sizeof(_Tp) > 4) __x |= (__x >> 32);
    __x += 1; // Now it equals to the next greater power of 2, or 0 in case of wraparound
    return (__x == 0) ? _Tp{1} << (sizeof(_Tp) * CHAR_BIT - 1) : __x >> 1;
#endif
}

// The max power of 2 not smaller than the given value, same as C++20 std::bit_ceil
template <typename _Tp>
::std::enable_if_t<::std::is_integral_v<_Tp> && ::std::is_unsigned_v<_Tp>, _Tp>
__dpl_bit_ceil(_Tp __x) noexcept
{
    return ((__x & (__x - 1)) != 0) ? __dpl_bit_floor(__x) << 1 : __x;
}

// rounded up result of (__number / __divisor)
template <typename _T1, typename _T2>
constexpr auto
__dpl_ceiling_div(_T1 __number, _T2 __divisor)
{
    return (__number + __divisor - 1) / __divisor;
}

template <typename _Tp>
std::enable_if_t<std::is_floating_point_v<_Tp>, bool>
__dpl_signbit(const _Tp& __x)
{
    return std::signbit(__x);
}

// This prevents ambiguity with std::signbit for integral types on MSVC without requiring double support
template <typename _Tp>
std::enable_if_t<!std::is_floating_point_v<_Tp>, bool>
__dpl_signbit(const _Tp& __x)
{
    using __unsigned_type = std::make_unsigned_t<_Tp>;
    static_assert(std::is_signed_v<_Tp>, "Only signed types have a signbit.");
    constexpr __unsigned_type __mask = (__unsigned_type{1} << (sizeof(_Tp) * 8 - 1));
    return (__x & __mask) != 0;
}

//-----------------------------------------------------------------------
// Order-preserving bitwise casts to unsigned integrals, used by radix sort
//-----------------------------------------------------------------------

template <std::size_t __size>
struct __uint_for_size;
template <>
struct __uint_for_size<2>
{
    using type = std::uint16_t;
};
template <>
struct __uint_for_size<4>
{
    using type = std::uint32_t;
};
template <>
struct __uint_for_size<8>
{
    using type = std::uint64_t;
};
template <std::size_t __size>
using __uint_for_size_t = typename __uint_for_size<__size>::type;

// The floating-point types __order_preserving_cast is defined for: the ones with an unsigned integer of the same
// size to map onto. A wider type, e.g. a 128-bit long double, is not supported.
template <typename _Tp>
inline constexpr bool __is_radix_sort_float_v =
#if _ONEDPL_BACKEND_SYCL
    std::is_same_v<_Tp, sycl::half> ||
#    if defined(SYCL_EXT_ONEAPI_BFLOAT16)
    std::is_same_v<_Tp, sycl::ext::oneapi::bfloat16> ||
#    endif // defined(SYCL_EXT_ONEAPI_BFLOAT16)
#endif     // _ONEDPL_BACKEND_SYCL
    (std::is_floating_point_v<_Tp> && (sizeof(_Tp) == sizeof(std::uint32_t) || sizeof(_Tp) == sizeof(std::uint64_t)));

// Do not use bool directly - other unsupported types may be implicitly converted to bool
template <bool __is_ascending, typename _BoolT, std::enable_if_t<std::is_same_v<_BoolT, bool>, int> = 0>
bool
__order_preserving_cast(_BoolT __val)
{
    if constexpr (__is_ascending)
        return __val;
    else
        return !__val;
}

template <bool __is_ascending, typename _UInt,
          std::enable_if_t<std::is_unsigned_v<_UInt> && !std::is_same_v<_UInt, bool>, int> = 0>
_UInt
__order_preserving_cast(_UInt __val)
{
    if constexpr (__is_ascending)
        return __val;
    else
        return ~__val; //bitwise inversion
}

template <bool __is_ascending, typename _Int,
          std::enable_if_t<std::is_integral_v<_Int> && std::is_signed_v<_Int>, int> = 0>
std::make_unsigned_t<_Int>
__order_preserving_cast(_Int __val)
{
    using _UInt = std::make_unsigned_t<_Int>;
    // mask: 100..0 for ascending, 011..1 for descending
    constexpr _UInt __mask =
        (__is_ascending) ? _UInt(1) << std::numeric_limits<_Int>::digits : std::numeric_limits<_UInt>::max() >> 1;
    return __val ^ __mask;
}

template <bool __is_ascending, typename _Float, std::enable_if_t<__is_radix_sort_float_v<_Float>, int> = 0>
__uint_for_size_t<sizeof(_Float)>
__order_preserving_cast(_Float __val)
{
    using _UInt = __uint_for_size_t<sizeof(_Float)>;
    constexpr int __bits = std::numeric_limits<_UInt>::digits;
    constexpr _UInt __sign_mask = _UInt(1) << (__bits - 1);
    constexpr _UInt __magnitude_mask = _UInt(__sign_mask - 1);

    // Map +0/-0 to the uppermost bit to place zero at the negative/positive boundary in its unsigned representation.
    if (__val == _Float{0})
        return __sign_mask;

    _UInt __uint_val = __dpl_bit_cast<_UInt>(__val);
    _UInt __mask;
    if constexpr (__is_ascending)
        __mask = ((__uint_val & __sign_mask) == 0) ? __sign_mask : std::numeric_limits<_UInt>::max();
    else
        __mask = ((__uint_val & __sign_mask) == 0) ? __magnitude_mask : _UInt(0);
    return __uint_val ^ __mask;
}

template <typename _Size, typename _Comparator>
_Size
__pstl_lower_bound_impl(_Size __first, _Size __last, _Comparator&& __comp)
{
    auto __n = __last - __first;
    auto __cur = __n;
    _Size __idx;
    while (__n > 0)
    {
        __idx = __first;
        __cur = __n / 2;
        __idx += __cur;

        if (std::invoke(__comp, __idx))
        {
            __n -= __cur + 1;
            __first = ++__idx;
        }
        else
            __n = __cur;
    }
    return __first;
}

template <typename _Rng1, typename _Size1, typename _Size2, typename _Rng2, typename _Compare, typename _Proj1,
          typename _Proj2>
_Size1
__pstl_lower_bound_idx(_Rng1 __rng1, _Size1 __first1, _Size1 __last1, _Rng2 __rng2, _Size2 __rng2_idx, _Compare __comp,
                       _Proj1 __proj1, _Proj2 __proj2)
{
    return __pstl_lower_bound_impl(__first1, __last1,
                                   [__rng1, __rng2, __rng2_idx, __comp, __proj1, __proj2](_Size1 __rng1_idx) mutable {
                                       return std::invoke(__comp, std::invoke(__proj1, __rng1[__rng1_idx]),
                                                          std::invoke(__proj2, __rng2[__rng2_idx]));
                                   });
}

template <typename _Rng1, typename _Size1, typename _Rng2It, typename _Compare, typename _Proj1, typename _Proj2>
_Size1
__pstl_lower_bound(_Rng1 __rng1, _Size1 __first1, _Size1 __last1, _Rng2It __rng2_it, _Compare __comp, _Proj1 __proj1,
                   _Proj2 __proj2)
{
    return __pstl_lower_bound_impl(
        __first1, __last1, [__rng1, __rng2_it, __comp, __proj1, __proj2](_Size1 __rng1_idx) mutable {
            return std::invoke(__comp, std::invoke(__proj1, __rng1[__rng1_idx]), std::invoke(__proj2, *__rng2_it));
        });
}

template <typename _Rng1, typename _Size1, typename _Size2, typename _Rng2, typename _Compare, typename _Proj1,
          typename _Proj2>
_Size1
__pstl_upper_bound_idx(_Rng1 __rng1, _Size1 __first1, _Size1 __last1, _Rng2 __rng2, _Size2 __rng2_idx, _Compare __comp,
                       _Proj1 __proj1, _Proj2 __proj2)
{
    __reorder_pred<_Compare> __reordered_comp{__comp};
    __not_pred<decltype(__reordered_comp)> __negation_reordered_comp{__reordered_comp};

    return __pstl_lower_bound_idx(__rng1, __first1, __last1, __rng2, __rng2_idx, __negation_reordered_comp, __proj1, __proj2);
}

template <typename _Rng1, typename _Size1, typename _Rng2It, typename _Compare, typename _Proj1, typename _Proj2>
_Size1
__pstl_upper_bound(_Rng1 __rng1, _Size1 __first1, _Size1 __last1, _Rng2It __rng2_it, _Compare __comp, _Proj1 __proj1,
                   _Proj2 __proj2)
{
    __reorder_pred<_Compare> __reordered_comp{__comp};
    __not_pred<decltype(__reordered_comp)> __negation_reordered_comp{__reordered_comp};

    return __pstl_lower_bound(__rng1, __first1, __last1, __rng2_it, __negation_reordered_comp, __proj1, __proj2);
}

template <typename _Rng1, typename _Size1, typename _Size2, typename _Rng2, typename _Compare, typename _Proj1,
          typename _Proj2>
_Size1
__pstl_right_bound_idx(_Rng1 __rng1, _Size1 __first1, _Size1 __last1, _Rng2 __rng2, _Size2 __rng2_idx, _Compare __comp,
                       _Proj1 __proj1, _Proj2 __proj2)
{
    return __pstl_upper_bound_idx(__rng1, __first1, __last1, __rng2, __rng2_idx, __comp, __proj1, __proj2);
}

// Performs a "biased" binary search targets the split point close to one edge of the range.
// When __bias_last==true, it searches first near the last element, otherwise it searches first near the first element.
// After each iteration which fails to capture the element in the small side, it reduces the "bias", eventually
// resulting in a standard binary search.
template <bool __bias_last = true, typename _Rng1, typename _Size1, typename _Size2, typename _Rng2, typename _Compare,
          typename _Proj1, typename _Proj2>
_Size1
__biased_lower_bound_idx(_Rng1 __rng1, _Size1 __first1, _Size1 __last1, _Rng2 __rng2, _Size2 __rng2_idx,
                         _Compare __comp, _Proj1 __proj1, _Proj2 __proj2)
{
    auto __n = __last1 - __first1;
    std::int8_t __shift_right_div = 10; // divide by 2^10 = 1024
    _Size1 __it = 0;
    _Size1 __cur_idx = 0;

    while (__n > 0 && __shift_right_div > 1)
    {
        _Size1 __biased_step = (__n >> __shift_right_div);
        if constexpr (__bias_last)
            __cur_idx = __n - __biased_step - 1;
        else
            __cur_idx = __biased_step;
        __it = __first1 + __cur_idx;

        if (std::invoke(__comp, std::invoke(__proj1, __rng1[__it]), std::invoke(__proj2, __rng2[__rng2_idx])))
        {
            __first1 = __it + 1;
        }
        else
        {
            __last1 = __it;
        }
        __n = __last1 - __first1;
        // get closer and closer to binary search with more iterations
        __shift_right_div -= 3;
    }
    if (__n > 0)
    {
        // End up fully at binary search
        return __onedpl::__internal::__pstl_lower_bound_idx(__rng1, __first1, __last1, __rng2, __rng2_idx, __comp,
                                                               __proj1, __proj2);
    }
    return __first1;
}

template <bool __bias_last = true, typename _Rng1, typename _Size1, typename _Size2, typename _Rng2, typename _Compare,
          typename _Proj1, typename _Proj2>
_Size1
__biased_upper_bound_idx(_Rng1 __rng1, _Size1 __first1, _Size1 __last1, _Rng2 __rng2, _Size2 __rng2_idx,
                         _Compare __comp, _Proj1 __proj1, _Proj2 __proj2)
{
    __reorder_pred<_Compare> __reordered_comp{__comp};
    __not_pred<decltype(__reordered_comp)> __negation_reordered_comp{__reordered_comp};

    return __biased_lower_bound_idx<__bias_last>(__rng1, __first1, __last1, __rng2, __rng2_idx,
                                                 __negation_reordered_comp, __proj1, __proj2);
}

template <typename _IntType, typename _Acc>
struct _ReverseCounter
{
    using difference_type = std::make_signed_t<_IntType>;

    _IntType __my_cn;

    _ReverseCounter&
    operator++()
    {
        --__my_cn;
        return *this;
    }

    template <typename _DiffType>
    _ReverseCounter&
    operator+=(_DiffType __val)
    {
        __my_cn -= __val;
        return *this;
    }

    difference_type
    operator-(const _ReverseCounter& __a)
    {
        return __a.__my_cn - __my_cn;
    }

    operator _IntType() { return __my_cn; }

// TODO: Temporary hotfix. Investigate the necessity of _ReverseCounter
// Investigate potential user types convertible to integral
// This is the compile-time trick where we define the conversion operator to sycl::id
// conditionally. If we can call accessor::operator[] with the type that converts to the
// same integral type as _ReverseCounter (it means that we can call accessor::operator[]
// with the _ReverseCounter itself) then we don't need conversion operator to sycl::id.
// Otherwise, we define conversion operator to sycl::id.
#if _ONEDPL_BACKEND_SYCL
    struct __integral
    {
        operator _IntType();
    };

    template <typename _Tp>
    static auto
    __check_braces(int) -> decltype(::std::declval<_Tp>()[::std::declval<__integral>()], ::std::false_type{});

    template <typename _Tp>
    static auto
    __check_braces(...) -> ::std::true_type;

    class __private_class;

    operator ::std::conditional_t<decltype(__check_braces<_Acc>(0))::value, sycl::id<1>, __private_class>()
    {
        return sycl::id<1>(__my_cn);
    }
#endif
};

// Reverse searching for the first element strongly less than a passed value - left bound
template <typename _Rng1, typename _Size1, typename _Size2, typename _Rng2, typename _Compare, typename _Proj1,
          typename _Proj2>
_Size1
__pstl_left_bound_idx(_Rng1 __rng1, _Size1 __first1, _Size1 __last1, _Rng2 __rng2, _Size2 __rng2_idx, _Compare __comp,
                      _Proj1 __proj1, _Proj2 __proj2)
{
    _ReverseCounter<_Size1, _Rng1> __beg{__last1 - 1};
    _ReverseCounter<_Size1, _Rng1> __end{__first1 - 1};

    __not_pred<decltype(__comp)> __negation_comp{__comp};

    return __pstl_lower_bound_idx(__rng1, __beg, __end, __rng2, __rng2_idx, __negation_comp, __proj1, __proj2);
}

// Lower bound implementation based on Shar's algorithm for binary search.
template <typename _Acc, typename _Size, typename _Value, typename _Compare>
_Size
__shars_lower_bound(_Acc __acc, _Size __first, _Size __last, const _Value& __value, _Compare __comp)
{
    static_assert(::std::is_unsigned_v<_Size>, "__shars_lower_bound requires an unsigned size type");
    const _Size __n = __last - __first;
    if (__n == 0)
        return __first;
    _Size __cur_pow2 = __dpl_bit_floor(__n);
    const _Size __midpoint = __n / 2;
    // Check the middle element to determine if we should search the first or last
    // 2^(bit_floor(__n)) - 1 elements.
    const _Size __shifted_first = std::invoke(__comp, __acc[__midpoint], __value) ? __n + 1 - __cur_pow2 : __first;
    // Check descending powers of two. If __comp(__acc[__search_idx], __pow) holds for a __cur_pow2, then its
    // bit must be set in the result.
    _Size __search_offset{0};
    for (__cur_pow2 >>= 1; __cur_pow2 > 0; __cur_pow2 >>= 1)
    {
        const _Size __search_idx = __shifted_first + (__search_offset | __cur_pow2) - 1;
        if (std::invoke(__comp, __acc[__search_idx], __value))
            __search_offset |= __cur_pow2;
    }
    return __shifted_first + __search_offset;
}

template <typename _Acc, typename _Size, typename _Value, typename _Compare>
_Size
__shars_upper_bound(_Acc __acc, _Size __first, _Size __last, const _Value& __value, _Compare __comp)
{
    return __shars_lower_bound(__acc, __first, __last, __value,
                               __onedpl::__internal::__not_pred<__onedpl::__internal::__reorder_pred<_Compare>>{
                                   __onedpl::__internal::__reorder_pred<_Compare>{__comp}});
}

#if _ONEDPL_CPP20_CONCEPTS_PRESENT

template <typename _Iterator1, typename _Iterator2>
inline constexpr bool __is_equality_comparable_with_v = std::equality_comparable_with<_Iterator1, _Iterator2>;

#else

template <typename _Iterator1, typename _Iterator2, typename = void>
struct __has_equality_op : std::false_type
{
};

template <typename _Iterator1, typename _Iterator2>
struct __has_equality_op<_Iterator1, _Iterator2,
                         std::void_t<decltype(std::declval<_Iterator1>() == std::declval<_Iterator2>())>>
    : std::true_type
{
};

template <typename _Iterator1, typename _Iterator2>
struct __is_equality_comparable_with_impl : __has_equality_op<_Iterator1, _Iterator2>
{
};

template <typename _Iterator1, typename _Iterator2>
struct __is_equality_comparable_with_impl<std::reverse_iterator<_Iterator1>, std::reverse_iterator<_Iterator2>>
    : __is_equality_comparable_with_impl<_Iterator1, _Iterator2>
{
};

template <typename _Iterator1, typename _Iterator2>
struct __is_equality_comparable_with_impl<std::move_iterator<_Iterator1>, std::move_iterator<_Iterator2>>
    : __is_equality_comparable_with_impl<_Iterator1, _Iterator2>
{
};

template <typename _Iterator1, typename _Iterator2>
struct __is_equality_comparable_with
    : __is_equality_comparable_with_impl<std::decay_t<_Iterator1>, std::decay_t<_Iterator2>>
{
};

template <typename _Iterator1, typename _Iterator2>
inline constexpr bool __is_equality_comparable_with_v = __is_equality_comparable_with<_Iterator1, _Iterator2>::value;

#endif // _ONEDPL_CPP20_CONCEPTS_PRESENT

// Checks if two iterators are possibly equal, i.e. if they can be compared for equality.
template <typename _Iterator1, typename _Iterator2>
constexpr bool
__iterators_possibly_equal(_Iterator1 __it1, _Iterator2 __it2)
{
    if constexpr (__is_equality_comparable_with_v<_Iterator1, _Iterator2>)
    {
        return __it1 == __it2;
    }
    else if constexpr (__is_equality_comparable_with_v<_Iterator2, _Iterator1>)
    {
        return __it2 == __it1;
    }
    else
    {
        return false;
    }
}

// Conditionally sets type to _SpirvT if oneDPL is being compiled to a SPIR-V target with the SYCL backend and _NonSpirvT otherwise.
template <typename _SpirvT, typename _NonSpirvT>
struct __spirv_target_conditional :
#if _ONEDPL_DETECT_SPIRV_COMPILATION
    _SpirvT
#else
    _NonSpirvT
#endif
{
};

// Trait that has a true value if _ONEDPL_DETECT_SPIRV_COMPILATION is set and false otherwise. This may be used within kernels
// to determine SPIR-V targets.
inline constexpr bool __is_spirv_target_v = __spirv_target_conditional<::std::true_type, ::std::false_type>::value;

template <typename _Tp, typename = void>
struct __is_type_with_iterator_traits : std::false_type
{
};

template <typename _Tp>
struct __is_type_with_iterator_traits<
    _Tp, std::void_t<typename std::iterator_traits<std::remove_reference_t<_Tp>>::difference_type>> : std::true_type
{
};

template <typename _Tp>
static constexpr bool __is_type_with_iterator_traits_v = __is_type_with_iterator_traits<_Tp>::value;

// Storage helper since _Tp may not have a default constructor.
template <typename _Tp>
union __lazy_ctor_storage
{
    using __value_type = _Tp;
    _Tp __v;
    __lazy_ctor_storage() {}

    // Empty destructor, we must explicitly manage destruction of data constructed.
    // A defaulted destructor of a union would not automatically call destructors of the variant __v, but also does not
    // support non-trivial destructors for _Tp. This allows us to support non-trivial destructors for _Tp.
    ~__lazy_ctor_storage() {}

    template <typename _Up>
    void
    __setup(_Up&& init)
    {
        new (&__v) _Tp(std::forward<_Up>(init));
    }
    void
    __destroy()
    {
        __v.~_Tp();
    }
};

// Scoped destroyer for __lazy_ctor_storage. It can be used to destroy the a __lazy_ctor_storage when it goes out of
// scope.
// Note: Should only be used *after* the storage has been initialized with __setup or some other method to ensure that
//       data is not destroyed before it is initialized. This is relevant for exception handling which may change the
//       control flow unexpectedly.
template <typename _DataType>
struct __scoped_destroyer
{
    __onedpl::__internal::__lazy_ctor_storage<_DataType>& ___lazy_ctor_storage_ref;
    ~__scoped_destroyer()
    {
        // Explicitly call destructor of __lazy_ctor_storage
        ___lazy_ctor_storage_ref.__destroy();
    }
};

// Optional-like wrapper around __lazy_ctor_storage which manages the construction state of the storage and provides
// automatic destruction of the contained value when the wrapper goes out of scope.
template <typename _Tp>
struct __opt_lazy_ctor_storage
{
  public:
    __opt_lazy_ctor_storage() = default;
    // Delete copy and move operations to prevent accidental copying or moving, which would
    // duplicate the __constructed flag and may lead to double destruction because copying of the underlying union
    // is a bitwise copy and does not call copy constructors of the members.
    __opt_lazy_ctor_storage(const __opt_lazy_ctor_storage&) = delete;
    __opt_lazy_ctor_storage&
    operator=(const __opt_lazy_ctor_storage&) = delete;
    __opt_lazy_ctor_storage(__opt_lazy_ctor_storage&&) = delete;
    __opt_lazy_ctor_storage&
    operator=(__opt_lazy_ctor_storage&&) = delete;

    ~__opt_lazy_ctor_storage()
    {
        if (__constructed)
        {
            __constructed = false;
            __storage.__destroy();
        }
    }

    bool
    __has_value() const
    {
        return __constructed;
    }

    // assigns to the storage, constructing if not yet constructed
    template <typename _TArg>
    void
    __assign(_TArg&& __new_value)
    {
        if (__constructed)
            __storage.__v = std::forward<_TArg>(__new_value);
        else
            __setup(std::forward<_TArg>(__new_value));
    }

    // explicitly construct without checks
    template <typename _TArg>
    void
    __setup(_TArg&& __arg)
    {
        __storage.__setup(std::forward<_TArg>(__arg));
        __constructed = true;
    }

    const _Tp&
    __get_cref() const
    {
        return __storage.__v;
    }

  private:
    __onedpl::__internal::__lazy_ctor_storage<_Tp> __storage;
    bool __constructed = false;
};

struct __ignore_call_op
{
    template <typename... _Params>
    void
    operator()(_Params&&...) const
    {
    }
};

// To implement __min_nested_type_size, a general utility with an internal tuple
// specialization, we need to forward declare our internal tuple first as tuple_impl.h
// already includes this header.
template <typename... _Tp>
struct tuple;

// Returns the smallest type within a set of potentially nested template types. This function
// recursively explores std::tuple and __onedpl::__internal::tuple for the smallest type.
// For all other types, its size is used directly.
// E.g. If we consider the type: T = tuple<float, tuple<short, long>, int, double>,
// then __min_nested_type_size<T>::value returns sizeof(short).
template <typename _Tp>
struct __min_nested_type_size
{
    constexpr static std::size_t value = sizeof(_Tp);
};

template <typename... _Ts>
struct __min_nested_type_size<std::tuple<_Ts...>>
{
    constexpr static std::size_t value = std::min({__min_nested_type_size<_Ts>::value...});
};

template <typename... _Ts>
struct __min_nested_type_size<__onedpl::__internal::tuple<_Ts...>>
{
    constexpr static std::size_t value = std::min({__min_nested_type_size<_Ts>::value...});
};

struct __swap_fn
{
    template <typename _Type1, typename _Type2>
    void
    operator()(_Type1&& __x, _Type2&& __y) const
    {
        using ::std::swap;
        swap(__x, __y);
    }
};

template <typename _Tp>
auto
__get_last_arg(_Tp __t)
{
    return __t;
}

template <typename _Tp, typename... _Rest>
auto
__get_last_arg(_Tp, _Rest... __args)
{
    return __get_last_arg(__args...);
}

#if _ONEDPL_CPP20_RANGES_PRESENT
template <typename _Tp, typename _Proj>
struct __ranges_equal_value
{
    _Tp __value;
    _Proj __proj;

    template <typename _TValue>
    bool
    operator()(_TValue&& __val) const
    {
        return std::ranges::equal_to{}(std::invoke(__proj, std::forward<_TValue>(__val)), __value);
    }
};
#endif

template <typename _ValueType, typename _FlagType, typename _BinaryOp>
struct __segmented_scan_fun
{
    template <typename _T1, typename _T2>
    _T1
    operator()(const _T1& __x, const _T2& __y) const
    {
        using std::get;
        using __x_t = std::tuple_element_t<0, _T1>;
        auto __new_x = get<1>(__y) ? __x_t(get<0>(__y)) : __x_t(__binary_op(get<0>(__x), get<0>(__y)));
        auto __new_y = get<1>(__x) | get<1>(__y);
        return _T1(__new_x, __new_y);
    }

    _BinaryOp __binary_op;
};

template <typename _Tp, typename _Predicate>
struct __replace_if_fun
{
    using __result_of = _Tp;

    template <typename _T1, typename _T2>
    _Tp
    operator()(_T1&& __a, _T2&& __s) const
    {
        return __pred(std::forward<_T2>(__s)) ? __new_value : __a;
    }

    _Predicate __pred;
    const _Tp __new_value;
};

template <typename _OutValueType, typename _OutRefType, typename _InRefType>
inline constexpr bool __trivial_uninitialized_copy =
    // Required operation is trivial
    // If the required operation is trivial, we can skip it.
    std::is_trivially_constructible_v<_OutValueType, _InRefType> &&
    // Actual operations are trivial
    // If the element type is trivially default constructible,
    // we can assume that its "life" has begun even in the uninitialized memory, and we can assign to it
    std::is_trivially_default_constructible_v<_OutValueType> &&
    std::is_trivially_assignable_v<_OutRefType, _InRefType>;

template <typename _OutValueType, typename _OutRefType, typename _InRefType>
inline constexpr bool __trivial_uninitialized_move =
    std::is_trivially_constructible_v<_OutValueType, std::remove_reference_t<_InRefType>&&> && // required operation
    std::is_trivially_default_constructible_v<_OutValueType> &&                                // actual operations
    std::is_trivially_assignable_v<_OutRefType, _InRefType>;

template <typename _ValueType, typename _Tp>
inline constexpr bool __trivial_uninitialized_fill =
    std::is_trivially_constructible_v<_ValueType, _Tp> &&     // required operation
    std::is_trivially_default_constructible_v<_ValueType> && // actual operations
    // the value is expected to be converted to the element type by the caller in the actual operation
    std::is_trivially_copy_assignable_v<_ValueType>;

template <typename _ValueType>
inline constexpr bool __trivial_uninitialized_value_construct =
    std::is_trivially_default_constructible_v<_ValueType> && // required operation
    std::is_trivially_copy_assignable_v<_ValueType>;         // actual operation

// Trick to get behavior similar to static_assert(false) pre-C++23.
template <typename...>
inline constexpr bool __always_false_v = false;

} // namespace __internal
} // namespace std::__onedpl

#endif // _ONEDPL_UTILS_H
