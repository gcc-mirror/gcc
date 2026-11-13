// -*- C++ -*-
//===-- iterator_impl.h ---------------------------------------------------===//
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

#ifndef _ONEDPL_ITERATOR_IMPL_H
#define _ONEDPL_ITERATOR_IMPL_H

#include <iterator>
#include <tuple>
#include <cassert>
#include <type_traits>

#include "onedpl_config.h"
#include "utils.h"
#include "tuple_impl.h"

namespace std::__onedpl
{
namespace __internal
{
template <size_t _Np>
struct __tuple_util
{
    template <typename _TupleType, typename _DifferenceType>
    static void
    __increment(_TupleType& __it, _DifferenceType __forward)
    {
        ::std::get<_Np - 1>(__it) = ::std::get<_Np - 1>(__it) + __forward;
        __tuple_util<_Np - 1>::__increment(__it, __forward);
    }
    template <typename _TupleType>
    static void
    __pre_increment(_TupleType& __it)
    {
        ++::std::get<_Np - 1>(__it);
        __tuple_util<_Np - 1>::__pre_increment(__it);
    }
};

template <>
struct __tuple_util<0>
{
    template <typename _TupleType, typename _DifferenceType>
    static void
    __increment(_TupleType&, _DifferenceType)
    {
    }
    template <typename _TupleType>
    static void
    __pre_increment(_TupleType&)
    {
    }
};

template <typename _TupleReturnType>
struct __make_references
{
    template <typename _TupleType, ::std::size_t... _Ip>
    _TupleReturnType
    operator()(const _TupleType& __t, ::std::index_sequence<_Ip...>)
    {
        return _TupleReturnType(*::std::get<_Ip>(__t)...);
    }
};

template <typename _Iter, typename = void>
struct __is_legacy_passed_directly : std::false_type
{
};

template <typename _Iter>
struct __is_legacy_passed_directly<_Iter, std::enable_if_t<_Iter::is_passed_directly::value>> : std::true_type
{
};

template <typename _Tp>
struct __is_reversed_indirectly_device_accessible_it;

template <typename _Tp>
constexpr auto __is_onedpl_indirectly_device_accessible_chk(_Tp)
    -> std::disjunction<
#if _ONEDPL_BACKEND_SYCL
        __onedpl::__internal::__is_known_usm_vector_iter<std::decay_t<_Tp>>,             // USM vector iterator
#endif // _ONEDPL_BACKEND_SYCL
        std::is_pointer<std::decay_t<_Tp>>,                                                 // USM pointer
        __onedpl::__internal::__is_legacy_passed_directly<std::decay_t<_Tp>>,            // legacy passed directly iter
        __onedpl::__internal::__is_reversed_indirectly_device_accessible_it<std::decay_t<_Tp>>>; // reverse iterator

struct __is_onedpl_indirectly_device_accessible_fn
{
    template <typename _Tp>
    constexpr auto
    operator()(_Tp __t) const -> decltype(__is_onedpl_indirectly_device_accessible_chk(__t));
};

inline constexpr __is_onedpl_indirectly_device_accessible_fn __is_onedpl_indirectly_device_accessible;

//_Zip_iterator version for forward iterator
//== and != comparison is performed only on the first element of the tuple
//
//_Zip_forward_iterator is implemented as an internal class and should remain so. Users should never encounter
//this class or be returned a type of its value_type, reference, etc as the tuple-like type used internally
//is variable dependent on the C++ standard library version and could cause an inconsistent ABI due to resulting
//layout changes of this class.
template <typename... _Types>
class _Zip_forward_iterator
{
    template <typename... _Ts>
    using __tuple_t =
#if _ONEDPL_CAN_USE_STD_TUPLE_PROXY_ITERATOR
        ::std::tuple<_Ts...>;
#else
        __onedpl::__internal::tuple<_Ts...>;
#endif

    static const ::std::size_t __num_types = sizeof...(_Types);
    using __it_types = __tuple_t<_Types...>;

  public:
    using difference_type = std::make_signed_t<std::size_t>;
    using value_type = __tuple_t<typename std::iterator_traits<_Types>::value_type...>;
    using reference = __tuple_t<typename std::iterator_traits<_Types>::reference...>;
    using pointer = __tuple_t<typename std::iterator_traits<_Types>::pointer...>;
    using iterator_category = std::forward_iterator_tag;

    _Zip_forward_iterator() : __my_it_() {}
    explicit _Zip_forward_iterator(_Types... __args) : __my_it_(__tuple_t<_Types...>{__args...}) {}

    // On windows, this requires clause is necessary so that concepts in MSVC STL do not detect the iterator as
    // dereferenceable when a source iterator is a sycl_iterator, which is a supported type.
    reference
    operator*() const _ONEDPL_CPP20_REQUIRES(std::indirectly_readable<_Types> &&...)
    {
        return __make_references<reference>()(__my_it_, ::std::make_index_sequence<__num_types>());
    }

    _Zip_forward_iterator&
    operator++()
    {
        __tuple_util<__num_types>::__pre_increment(__my_it_);
        return *this;
    }
    _Zip_forward_iterator
    operator++(int)
    {
        _Zip_forward_iterator __it(*this);
        ++(*this);
        return __it;
    }

    bool
    operator==(const _Zip_forward_iterator& __it) const
    {
        return ::std::get<0>(__my_it_) == ::std::get<0>(__it.__my_it_);
    }
    bool
    operator!=(const _Zip_forward_iterator& __it) const
    {
        return !(*this == __it);
    }

    __it_types
    base() const
    {
        return __my_it_;
    }

  private:
    __it_types __my_it_;
};

} // namespace __internal
} // namespace std::__onedpl

namespace std::__onedpl
{

template <typename _Tp>
struct __is_indirectly_device_accessible
    : decltype(__onedpl::__internal::__is_onedpl_indirectly_device_accessible(std::declval<_Tp>()))
{
    static_assert(std::is_same_v<decltype(decltype(__onedpl::__internal::__is_onedpl_indirectly_device_accessible(
                                     std::declval<_Tp>()))::value),
                                 const bool>,
                  "Return type of __is_onedpl_indirectly_device_accessible does not have the characteristics of a "
                  "bool_constant");
};

template <typename _Tp>
inline constexpr bool __is_indirectly_device_accessible_v = __is_indirectly_device_accessible<_Tp>::value;

template <typename _Ip>
class _Counting_iterator
{
    static_assert(::std::is_integral_v<_Ip>, "Cannot instantiate _Counting_iterator with a non-integer type");

  public:
    using difference_type = std::make_signed_t<_Ip>;
    using value_type = _Ip;
    using pointer = const _Ip*;
    // There is no storage behind the iterator, so we return a value instead of reference.
    using reference = _Ip;
    using iterator_category = std::random_access_iterator_tag;

    _Counting_iterator() : __my_counter_() {}
    explicit _Counting_iterator(_Ip __init) : __my_counter_(__init) {}

    reference operator*() const { return __my_counter_; }
    reference operator[](difference_type __i) const { return *(*this + __i); }

    difference_type
    operator-(const _Counting_iterator& __it) const
    {
        return __my_counter_ - __it.__my_counter_;
    }

    _Counting_iterator&
    operator+=(difference_type __forward)
    {
        __my_counter_ += __forward;
        return *this;
    }
    _Counting_iterator&
    operator-=(difference_type __backward)
    {
        return *this += -__backward;
    }
    _Counting_iterator&
    operator++()
    {
        return *this += 1;
    }
    _Counting_iterator&
    operator--()
    {
        return *this -= 1;
    }

    _Counting_iterator
    operator++(int)
    {
        _Counting_iterator __it(*this);
        ++(*this);
        return __it;
    }
    _Counting_iterator
    operator--(int)
    {
        _Counting_iterator __it(*this);
        --(*this);
        return __it;
    }

    _Counting_iterator
    operator-(difference_type __backward) const
    {
        return _Counting_iterator(__my_counter_ - __backward);
    }
    _Counting_iterator
    operator+(difference_type __forward) const
    {
        return _Counting_iterator(__my_counter_ + __forward);
    }
    friend _Counting_iterator
    operator+(difference_type __forward, const _Counting_iterator __it)
    {
        return __it + __forward;
    }

    bool
    operator==(const _Counting_iterator& __it) const
    {
        return *this - __it == 0;
    }
    bool
    operator!=(const _Counting_iterator& __it) const
    {
        return !(*this == __it);
    }
    bool
    operator<(const _Counting_iterator& __it) const
    {
        return *this - __it < 0;
    }
    bool
    operator>(const _Counting_iterator& __it) const
    {
        return __it < *this;
    }
    bool
    operator<=(const _Counting_iterator& __it) const
    {
        return !(*this > __it);
    }
    bool
    operator>=(const _Counting_iterator& __it) const
    {
        return !(*this < __it);
    }

    friend std::true_type
    __is_onedpl_indirectly_device_accessible(_Counting_iterator)
    {
        return {}; //minimal body provided to avoid warnings of non-template-friend in g++
    }

  private:
    _Ip __my_counter_;
};

template <typename... _Types>
class _Zip_iterator
{
    static_assert(sizeof...(_Types) > 0, "Cannot instantiate _Zip_iterator with empty template parameter pack");
    static const ::std::size_t __num_types = sizeof...(_Types);
    using __it_types = __onedpl::__internal::tuple<_Types...>;

  public:
    using difference_type = std::make_signed_t<std::size_t>;
    using value_type = __onedpl::__internal::tuple<typename std::iterator_traits<_Types>::value_type...>;
    using reference = __onedpl::__internal::tuple<typename std::iterator_traits<_Types>::reference...>;
    using pointer = std::tuple<typename std::iterator_traits<_Types>::pointer...>;
    using iterator_category = std::random_access_iterator_tag;
    using __is_zip = ::std::true_type;

    _Zip_iterator() : __my_it_() {}
    explicit _Zip_iterator(_Types... __args) : __my_it_(::std::make_tuple(__args...)) {}
    explicit _Zip_iterator(std::tuple<_Types...> __arg) : __my_it_(__arg) {}

    // On windows, this requires clause is necessary so that concepts in MSVC STL do not detect the iterator as
    // dereferenceable when a source iterator is a sycl_iterator, which is a supported type.
    reference
    operator*() const _ONEDPL_CPP20_REQUIRES(std::indirectly_readable<_Types> &&...)
    {
        return __onedpl::__internal::__make_references<reference>()(__my_it_,
                                                                       ::std::make_index_sequence<__num_types>());
    }

    reference operator[](difference_type __i) const { return *(*this + __i); }

    difference_type
    operator-(const _Zip_iterator& __it) const
    {
        return ::std::get<0>(__my_it_) - ::std::get<0>(__it.__my_it_);
    }

    _Zip_iterator&
    operator+=(difference_type __forward)
    {
        __onedpl::__internal::__tuple_util<__num_types>::__increment(__my_it_, __forward);
        return *this;
    }
    _Zip_iterator&
    operator-=(difference_type __backward)
    {
        return *this += -__backward;
    }
    _Zip_iterator&
    operator++()
    {
        return *this += 1;
    }
    _Zip_iterator&
    operator--()
    {
        return *this -= 1;
    }

    _Zip_iterator
    operator++(int)
    {
        _Zip_iterator __it(*this);
        ++(*this);
        return __it;
    }
    _Zip_iterator
    operator--(int)
    {
        _Zip_iterator __it(*this);
        --(*this);
        return __it;
    }

    _Zip_iterator
    operator-(difference_type __backward) const
    {
        _Zip_iterator __it(*this);
        return __it -= __backward;
    }
    _Zip_iterator
    operator+(difference_type __forward) const
    {
        _Zip_iterator __it(*this);
        return __it += __forward;
    }
    friend _Zip_iterator
    operator+(difference_type __forward, const _Zip_iterator& __it)
    {
        return __it + __forward;
    }

    bool
    operator==(const _Zip_iterator& __it) const
    {
        return *this - __it == 0;
    }
    __it_types
    base() const
    {
        return __my_it_;
    }

    bool
    operator!=(const _Zip_iterator& __it) const
    {
        return !(*this == __it);
    }
    bool
    operator<(const _Zip_iterator& __it) const
    {
        return *this - __it < 0;
    }
    bool
    operator>(const _Zip_iterator& __it) const
    {
        return __it < *this;
    }
    bool
    operator<=(const _Zip_iterator& __it) const
    {
        return !(*this > __it);
    }
    bool
    operator>=(const _Zip_iterator& __it) const
    {
        return !(*this < __it);
    }

    friend auto
    __is_onedpl_indirectly_device_accessible(_Zip_iterator)
        -> std::conjunction<__onedpl::__is_indirectly_device_accessible<_Types>...>
    {
        return {}; //minimal body provided to avoid warnings of non-template-friend in g++
    }

  private:
    __it_types __my_it_;
};

template <typename... _Tp>
_Zip_iterator<_Tp...>
__make_zip_iterator(_Tp... __args)
{
    return _Zip_iterator<_Tp...>(__args...);
}

template <typename... _Tp>
_Zip_iterator<_Tp...>
__make_zip_iterator(std::tuple<_Tp...> __arg)
{
    return _Zip_iterator<_Tp...>(__arg);
}

template <typename _Iter, typename _UnaryFunc>
class _Transform_iterator
{
  private:
    _Iter __my_it_;
    _UnaryFunc __my_unary_func_;

    static_assert(std::is_invocable_v<const std::decay_t<_UnaryFunc>, typename std::iterator_traits<_Iter>::reference>,
                  "_UnaryFunc does not have a const-qualified call operator which accepts the reference type of the "
                  "base iterator as argument.");

  public:
    using difference_type = typename std::iterator_traits<_Iter>::difference_type;
    using reference = decltype(__my_unary_func_(std::declval<typename std::iterator_traits<_Iter>::reference>()));
    using value_type = std::remove_reference_t<reference>;
    using pointer = typename std::iterator_traits<_Iter>::pointer;
    using iterator_category = typename std::iterator_traits<_Iter>::iterator_category;

    //default constructor will only be present if both the unary functor and iterator are default constructible
    _Transform_iterator() = default;

    //only enable this constructor if the unary functor is default constructible
    template <typename _UnaryFuncLocal = _UnaryFunc,
              std::enable_if_t<std::is_default_constructible_v<_UnaryFuncLocal>, int> = 0>
    _Transform_iterator(_Iter __it) : __my_it_(std::move(__it))
    {
    }

    _Transform_iterator(_Iter __it, _UnaryFunc __unary_func)
        : __my_it_(std::move(__it)), __my_unary_func_(std::move(__unary_func))
    {
    }

    _Transform_iterator(const _Transform_iterator&) = default;
    _Transform_iterator&
    operator=(const _Transform_iterator& __input)
    {
        __my_it_ = __input.__my_it_;

        // If copy assignment is available, copy the functor, otherwise skip it.
        // For non-copy assignable functors, this copy assignment operator departs from the sycl 2020 specification
        // requirement of device copyable types for copy assignment to be the same as a bitwise copy of the object.
        // TODO: Explore (ABI breaking) change to use std::optional or similar and using copy constructor to implement
        //       copy assignment to better comply with SYCL 2020 specification.
        if constexpr (std::is_copy_assignable_v<_UnaryFunc>)
        {
            __my_unary_func_ = __input.__my_unary_func_;
        }
        return *this;
    }

    // On windows, this requires clause is necessary so that concepts in MSVC STL do not detect the iterator as
    // dereferenceable when the source iterator is a sycl_iterator, which is a supported type.
    reference
    operator*() const _ONEDPL_CPP20_REQUIRES(std::indirectly_readable<_Iter>)
    {
        return __my_unary_func_(*__my_it_);
    }
    reference operator[](difference_type __i) const { return *(*this + __i); }
    _Transform_iterator&
    operator++()
    {
        ++__my_it_;
        return *this;
    }
    _Transform_iterator&
    operator--()
    {
        --__my_it_;
        return *this;
    }
    _Transform_iterator
    operator++(int)
    {
        _Transform_iterator __it(*this);
        ++(*this);
        return __it;
    }
    _Transform_iterator
    operator--(int)
    {
        _Transform_iterator __it(*this);
        --(*this);
        return __it;
    }
    _Transform_iterator
    operator+(difference_type __forward) const
    {
        return {__my_it_ + __forward, __my_unary_func_};
    }
    _Transform_iterator
    operator-(difference_type __backward) const
    {
        return {__my_it_ - __backward, __my_unary_func_};
    }
    _Transform_iterator&
    operator+=(difference_type __forward)
    {
        __my_it_ += __forward;
        return *this;
    }
    _Transform_iterator&
    operator-=(difference_type __backward)
    {
        __my_it_ -= __backward;
        return *this;
    }
    friend _Transform_iterator
    operator+(difference_type __forward, const _Transform_iterator& __it)
    {
        return __it + __forward;
    }
    difference_type
    operator-(const _Transform_iterator& __it) const
    {
        return __my_it_ - __it.__my_it_;
    }
    bool
    operator==(const _Transform_iterator& __it) const
    {
        return __my_it_ == __it.__my_it_;
    }
    bool
    operator!=(const _Transform_iterator& __it) const
    {
        return !(*this == __it);
    }
    bool
    operator<(const _Transform_iterator& __it) const
    {
        return *this - __it < 0;
    }
    bool
    operator>(const _Transform_iterator& __it) const
    {
        return __it < *this;
    }
    bool
    operator<=(const _Transform_iterator& __it) const
    {
        return !(*this > __it);
    }
    bool
    operator>=(const _Transform_iterator& __it) const
    {
        return !(*this < __it);
    }

    _Iter
    base() const
    {
        return __my_it_;
    }
    _UnaryFunc
    __functor() const
    {
        return __my_unary_func_;
    }
    friend auto
    __is_onedpl_indirectly_device_accessible(_Transform_iterator) -> __onedpl::__is_indirectly_device_accessible<_Iter>
    {
        return {}; //minimal body provided to avoid warnings of non-template-friend in g++
    }
};

template <typename _Iter, typename _UnaryFunc>
_Transform_iterator<_Iter, _UnaryFunc>
__make_transform_iterator(_Iter __it, _UnaryFunc __unary_func)
{
    return _Transform_iterator<_Iter, _UnaryFunc>(__it, __unary_func);
}

namespace __internal
{

//functor concept
struct __functor_concept
{
    template <typename _Tp>
    static auto
    test(int) -> decltype(::std::declval<_Tp>()(0), ::std::true_type{});

    template <typename _Tp>
    static auto
    test(...) -> ::std::false_type;
};

template <typename _Tp>
inline constexpr bool __is_functor = decltype(__functor_concept::test<_Tp>(0))::value;

} // namespace __internal

template <typename _SourceIterator, typename _Permutation>
class _Permutation_iterator
{
  public:
    using _IndexMap = std::conditional_t<
        !__internal::__is_functor<_Permutation>, _Permutation,
        _Transform_iterator<_Counting_iterator<typename ::std::iterator_traits<_SourceIterator>::difference_type>,
                           _Permutation>>;
    using difference_type = typename std::iterator_traits<_SourceIterator>::difference_type;
    using value_type = typename std::iterator_traits<_SourceIterator>::value_type;
    using pointer = typename std::iterator_traits<_SourceIterator>::pointer;
    using reference = typename std::iterator_traits<_SourceIterator>::reference;
    using __base_type = _SourceIterator;
    using iterator_category = std::random_access_iterator_tag;
    using is_permutation = std::true_type;

    _Permutation_iterator() = default;

    template <typename _Tp = _Permutation, ::std::enable_if_t<!__internal::__is_functor<_Tp>, int> = 0>
    _Permutation_iterator(_SourceIterator __input1, _Permutation __input2) : _M_source_it(__input1), _M_index(__input2)
    {
    }

    template <typename _Tp = _Permutation, ::std::enable_if_t<__internal::__is_functor<_Tp>, int> = 0>
    _Permutation_iterator(_SourceIterator __input1, _Permutation __f, difference_type __idx = 0)
        : _M_source_it(__input1), _M_index(_Counting_iterator<difference_type>(__idx), __f)
    {
    }

  private:
    template <typename _Tp = _Permutation, ::std::enable_if_t<__internal::__is_functor<_Tp>, int> = 0>
    _Permutation_iterator(_SourceIterator __input1, _IndexMap __input2) : _M_source_it(__input1), _M_index(__input2)
    {
    }

  public:
    _SourceIterator
    base() const
    {
        return _M_source_it;
    }

    auto
    map() const
    {
        if constexpr (__internal::__is_functor<_Permutation>)
            return _M_index.__functor();
        else
            return _M_index;
    }

    // On windows, this requires clause is necessary so that concepts in MSVC STL do not detect the iterator as
    // dereferenceable when the source or map iterator is a sycl_iterator, which is a supported type for both.
    reference
    operator*() const
        _ONEDPL_CPP20_REQUIRES(std::indirectly_readable<_SourceIterator> && std::indirectly_readable<_IndexMap>)
    {
        return _M_source_it[*_M_index];
    }

    reference operator[](difference_type __i) const { return *(*this + __i); }

    _Permutation_iterator&
    operator++()
    {
        ++_M_index;
        return *this;
    }

    _Permutation_iterator
    operator++(int)
    {
        _Permutation_iterator __it(*this);
        ++(*this);
        return __it;
    }

    _Permutation_iterator&
    operator--()
    {
        --_M_index;
        return *this;
    }

    _Permutation_iterator
    operator--(int)
    {
        _Permutation_iterator __it(*this);
        --(*this);
        return __it;
    }

    _Permutation_iterator
    operator+(difference_type __forward) const
    {
        return _Permutation_iterator(_M_source_it, _M_index + __forward);
    }

    _Permutation_iterator
    operator-(difference_type __backward) const
    {
        return _Permutation_iterator(_M_source_it, _M_index - __backward);
    }

    _Permutation_iterator&
    operator+=(difference_type __forward)
    {
        _M_index += __forward;
        return *this;
    }

    _Permutation_iterator&
    operator-=(difference_type __forward)
    {
        _M_index -= __forward;
        return *this;
    }

    difference_type
    operator-(const _Permutation_iterator& __it) const
    {
        return _M_index - __it._M_index;
    }

    friend _Permutation_iterator
    operator+(difference_type __forward, const _Permutation_iterator& __it)
    {
        return _Permutation_iterator(__it._M_source_it, __it._M_index + __forward);
    }

    bool
    operator==(const _Permutation_iterator& __it) const
    {
        return *this - __it == 0;
    }
    bool
    operator!=(const _Permutation_iterator& __it) const
    {
        return !(*this == __it);
    }
    bool
    operator<(const _Permutation_iterator& __it) const
    {
        return *this - __it < 0;
    }
    bool
    operator>(const _Permutation_iterator& __it) const
    {
        return __it < *this;
    }
    bool
    operator<=(const _Permutation_iterator& __it) const
    {
        return !(*this > __it);
    }
    bool
    operator>=(const _Permutation_iterator& __it) const
    {
        return !(*this < __it);
    }

    friend auto
    __is_onedpl_indirectly_device_accessible(_Permutation_iterator)
        -> std::conjunction<__onedpl::__is_indirectly_device_accessible<_SourceIterator>,
                            __onedpl::__is_indirectly_device_accessible<_Permutation_iterator::_IndexMap>>
    {
        return {}; //minimal body provided to avoid warnings of non-template-friend in g++
    }

  private:
    _SourceIterator _M_source_it;
    _IndexMap _M_index;
};

template <typename _SourceIterator, typename _IndexMap, typename... _StartIndex>
_Permutation_iterator<_SourceIterator, _IndexMap>
__make_permutation_iterator(_SourceIterator __source, _IndexMap map, _StartIndex... __idx)
{
    return _Permutation_iterator<_SourceIterator, _IndexMap>(__source, map, __idx...);
}

namespace __internal
{
// Copyable implementation of ignore to allow creation of temporary buffers using the type.
struct _Ignore_copyable
{
    constexpr _Ignore_copyable() = default;

    template <typename _Tp>
    constexpr _Ignore_copyable(_Tp&&)
    {
    }

    template <typename _Tp>
    constexpr _Ignore_copyable&
    operator=(_Tp&&)
    {
        return *this;
    }

    template <typename _Tp>
    constexpr const _Ignore_copyable&
    operator=(_Tp&&) const
    {
        return *this;
    }

    constexpr bool
    operator==(const _Ignore_copyable&) const
    {
        return true;
    }

    constexpr bool
    operator!=(const _Ignore_copyable& __other) const
    {
        return !(*this == __other);
    }
};

inline constexpr _Ignore_copyable ignore{};
} // namespace __internal

class _Discard_iterator
{
  public:
    using difference_type = std::ptrdiff_t;
    using value_type = __internal::_Ignore_copyable;
    using pointer = void*;
    using reference = value_type;
    using iterator_category = std::random_access_iterator_tag;
    using __is_discard = ::std::true_type;

    _Discard_iterator() : __my_position_() {}
    explicit _Discard_iterator(difference_type __init) : __my_position_(__init) {}

    reference operator*() const { return __internal::ignore; }
    reference operator[](difference_type) const { return __internal::ignore; }

    // GCC Bug 66297: constexpr non-static member functions of non-literal types
#if __GNUC__ && _ONEDPL_GCC_VERSION < 70200 && !(__INTEL_COMPILER || __clang__)
#    define _ONEDPL_CONSTEXPR_FIX
#else
#    define _ONEDPL_CONSTEXPR_FIX constexpr
#endif

    _ONEDPL_CONSTEXPR_FIX difference_type
    operator-(const _Discard_iterator& __it) const
    {
        return __my_position_ - __it.__my_position_;
    }

    _ONEDPL_CONSTEXPR_FIX bool
    operator==(const _Discard_iterator& __it) const
    {
        return __my_position_ == __it.__my_position_;
    }
    _ONEDPL_CONSTEXPR_FIX bool
    operator!=(const _Discard_iterator& __it) const
    {
        return !(*this == __it);
    }
#undef _ONEDPL_CONSTEXPR_FIX

    bool
    operator<(const _Discard_iterator& __it) const
    {
        return *this - __it < 0;
    }
    bool
    operator>(const _Discard_iterator& __it) const
    {
        return __it < *this;
    }

    _Discard_iterator&
    operator++()
    {
        return *this += 1;
    }
    _Discard_iterator&
    operator--()
    {
        return *this -= 1;
    }
    _Discard_iterator
    operator++(int)
    {
        _Discard_iterator __it(*this);
        ++(*this);
        return __it;
    }
    _Discard_iterator
    operator--(int)
    {
        _Discard_iterator __it(*this);
        --(*this);
        return __it;
    }
    _Discard_iterator&
    operator+=(difference_type __forward)
    {
        __my_position_ += __forward;
        return *this;
    }
    _Discard_iterator&
    operator-=(difference_type __backward)
    {
        *this += -__backward;
        return *this;
    }

    _Discard_iterator
    operator+(difference_type __forward) const
    {
        return _Discard_iterator(__my_position_ + __forward);
    }
    _Discard_iterator
    operator-(difference_type __backward) const
    {
        return _Discard_iterator(__my_position_ - __backward);
    }
    friend _Discard_iterator
    operator+(difference_type __forward, const _Discard_iterator& __it)
    {
        return __it + __forward;
    }
    bool
    operator<=(const _Discard_iterator& __it) const
    {
        return !(*this > __it);
    }
    bool
    operator>=(const _Discard_iterator& __it) const
    {
        return !(*this < __it);
    }

    friend std::true_type
    __is_onedpl_indirectly_device_accessible(_Discard_iterator)
    {
        return {}; //minimal body provided to avoid warnings of non-template-friend in g++
    }

  private:
    difference_type __my_position_;
};

} // namespace std::__onedpl

namespace std::__onedpl
{
namespace __internal
{
template <typename _Tp>
struct __is_reversed_indirectly_device_accessible_it : std::false_type
{
};

template <typename _BaseIter>
struct __is_reversed_indirectly_device_accessible_it<std::reverse_iterator<_BaseIter>>
    : __onedpl::__is_indirectly_device_accessible<_BaseIter>
{
};

struct __make_zipiterator_functor
{
    template <typename... _Args>
    auto
    operator()(_Args&&... __args) const -> decltype(__onedpl::__make_zip_iterator(::std::forward<_Args>(__args)...))
    {
        return __onedpl::__make_zip_iterator(::std::forward<_Args>(__args)...);
    }
};

// The functions are required because
// after applying a functor to each element of a tuple
// we may need to get a zip iterator

template <typename _Fn, template <typename...> class _TBig, typename... _Tp, typename... _RestTuples>
auto
__map_zip(_Fn __f, _TBig<_Tp...> __in, _RestTuples... __rest)
    -> decltype(__map_tuple_impl(__make_zipiterator_functor{}, ::std::make_index_sequence<sizeof...(_Tp)>(), __in, __rest...))
{
    return __map_tuple_impl(__make_zipiterator_functor{}, __f, ::std::make_index_sequence<sizeof...(_Tp)>(), __in, __rest...);
}

} // namespace __internal
} // namespace std::__onedpl

#endif // _ONEDPL_ITERATOR_IMPL_H
