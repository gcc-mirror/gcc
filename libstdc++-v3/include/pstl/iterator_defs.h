// -*- C++ -*-
//===-- iterator_defs.h ---------------------------------------------------===//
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

#ifndef _ONEDPL_ITERATOR_DEFS_H
#define _ONEDPL_ITERATOR_DEFS_H

#include <bits/stl_iterator_base_types.h> // iterator traits and category tags
#include <type_traits>
#include "utils.h"

namespace std::__onedpl
{
namespace __internal
{
#ifdef __glibcxx_concepts // C++ >= 20

template <typename _Tag, typename _Iter>
inline constexpr bool __is_iterator_of_v = false;

// Use ITER_TRAITS(Iter)::iterator_concept if that is valid.
template <typename _Tag, typename _Iter>
requires requires { typename ::std::__detail::__iter_traits<_Iter>::iterator_concept; }
inline constexpr bool __is_iterator_of_v<_Tag, _Iter>
    = ::std::is_base_of_v<_Tag, typename ::std::__detail::__iter_traits<_Iter>::iterator_concept>;

// Otherwise use iterator_traits<Iter>::iterator_category if that is valid.
template <typename _Tag, typename _Iter>
requires (!requires { typename ::std::__detail::__iter_traits<_Iter>::iterator_concept; })
        && requires { typename ::std::iterator_traits<_Iter>::iterator_category; }
inline constexpr bool __is_iterator_of_v<_Tag, _Iter>
    = ::std::is_base_of_v<_Tag, typename ::std::iterator_traits<_Iter>::iterator_category>;

#else // __glibcxx_concepts

template <typename _Tag, typename _Iter, typename = void>
inline constexpr bool __is_iterator_of_v = false;

// For C++17 we only need a SFINAE-friendly check for iterator_category.
template <typename _Tag, typename _Iter>
inline constexpr bool
    __is_iterator_of_v<_Tag, _Iter,
                       ::std::void_t<typename ::std::iterator_traits<_Iter>::iterator_category>>
        = ::std::is_base_of_v<_Tag, typename ::std::iterator_traits<_Iter>::iterator_category>;

#endif // __glibcxx_concepts

template <typename... _IteratorTypes>
inline constexpr bool __is_random_access_iterator_v
    = (__is_iterator_of_v<::std::random_access_iterator_tag, _IteratorTypes> && ...);

template <typename... _IteratorTypes>
inline constexpr bool __is_forward_iterator_v
    = (__is_iterator_of_v<::std::forward_iterator_tag, _IteratorTypes> && ...);

template <typename... _IteratorTypes>
struct __is_random_access_iterator
: ::std::bool_constant<__is_random_access_iterator_v<_IteratorTypes...>>
{
};

template <typename... _IteratorTypes>
struct __is_forward_iterator
: ::std::bool_constant<__is_forward_iterator_v<_IteratorTypes...>>
{
};

} // namespace __internal
} // namespace std::__onedpl

#endif // _ONEDPL_ITERATOR_DEFS_H
