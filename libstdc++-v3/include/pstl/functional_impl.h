// -*- C++ -*-
//===-- functional_impl.h -------------------------------------------------===//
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

#ifndef _ONEDPL_FUNCTIONAL_IMPL_H
#define _ONEDPL_FUNCTIONAL_IMPL_H

#include "onedpl_config.h"

#include <bits/move.h>         // for std::forward
#include <bits/stl_function.h> // for std::greater, std::less

// FIXME: identity is not a reserved name in C++17
// FIXME: minimum and maximum are not reserved names in any C++ standard.

namespace std::__onedpl
{

struct identity
{
    using is_transparent = void;

    template <typename _Tp>
    constexpr _Tp&&
    operator()(_Tp&& __t) const noexcept
    {
        return std::forward<_Tp>(__t);
    }
};

template <typename _Tp>
struct maximum
{
    constexpr const _Tp&
    operator()(const _Tp& __a, const _Tp& __b) const
    {
        return std::greater<_Tp>()(__a, __b) ? __a : __b;
    }
};

template <typename _Tp>
struct minimum
{
    constexpr const _Tp&
    operator()(const _Tp& __a, const _Tp& __b) const
    {
        return std::less<_Tp>()(__a, __b) ? __a : __b;
    }
};

} // namespace std::__onedpl

#endif // _ONEDPL_FUNCTIONAL_IMPL_H
