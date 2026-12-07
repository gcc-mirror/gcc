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

#ifndef _ONEDPL_EXECUTION_POLICY_DEFS_H
#define _ONEDPL_EXECUTION_POLICY_DEFS_H

#include <type_traits>
#include <iterator>

namespace std
{
namespace execution
{

// 2.4, Sequential execution policy
class sequenced_policy
{
};

// 2.5, Parallel execution policy
class parallel_policy
{
};

// 2.6, Parallel+Vector execution policy
class parallel_unsequenced_policy
{
};

class unsequenced_policy
{
};

// 2.8, Execution policy objects
inline constexpr sequenced_policy seq{};
inline constexpr parallel_policy par{};
inline constexpr parallel_unsequenced_policy par_unseq{};
inline constexpr unsequenced_policy unseq{};

} // namespace execution

// 2.3, Execution policy type trait
template <class _Tp>
struct is_execution_policy : ::std::false_type
{
};

template <>
struct is_execution_policy<execution::sequenced_policy> : ::std::true_type
{
};
template <>
struct is_execution_policy<execution::parallel_policy> : ::std::true_type
{
};
template <>
struct is_execution_policy<execution::parallel_unsequenced_policy> : ::std::true_type
{
};
template <>
struct is_execution_policy<execution::unsequenced_policy> : ::std::true_type
{
};

template <class _Tp>
inline constexpr bool is_execution_policy_v = is_execution_policy<_Tp>::value;

template <>
inline constexpr bool is_execution_policy_v<execution::sequenced_policy> = true;

template <>
inline constexpr bool is_execution_policy_v<execution::parallel_policy> = true;

template <>
inline constexpr bool is_execution_policy_v<execution::parallel_unsequenced_policy> = true;

template <>
inline constexpr bool is_execution_policy_v<execution::unsequenced_policy> = true;

namespace __onedpl
{
namespace execution
{
    using ::std::execution::sequenced_policy;
    using ::std::execution::parallel_policy;
    using ::std::execution::parallel_unsequenced_policy;
    using ::std::execution::unsequenced_policy;
    using ::std::execution::seq;
    using ::std::execution::par;
    using ::std::execution::par_unseq;
    using ::std::execution::unseq;
} // namespace execution

namespace __internal
{

// Extension: host execution policy type trait
template <class _Tp>
struct __is_host_execution_policy : ::std::false_type
{
};

template <>
struct __is_host_execution_policy<__onedpl::execution::sequenced_policy> : ::std::true_type
{
};
template <>
struct __is_host_execution_policy<__onedpl::execution::parallel_policy> : ::std::true_type
{
};
template <>
struct __is_host_execution_policy<__onedpl::execution::parallel_unsequenced_policy> : ::std::true_type
{
};
template <>
struct __is_host_execution_policy<__onedpl::execution::unsequenced_policy> : ::std::true_type
{
};

template <class _ExecPolicy, class _Tp = void>
using __enable_if_execution_policy =
    std::enable_if_t<is_execution_policy_v<std::decay_t<_ExecPolicy>>, _Tp>;

template <typename _ExecPolicy, typename _Tp>
struct __ref_or_copy_impl
{
    using type = _Tp&;
};

template <typename _ExecPolicy, typename _Tp>
using __ref_or_copy = typename __ref_or_copy_impl<::std::decay_t<_ExecPolicy>, _Tp>::type;

//------------------------------------------------------------------------
// backend tags
//------------------------------------------------------------------------

struct __serial_backend_tag
{
};

struct __tbb_backend_tag
{
};

struct __omp_backend_tag
{
};

//------------------------------------------------------------------------
// dispatch tags
//------------------------------------------------------------------------

template <class _IsVector>
struct __serial_tag;

template <class _IsVector>
struct __parallel_tag;

struct __parallel_forward_tag;

} // namespace __internal
} // namespace __onedpl
} // namespace std

#if _ONEDPL_BACKEND_SYCL
#    include "hetero/dpcpp/execution_sycl_defs.h"
#endif

#endif // _ONEDPL_EXECUTION_POLICY_DEFS_H
