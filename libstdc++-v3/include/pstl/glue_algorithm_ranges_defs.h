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

#ifndef _ONEDPL_GLUE_ALGORITHM_RANGES_DEFS_H
#define _ONEDPL_GLUE_ALGORITHM_RANGES_DEFS_H

#include "../functional"
#include "execution_defs.h"
#include "utils_ranges.h"

namespace std::__onedpl
{
#if _ONEDPL_CPP20_RANGES_PRESENT
// forward declarations of function objects allow to simplify implementation code
namespace ranges::__internal
{
struct __for_each_fn;
struct __transform_fn;
struct __find_if_fn;
struct __find_if_not_fn;
struct __find_fn;
struct __find_last_if_fn;
struct __find_last_if_not_fn;
struct __find_last_fn;
struct __find_first_of_fn;
struct __find_end_fn;
struct __any_of_fn;
struct __all_of_fn;
struct __none_of_fn;
struct __adjacent_find_fn;
struct __search_fn;
struct __search_n_fn;
struct __contains_fn;
struct __contains_subrange_fn;
struct __count_if_fn;
struct __count_fn;
struct __equal_fn;
struct __lex_compare_fn;
struct __is_sorted_fn;
struct __is_sorted_until_fn;
struct __nth_element_fn;
struct __stable_sort_leaf;
struct __stable_sort_fn;
struct __sort_leaf;
struct __sort_fn;
struct __partial_sort_fn;
struct __partial_sort_copy_fn;
struct __is_heap_fn;
struct __is_heap_until_fn;
struct __min_element_fn;
struct __max_element_fn;
struct __minmax_element_fn;
struct __min_fn;
struct __max_fn;
struct __minmax_fn;
struct __copy_fn;
struct __copy_if_fn;
struct __merge_fn;
struct __inplace_merge_fn;
struct __includes_fn;
struct __set_union_fn;
struct __set_intersection_fn;
struct __set_difference_fn;
struct __set_symmetric_difference_fn;
struct __fill_fn;
struct __move_fn;
struct __swap_ranges_fn;
struct __replace_if_fn;
struct __replace_fn;
struct __replace_copy_if_fn;
struct __replace_copy_fn;
struct __reverse_fn;
struct __reverse_copy_fn;
struct __rotate_fn;
struct __rotate_copy_fn;
struct __shift_left_fn;
struct __shift_right_fn;
struct __mismatch_fn;
struct __starts_with_fn;
struct __ends_with_fn;
struct __remove_if_fn;
struct __remove_fn;
struct __remove_copy_if_fn;
struct __remove_copy_fn;
struct __unique_fn;
struct __unique_copy_fn;
struct __partition_fn;
struct __stable_partition_fn;
struct __partition_copy_fn;
struct __is_partitioned_fn;
} // namespace ranges::__internal
#endif

namespace experimental
{
namespace ranges
{

// [alg.any_of]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
any_of(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred);

// [alg.all_of]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
all_of(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred);

// [alg.none_of]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
none_of(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred);

// [alg.foreach]

template <typename _ExecutionPolicy, typename _Range, typename _Function>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
for_each(_ExecutionPolicy&& __exec, _Range&& __rng, _Function __f);

// [alg.find]

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
find_if(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred);

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
find_if_not(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred);

template <typename _ExecutionPolicy, typename _Range, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
find(_ExecutionPolicy&& __exec, _Range&& __rng, const _Tp& __value);

// [alg.find.end]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
find_end(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _BinaryPredicate __pred);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
find_end(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2);

// [alg.find.first.of]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
find_first_of(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _BinaryPredicate __pred);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
find_first_of(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2);

// [alg.adjacent_find]

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
adjacent_find(_ExecutionPolicy&& __exec, _Range&& __rng);

template <typename _ExecutionPolicy, typename _Range, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
adjacent_find(_ExecutionPolicy&& __exec, _Range&& __rng, _BinaryPredicate __pred);

// [alg.count]

template <typename _ExecutionPolicy, typename _Range, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
count(_ExecutionPolicy&& __exec, _Range&& __rng, const _Tp& __value);

template <typename _ExecutionPolicy, typename _Range, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
count_if(_ExecutionPolicy&& __exec, _Range&& __rng, _Predicate __pred);

// [alg.search]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
search(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _BinaryPredicate __pred);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
search(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2);

template <typename _ExecutionPolicy, typename _Range, typename _Size, typename _Tp, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
search_n(_ExecutionPolicy&& __exec, _Range&& __rng, _Size __count, const _Tp& __value, _BinaryPredicate __pred);

template <typename _ExecutionPolicy, typename _Range, typename _Size, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
search_n(_ExecutionPolicy&& __exec, _Range&& __rng, _Size __count, const _Tp& __value);

// [alg.copy]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
copy(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __result);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
copy_if(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _Predicate __pred);

// [alg.swap]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
swap_ranges(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2);

// [alg.transform]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _UnaryOperation>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
transform(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _UnaryOperation __op);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _BinaryOperation>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
transform(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _Range3&& __result, _BinaryOperation __op);

// [alg.remove]

template <typename _ExecutionPolicy, typename _Range, typename _UnaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
remove_if(_ExecutionPolicy&& __exec, _Range&& __rng, _UnaryPredicate __pred);

template <typename _ExecutionPolicy, typename _Range, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
remove(_ExecutionPolicy&& __exec, _Range&& __rng, const _Tp& __value);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Predicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
remove_copy_if(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _Predicate __pred);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
remove_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, const _Tp& __value);

// [alg.unique]

template <typename _ExecutionPolicy, typename _Range, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
unique(_ExecutionPolicy&& __exec, _Range&& __rng, _BinaryPredicate __pred);

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
unique(_ExecutionPolicy&& __exec, _Range&& __rng);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
unique_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _BinaryPredicate __pred);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range2>>
unique_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result);

// [alg.reverse]

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
reverse(_ExecutionPolicy&& __exec, _Range&& __rng);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
reverse_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
rotate_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, __onedpl::__internal::__difference_t<_Range1> __rotate_value,
            _Range2&& __result);

// [alg.replace]

template <typename _ExecutionPolicy, typename _Range, typename _UnaryPredicate, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
replace_if(_ExecutionPolicy&& __exec, _Range&& __rng, _UnaryPredicate __pred, const _Tp& __new_value);

template <typename _ExecutionPolicy, typename _Range, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
replace(_ExecutionPolicy&& __exec, _Range&& __rng, const _Tp& __old_value, const _Tp& __new_value);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _UnaryPredicate, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
replace_copy_if(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, _UnaryPredicate __pred,
                const _Tp& __new_value);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Tp>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range1>>
replace_copy(_ExecutionPolicy&& __exec, _Range1&& __rng, _Range2&& __result, const _Tp& __old_value,
             const _Tp& __new_value);

// [alg.sort]

template <typename _ExecutionPolicy, typename _Range, typename _Compare, typename _Proj = __onedpl::identity>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
sort(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp, _Proj __proj = {});

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
sort(_ExecutionPolicy&& __exec, _Range&& __rng);

// [stable.sort]

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
stable_sort(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp);

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
stable_sort(_ExecutionPolicy&& __exec, _Range&& __rng);

// [is.sorted]

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
is_sorted_until(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp);

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
is_sorted_until(_ExecutionPolicy&& __exec, _Range&& __rng);

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
is_sorted(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp);

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
is_sorted(_ExecutionPolicy&& __exec, _Range&& __rng);

// [alg.equal]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
equal(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _BinaryPredicate __p);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, bool>
equal(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2);

// [alg.move]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy>
move(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2);

// [alg.merge]

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
merge(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _Range3&& __rng3, _Compare __comp);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
merge(_ExecutionPolicy&& __exec, _Range1&& __rng1, _Range2&& __rng2, _Range3&& __rng3);

// [alg.min.max]

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
min_element(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp);

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
min_element(_ExecutionPolicy&& __exec, _Range&& __rng);

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
max_element(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp);

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy, __onedpl::__internal::__difference_t<_Range>>
max_element(_ExecutionPolicy&& __exec, _Range&& __rng);

template <typename _ExecutionPolicy, typename _Range, typename _Compare>
__onedpl::__internal::__enable_if_execution_policy<
    _ExecutionPolicy,
    ::std::pair<__onedpl::__internal::__difference_t<_Range>, __onedpl::__internal::__difference_t<_Range>>>
minmax_element(_ExecutionPolicy&& __exec, _Range&& __rng, _Compare __comp);

template <typename _ExecutionPolicy, typename _Range>
__onedpl::__internal::__enable_if_execution_policy<
    _ExecutionPolicy,
    ::std::pair<__onedpl::__internal::__difference_t<_Range>, __onedpl::__internal::__difference_t<_Range>>>
minmax_element(_ExecutionPolicy&& __exec, _Range&& __rng);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _Range4,
          typename _BinaryPredicate, typename _BinaryOperator>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
reduce_by_segment(_ExecutionPolicy&& __exec, _Range1&& __keys, _Range2&& __values, _Range3&& __out_keys,
                  _Range4&& __out_values, _BinaryPredicate __binary_pred, _BinaryOperator __binary_op);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _Range4,
          typename _BinaryPredicate>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
reduce_by_segment(_ExecutionPolicy&& __exec, _Range1&& __keys, _Range2&& __values, _Range3&& __out_keys,
                  _Range4&& __out_values, _BinaryPredicate __binary_pred);

template <typename _ExecutionPolicy, typename _Range1, typename _Range2, typename _Range3, typename _Range4>
__onedpl::__internal::__enable_if_execution_policy<_ExecutionPolicy,
                                                      __onedpl::__internal::__difference_t<_Range3>>
reduce_by_segment(_ExecutionPolicy&& __exec, _Range1&& __keys, _Range2&& __values, _Range3&& __out_keys,
                  _Range4&& __out_values);
} // namespace ranges
} // namespace experimental
} // namespace std::__onedpl

#endif // _ONEDPL_GLUE_ALGORITHM_RANGES_DEFS_H
