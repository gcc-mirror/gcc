// -*- C++ -*-
//===-- tuple_impl.h ---------------------------------------------------===//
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

#ifndef _ONEDPL_TUPLE_IMPL_H
#define _ONEDPL_TUPLE_IMPL_H

#include <iterator>
#include <tuple>
#include <cassert>
#include <type_traits>

namespace std::__onedpl
{
namespace __internal
{
template <typename... _Tp>
struct tuple;
} // namespace __internal
} // namespace std::__onedpl

namespace std
{
template <::std::size_t _Nm, typename _Tp, typename... _Rest>
struct tuple_element<_Nm, __onedpl::__internal::tuple<_Tp, _Rest...>>
    : tuple_element<_Nm - 1, __onedpl::__internal::tuple<_Rest...>>
{
};

template <typename _Tp, typename... _Rest>
struct tuple_element<0, __onedpl::__internal::tuple<_Tp, _Rest...>>
{
    using type = _Tp;
};

//forward declare new std::get<_Idx>() functions so they can be used in impl
template <size_t _Idx, typename... _Tp>
constexpr std::tuple_element_t<_Idx, __onedpl::__internal::tuple<_Tp...>>&
get(__onedpl::__internal::tuple<_Tp...>&);

template <size_t _Idx, typename... _Tp>
constexpr std::tuple_element_t<_Idx, __onedpl::__internal::tuple<_Tp...>> const&
get(const __onedpl::__internal::tuple<_Tp...>&);

template <size_t _Idx, typename... _Tp>
constexpr std::tuple_element_t<_Idx, __onedpl::__internal::tuple<_Tp...>>&&
get(__onedpl::__internal::tuple<_Tp...>&&);

template <size_t _Idx, typename... _Tp>
constexpr std::tuple_element_t<_Idx, __onedpl::__internal::tuple<_Tp...>> const&&
get(const __onedpl::__internal::tuple<_Tp...>&&);

template <typename... _Args>
struct tuple_size<__onedpl::__internal::tuple<_Args...>> : ::std::integral_constant<::std::size_t, sizeof...(_Args)>
{
};
} // namespace std

//custom tuple utilities
namespace std::__onedpl
{
namespace __internal
{
template <typename... _Size>
struct _Get_value_by_idx;

template <typename _Tp1, typename... _Tp, ::std::size_t... __indices>
::std::tuple<_Tp...>
__get_tuple_tail_impl(const ::std::tuple<_Tp1, _Tp...>& __t, const ::std::index_sequence<__indices...>&)
{
    return ::std::tuple<_Tp...>(::std::get<__indices + 1>(__t)...);
}

template <typename _Tp1, typename... _Tp>
::std::tuple<_Tp...>
__get_tuple_tail(const ::std::tuple<_Tp1, _Tp...>& __other)
{
    return __onedpl::__internal::__get_tuple_tail_impl(__other, ::std::make_index_sequence<sizeof...(_Tp)>());
}

// Maps an incoming type for _Tuplewrapper to simplify tuple-related handling.
// as it doesn't work well with rvalue refs.
// T& -> T&, T&& -> T, T -> T
template <typename _Tp, bool = ::std::is_lvalue_reference_v<_Tp>>
struct __lvref_or_val
{
    using __type = _Tp&&;
};

template <typename _Tp>
struct __lvref_or_val<_Tp, false>
{
    using __type = ::std::remove_reference_t<_Tp>;
};

template <typename _Tp>
struct _MapValue
{
    _Tp id;
    template <typename _Tp1>
    auto
    operator()(const _Tp1& __t1) -> decltype(__t1[id]) const
    {
        return __t1[id];
    }
};

// It serves the same purpose as _Tuplewrapper in iterator_impl.h, but in this case we don't need
// swap, so we can simply map it to tuple adjusting the types
template <typename... _Tp>
using _Tuplewrapper = __onedpl::__internal::tuple<typename __onedpl::__internal::__lvref_or_val<_Tp>::__type...>;

// __internal::make_tuple
template <typename... _Tp>
constexpr __onedpl::__internal::tuple<_Tp...>
make_tuple(_Tp... __args)
{
    return __onedpl::__internal::tuple<_Tp...>{__args...};
}

// __internal::__make_tuplewrapper
template <typename... _Tp>
__onedpl::__internal::_Tuplewrapper<_Tp&&...>
__make_tuplewrapper(_Tp&&... __t)
{
    return {::std::forward<_Tp>(__t)...};
}

template <size_t _Nm>
struct __get_impl
{
    template <typename... _Tp>
    constexpr auto
    operator()(__onedpl::__internal::tuple<_Tp...>& __t) const -> decltype(__get_impl<_Nm - 1>()(__t.__next))
    {
        return __get_impl<_Nm - 1>()(__t.__next);
    }

    template <typename... _Tp>
    constexpr auto
    operator()(const __onedpl::__internal::tuple<_Tp...>& __t) const -> decltype(__get_impl<_Nm - 1>()(__t.__next))
    {
        return __get_impl<_Nm - 1>()(__t.__next);
    }

    template <typename... _Tp>
    constexpr auto
    operator()(__onedpl::__internal::tuple<_Tp...>&& __t) const -> decltype(__get_impl<_Nm - 1>()(::std::move(__t.__next)))
    {
        return __get_impl<_Nm - 1>()(::std::move(__t.__next));
    }

    template <typename... _Tp>
    constexpr auto
    operator()(const __onedpl::__internal::tuple<_Tp...>&& __t) const -> decltype(__get_impl<_Nm - 1>()(::std::move(__t.__next)))
    {
        return __get_impl<_Nm - 1>()(::std::move(__t.__next));
    }
};

template <>
struct __get_impl<0>
{
    template <typename... _Tp>
    using _Ret_type = ::std::tuple_element_t<0, __onedpl::__internal::tuple<_Tp...>>;

    template <typename... _Tp>
    constexpr _Ret_type<_Tp...>&
    operator()(__onedpl::__internal::tuple<_Tp...>& __t) const
    {
        return __t.__holder.value;
    }

    template <typename... _Tp>
    constexpr const _Ret_type<_Tp...>&
    operator()(const __onedpl::__internal::tuple<_Tp...>& __t) const
    {
        return __t.__holder.value;
    }

    template <typename... _Tp>
    constexpr _Ret_type<_Tp...>&&
    operator()(__onedpl::__internal::tuple<_Tp...>&& __t) const
    {
        return ::std::forward<_Ret_type<_Tp...>&&>(__t.__holder.value);
    }

    template <typename... _Tp>
    constexpr const _Ret_type<_Tp...>&&
    operator()(const __onedpl::__internal::tuple<_Tp...>&& __t) const
    {
        return ::std::forward<const _Ret_type<_Tp...>&&>(__t.__holder.value);
    }
};

// __internal::__map_tuple
template <size_t _Idx, typename _Fn, typename... _Tp>
auto
__apply_to_tuple(_Fn __f, _Tp... __in) -> decltype(__f(__onedpl::__internal::__get_impl<_Idx>()(__in)...))
{
    return __f(__onedpl::__internal::__get_impl<_Idx>()(__in)...);
}

struct __make_inner_tuple_functor
{
    template <typename... _Args>
    auto
    operator()(_Args&&... __args) const -> decltype(__onedpl::__internal::make_tuple(::std::forward<_Args>(__args)...))
    {
        return __onedpl::__internal::make_tuple(::std::forward<_Args>(__args)...);
    }
};

struct __make_tuplewrapper_functor
{
    template <typename... _Args>
    auto
    operator()(_Args&&... __args) const
        -> decltype(__onedpl::__internal::__make_tuplewrapper(::std::forward<_Args>(__args)...))
    {
        return __onedpl::__internal::__make_tuplewrapper(::std::forward<_Args>(__args)...);
    }
};

template <typename _MakeTupleF, typename _Fn, size_t... __indices, typename... _Tp>
auto
__map_tuple_impl(_MakeTupleF __mtf, _Fn __f, ::std::index_sequence<__indices...>, _Tp... __in)
    -> decltype(__mtf(__onedpl::__internal::__apply_to_tuple<__indices>(__f, __in...)...))
{
    return __mtf(__onedpl::__internal::__apply_to_tuple<__indices>(__f, __in...)...);
}

//
template <typename _Fn, template <typename...> class _TBig, typename... _Tp, typename... _RestTuples>
auto
__map_tuple(_Fn __f, _TBig<_Tp...> __in, _RestTuples... __rest)
    -> decltype(__onedpl::__internal::__map_tuple_impl(__onedpl::__internal::__make_inner_tuple_functor{}, __f,
                                                        ::std::make_index_sequence<sizeof...(_Tp)>(), __in, __rest...))
{
    return __onedpl::__internal::__map_tuple_impl(__onedpl::__internal::__make_inner_tuple_functor{}, __f,
                                                   ::std::make_index_sequence<sizeof...(_Tp)>(), __in, __rest...);
}

// Functions are needed to call _Get_value_by_idx: it requires to store in tuple wrapper
template <typename _Fn, template <typename...> class _TBig, typename... _Tp, typename... _RestTuples>
auto
__map_tuplewrapper(_Fn __f, _TBig<_Tp...> __in, _RestTuples... __rest)
    -> decltype(__onedpl::__internal::__map_tuple_impl(__onedpl::__internal::__make_tuplewrapper_functor{}, __f,
                                                        ::std::make_index_sequence<sizeof...(_Tp)>(), __in, __rest...))
{
    return __onedpl::__internal::__map_tuple_impl(__onedpl::__internal::__make_tuplewrapper_functor{}, __f,
                                                   ::std::make_index_sequence<sizeof...(_Tp)>(), __in, __rest...);
}

template <typename _Tp>
struct __value_holder
{
    __value_holder() = default;
    template <typename _Up>
    __value_holder(_Up&& __t) : value(::std::forward<_Up>(__t))
    {
    }
    _Tp value;
};

// Necessary to make tuple trivially_copy_assignable. This type decided
// if it's needed to have user-defined operator=.
template <typename _Tp, bool = ::std::is_trivially_copy_assignable_v<__onedpl::__internal::__value_holder<_Tp>>>
struct __copy_assignable_holder : __onedpl::__internal::__value_holder<_Tp>
{
    using __onedpl::__internal::__value_holder<_Tp>::__value_holder;
};

template <typename _Tp>
struct __copy_assignable_holder<_Tp, false> : __onedpl::__internal::__value_holder<_Tp>
{
    using __onedpl::__internal::__value_holder<_Tp>::__value_holder;
    __copy_assignable_holder() = default;
    __copy_assignable_holder(const __copy_assignable_holder&) = default;
    __copy_assignable_holder(__copy_assignable_holder&&) = default;
    __copy_assignable_holder&
    operator=(const __copy_assignable_holder& __other)
    {
        this->value = __other.value;
        return *this;
    }
    __copy_assignable_holder&
    operator=(__copy_assignable_holder&& __other) = default;
};

template <typename _Tuple1, typename _Tuple2, int _Idx = 0>
constexpr bool
__equal(_Tuple1&& __lhs, _Tuple2&& __rhs)
{
    static_assert(std::tuple_size_v<std::decay_t<_Tuple1>> == std::tuple_size_v<std::decay_t<_Tuple2>>,
                  "Tuples must have the same size to be equality compared");
    if constexpr (_Idx < std::tuple_size_v<std::decay_t<_Tuple1>>)
    {
        return std::get<_Idx>(__lhs) == std::get<_Idx>(__rhs) &&
               __onedpl::__internal::__equal<_Tuple1, _Tuple2, _Idx + 1>(std::forward<_Tuple1>(__lhs),
                                                                         std::forward<_Tuple2>(__rhs));
    }
    else
    {
        return true;
    }
}
template <typename _Tuple1, typename _Tuple2, int _Idx = 0>
constexpr bool
__less(_Tuple1&& __lhs, _Tuple2&& __rhs)
{
    static_assert(std::tuple_size_v<std::decay_t<_Tuple1>> == std::tuple_size_v<std::decay_t<_Tuple2>>,
                  "Tuples must have the same size to be compared");
    if constexpr (_Idx < std::tuple_size_v<std::decay_t<_Tuple1>>)
    {
        return std::get<_Idx>(__lhs) < std::get<_Idx>(__rhs) ||
               (!(std::get<_Idx>(__rhs) < std::get<_Idx>(__lhs)) &&
                __onedpl::__internal::__less<_Tuple1, _Tuple2, _Idx + 1>(std::forward<_Tuple1>(__lhs),
                                                                         std::forward<_Tuple2>(__rhs)));
    }
    else
    {
        return false;
    }
}

template <typename _Tp>
struct __is_internal_tuple : std::false_type
{
};

template <typename... _Ts>
struct __is_internal_tuple<__onedpl::__internal::tuple<_Ts...>> : std::true_type
{
};

template <typename _Tp>
inline constexpr bool __is_internal_tuple_v = __is_internal_tuple<_Tp>::value;

template <typename _Tp>
struct __is_std_tuple : std::false_type
{
};

template <typename... _Ts>
struct __is_std_tuple<std::tuple<_Ts...>> : std::true_type
{
};

template <typename _Tp>
inline constexpr bool __is_std_tuple_v = __is_std_tuple<_Tp>::value;

// Either LHS = this internal tuple type + RHS = any compatible tuple type
// or     LHS = std::tuple               + RHS = this internal tuple type
// Note: We do not allow LHS to be "any compatible type" with a RHS as this internal tuple type because then we would
//       have ambiguity comparing two different compatible internal tuple types, because both instantiations would
//       create the necessary comparison. As written, the type instantiation of the type in the LHS is always
//       responsible for creating this comparison operator.
template <typename _ThisTuple, typename _Up, typename _Vp>
inline constexpr bool __enable_comparison_op_v =
    (std::is_same_v<std::decay_t<_ThisTuple>, std::decay_t<_Up>> &&                      //LHS +
                    (__onedpl::__internal::__is_std_tuple_v<std::decay_t<_Vp>> ||        //RHS option 1
                     __onedpl::__internal::__is_internal_tuple_v<std::decay_t<_Vp>>)) || //RHS option 2  - OR -
    (__onedpl::__internal::__is_std_tuple_v<std::decay_t<_Up>> &&                        //LHS +
                    std::is_same_v<std::decay_t<_ThisTuple>, std::decay_t<_Vp>>);           //RHS

template <typename _Tp1, typename... _Tps>
struct tuple<_Tp1, _Tps...>
{
    __onedpl::__internal::__copy_assignable_holder<_Tp1> __holder;
    tuple<_Tps...> __next;

    using __tuple_type = ::std::tuple<_Tp1, _Tps...>;

    template <::std::size_t _Idx>
    constexpr auto
    get() & -> decltype(__get_impl<_Idx>()(*this))
    {
        return __get_impl<_Idx>()(*this);
    }

    template <::std::size_t _Idx>
    constexpr auto
    get() const& -> decltype(__get_impl<_Idx>()(*this))
    {
        return __get_impl<_Idx>()(*this);
    }

    template <::std::size_t _Idx>
    constexpr auto
    get() && -> decltype(__get_impl<_Idx>()(::std::move(*this)))
    {
        return __get_impl<_Idx>()(::std::move(*this));
    }

    template <::std::size_t _Idx>
    constexpr auto
    get() const&& -> decltype(__get_impl<_Idx>()(::std::move(*this)))
    {
        return __get_impl<_Idx>()(::std::move(*this));
    }

    template <typename _Tp = _Tp1,
              std::enable_if_t<
                  std::conjunction_v<std::is_default_constructible<_Tp>, std::is_default_constructible<_Tps>...>, int> = 0>
    tuple() : __holder{}, __next{}
    {
    } //The std::tuple value-initializes all elements, so we also follow this.
    tuple(const tuple& __other) = default;
    tuple(tuple&& __other) = default;
    template <typename _U1, typename... _Up, typename = ::std::enable_if_t<(sizeof...(_Up) == sizeof...(_Tps))>>
    tuple(const tuple<_U1, _Up...>& __other) : __holder(__other.template get<0>()), __next(__other.__next)
    {
    }

    template <typename _U1, typename... _Up, typename = ::std::enable_if_t<(sizeof...(_Up) == sizeof...(_Tps))>>
    tuple(tuple<_U1, _Up...>&& __other) : __holder(std::move(__other).template get<0>()), __next(std::move(__other.__next))
    {
    }

    template <typename _U1, typename... _Up,
              typename = ::std::enable_if_t<
                  (sizeof...(_Up) == sizeof...(_Tps) &&
                   ::std::conjunction_v<::std::is_constructible<_Tp1, _U1&&>, ::std::is_constructible<_Tps, _Up&&>...>)>>
    tuple(_U1&& __value, _Up&&... __next) : __holder(::std::forward<_U1>(__value)), __next(::std::forward<_Up>(__next)...)
    {
    }

    // required to convert ::std::tuple to inner tuple in user-provided functor
    tuple(const ::std::tuple<_Tp1, _Tps...>& __other)
        : __holder(::std::get<0>(__other)), __next(__onedpl::__internal::__get_tuple_tail(__other))
    {
    }

    // conversion to ::std::tuple with the same template arguments
    operator ::std::tuple<_Tp1, _Tps...>() const
    {
        static constexpr ::std::size_t __tuple_size = sizeof...(_Tps) + 1;
        return __to_std_tuple(*this, ::std::make_index_sequence<__tuple_size>());
    }

    // conversion to ::std::tuple with the different template arguments
    template <typename _U1, typename... _Up>
    operator ::std::tuple<_U1, _Up...>() const
    {
        constexpr ::std::size_t __tuple_size = sizeof...(_Tps) + 1;
        return __to_std_tuple(static_cast<tuple<_U1, _Up...>>(*this), ::std::make_index_sequence<__tuple_size>());
    }

    // non-const subscript operator with tuple argument
    template <typename _Size1, typename... _SizeRest>
    auto operator[](__onedpl::__internal::tuple<_Size1, _SizeRest...> tuple_size)
        -> decltype(__onedpl::__internal::_Get_value_by_idx<_Size1, _SizeRest...>()(*this, tuple_size))
    {
        return __onedpl::__internal::_Get_value_by_idx<_Size1, _SizeRest...>()(*this, tuple_size);
    }

    // const subscript operator with tuple argument
    template <typename _Size1, typename... _SizeRest>
    auto operator[](const __onedpl::__internal::tuple<_Size1, _SizeRest...> tuple_size) const
        -> decltype(__onedpl::__internal::_Get_value_by_idx<_Size1, _SizeRest...>()(*this, tuple_size))
    {
        return __onedpl::__internal::_Get_value_by_idx<_Size1, _SizeRest...>()(*this, tuple_size);
    }

    // non-const subscript operator with scalar argument
    template <typename _Idx>
    auto operator[](_Idx __idx)
        -> decltype(__onedpl::__internal::__map_tuplewrapper(__onedpl::__internal::_MapValue<_Idx>{__idx}, *this))
    {
        return __onedpl::__internal::__map_tuplewrapper(__onedpl::__internal::_MapValue<_Idx>{__idx}, *this);
    }

    // const subscript operator with scalar argument
    template <typename _Idx>
    auto operator[](_Idx __idx) const
        -> decltype(__onedpl::__internal::__map_tuplewrapper(__onedpl::__internal::_MapValue<_Idx>{__idx}, *this))
    {
        return __onedpl::__internal::__map_tuplewrapper(__onedpl::__internal::_MapValue<_Idx>{__idx}, *this);
    }

    template <typename _U1, typename... _Up>
    tuple&
    operator=(const tuple<_U1, _Up...>& __other)
    {
        __holder.value = __other.__holder.value;
        __next = __other.__next;
        return *this;
    }

    template <typename _U1, typename... _Up>
    const tuple&
    operator=(const tuple<_U1, _Up...>& __other) const
    {
        __holder.value = __other.__holder.value;
        __next = __other.__next;
        return *this;
    }

    // if T1 is deduced with reference, compiler generates deleted operator= and,
    // since "template operator=" is not considered as operator= overload
    // the deleted operator= has a preference during lookup
    tuple&
    operator=(const tuple<_Tp1, _Tps...>&) = default;

    // for cases when we assign ::std::tuple to __internal::tuple
    template <typename _U1, typename... _Us>
    tuple&
    operator=(const ::std::tuple<_U1, _Us...>& __other)
    {
        __holder.value = ::std::get<0>(__other);
        __next = __onedpl::__internal::__get_tuple_tail(__other);
        return *this;
    }

    template <typename _Up, typename _Vp,
              std::enable_if_t<__onedpl::__internal::__enable_comparison_op_v<tuple, _Up, _Vp>, int> = 0>
    friend constexpr bool
    operator==(_Up&& __lhs, _Vp&& __rhs)
    {
        return __onedpl::__internal::__equal(std::forward<_Up>(__lhs), std::forward<_Vp>(__rhs));
    }

    template <typename _Up, typename _Vp,
              std::enable_if_t<__onedpl::__internal::__enable_comparison_op_v<tuple, _Up, _Vp>, int> = 0>
    friend constexpr bool
    operator!=(_Up&& __lhs, _Vp&& __rhs)
    {
        return !__onedpl::__internal::__equal(std::forward<_Up>(__lhs), std::forward<_Vp>(__rhs));
    }

    template <typename _Up, typename _Vp,
              std::enable_if_t<__onedpl::__internal::__enable_comparison_op_v<tuple, _Up, _Vp>, int> = 0>
    friend constexpr bool
    operator<(_Up&& __lhs, _Vp&& __rhs)
    {
        return __onedpl::__internal::__less(std::forward<_Up>(__lhs), std::forward<_Vp>(__rhs));
    }

    template <typename _Up, typename _Vp,
              std::enable_if_t<__onedpl::__internal::__enable_comparison_op_v<tuple, _Up, _Vp>, int> = 0>
    friend constexpr bool
    operator<=(_Up&& __lhs, _Vp&& __rhs)
    {
        return !__onedpl::__internal::__less(std::forward<_Vp>(__rhs), std::forward<_Up>(__lhs));
    }

    template <typename _Up, typename _Vp,
              std::enable_if_t<__onedpl::__internal::__enable_comparison_op_v<tuple, _Up, _Vp>, int> = 0>
    friend constexpr bool
    operator>(_Up&& __lhs, _Vp&& __rhs)
    {
        return __onedpl::__internal::__less(std::forward<_Vp>(__rhs), std::forward<_Up>(__lhs));
    }

    template <typename _Up, typename _Vp,
              std::enable_if_t<__onedpl::__internal::__enable_comparison_op_v<tuple, _Up, _Vp>, int> = 0>
    friend constexpr bool
    operator>=(_Up&& __lhs, _Vp&& __rhs)
    {
        return !__onedpl::__internal::__less(std::forward<_Up>(__lhs), std::forward<_Vp>(__rhs));
    }

    template <typename _U1, typename... _Us, ::std::size_t... _Ip>
    static ::std::tuple<_U1, _Us...>
    __to_std_tuple(const __onedpl::__internal::tuple<_U1, _Us...>& __t, ::std::index_sequence<_Ip...>)
    {
        return ::std::tuple<_U1, _Us...>(__onedpl::__internal::__get_impl<_Ip>()(__t)...);
    }
};

template <>
struct tuple<>
{
    using __tuple_type = ::std::tuple<>;
    // since compiler does not autogenerate ctors
    // if user defines its own, we have to define them too
    tuple() = default;
    tuple(const tuple&) = default;

    tuple(const ::std::tuple<>&) {}

    tuple operator[](tuple) { return {}; }
    tuple operator[](const tuple&) const { return {}; }
    operator __tuple_type() const { return __tuple_type{}; }
    tuple&
    operator=(const tuple&) = default;
    tuple&
    operator=(const ::std::tuple<>& /*other*/)
    {
        return *this;
    }
    const tuple&
    operator=(const std::tuple<>&) const
    {
        return *this;
    }
    friend constexpr bool
    operator==(const tuple&, const tuple&)
    {
        return true;
    }
    friend constexpr bool
    operator!=(const tuple&, const tuple&)
    {
        return false;
    }
    friend constexpr bool
    operator<(const tuple&, const tuple&)
    {
        return false;
    }
    friend constexpr bool
    operator<=(const tuple&, const tuple&)
    {
        return true;
    }
    friend constexpr bool
    operator>(const tuple&, const tuple&)
    {
        return false;
    }
    friend constexpr bool
    operator>=(const tuple&, const tuple&)
    {
        return true;
    }
};

inline void
swap(__onedpl::__internal::tuple<>& /*__x*/, __onedpl::__internal::tuple<>& /*__y*/)
{
}

template <typename... _Tp>
void
swap(__onedpl::__internal::tuple<_Tp...>& __x, __onedpl::__internal::tuple<_Tp...>& __y)
{
    using ::std::swap;
    swap(__x.__holder.value, __y.__holder.value);
    swap(__x.__next, __y.__next);
}

template <typename... _Tp>
void
swap(__onedpl::__internal::tuple<_Tp...>&& __x, __onedpl::__internal::tuple<_Tp...>&& __y)
{
    using ::std::swap;
    swap(__x.__holder.value, __y.__holder.value);
    swap(__x.__next, __y.__next);
}

// Get corresponding ::std::tuple for our internal tuple(i.e. access __tuple_type member
// which is ::std::tuple<Ts...> for internal::tuple<Ts...>).
// Do nothing for other types or if both operands are internal tuples.
template <class _Tp, class>
struct __get_tuple_type
{
    using __type = _Tp;
};

template <class... _Ts, class... _Us>
struct __get_tuple_type<__onedpl::__internal::tuple<_Ts...>, __onedpl::__internal::tuple<_Us...>>
{
    using __type = typename __onedpl::__internal::tuple<_Ts...>;
};

template <class... _Ts, class _Other>
struct __get_tuple_type<__onedpl::__internal::tuple<_Ts...>, _Other>
{
    using __type = typename __onedpl::__internal::tuple<_Ts...>::__tuple_type;
};

template <typename _Size>
struct _AddIndexes
{
    _Size __idx;

    template <typename _Tp1>
    _Tp1
    operator()(const _Tp1& __t1) const
    {
        return __t1 + __idx;
    }
};

template <typename _Size>
struct _SubTupleFromIndex
{
    _Size __idx;

    template <typename _Tp1>
    _Tp1
    operator()(const _Tp1& __t1) const
    {
        return __idx - __t1;
    }
};

template <typename _Size>
struct _SubIndexFromTuple
{
    _Size __idx;

    template <typename _Tp1>
    _Tp1
    operator()(const _Tp1& __t1) const
    {
        return __t1 - __idx;
    }
};

struct _Subscription_functor
{
    template <typename _Arr, typename _Index>
    auto
    operator()(_Arr __a, _Index __idx) -> decltype(__a[__idx]) const
    {
        return __a[__idx];
    }
};

template <typename... _Size>
struct _Get_value_by_idx
{
    template <typename... _Acc>
    auto
    operator()(__onedpl::__internal::tuple<_Acc...>& __acc, __onedpl::__internal::tuple<_Size...>& __idx)
        -> decltype(__onedpl::__internal::__map_tuplewrapper(__onedpl::__internal::_Subscription_functor{}, __acc,
                                                             __idx))
    {
        return __onedpl::__internal::__map_tuplewrapper(__onedpl::__internal::_Subscription_functor{}, __acc, __idx);
    }
    template <typename... _Acc>
    auto
    operator()(const __onedpl::__internal::tuple<_Acc...>& __acc,
               const __onedpl::__internal::tuple<_Size...>& __idx) const
        -> decltype(__onedpl::__internal::__map_tuplewrapper(__onedpl::__internal::_Subscription_functor{}, __acc,
                                                             __idx))
    {
        return __onedpl::__internal::__map_tuplewrapper(__onedpl::__internal::_Subscription_functor{}, __acc, __idx);
    }
};

template <typename _Size, typename... _Tp1>
__onedpl::__internal::tuple<_Tp1...>
operator+(const __onedpl::__internal::tuple<_Tp1...>& __tuple1, _Size __idx)
{
    return __onedpl::__internal::__map_tuple(__onedpl::__internal::_AddIndexes<_Size>{__idx}, __tuple1);
}

template <typename _Size, typename... _Tp1>
__onedpl::__internal::tuple<_Tp1...>
operator+(_Size __idx, const __onedpl::__internal::tuple<_Tp1...>& __tuple1)
{
    return __onedpl::__internal::__map_tuple(__onedpl::__internal::_AddIndexes<_Size>{__idx}, __tuple1);
}

template <typename _Size, typename... _Tp1>
__onedpl::__internal::tuple<_Tp1...>
operator-(const __onedpl::__internal::tuple<_Tp1...>& __tuple1, _Size __idx)
{
    return __onedpl::__internal::__map_tuple(__onedpl::__internal::_SubIndexFromTuple<_Size>{__idx}, __tuple1);
}

// required in scan implementation for false offset calculation
template <typename _Size, typename... _Tp1>
auto
operator-(_Size __idx, const __onedpl::__internal::tuple<_Tp1...>& __tuple1)
    -> decltype(__onedpl::__internal::__map_tuple(__onedpl::__internal::_SubTupleFromIndex<_Size>{__idx}, __tuple1))
{
    return __onedpl::__internal::__map_tuple(__onedpl::__internal::_SubTupleFromIndex<_Size>{__idx}, __tuple1);
}

// Decay wrapper struct with specialization to decay tuple elements
template <typename _Tp>
struct __decay_with_tuple_specialization
{
    using type = ::std::decay_t<_Tp>;
};

template <typename... _Args>
struct __decay_with_tuple_specialization<__onedpl::__internal::tuple<_Args...>>
{
    using type = __onedpl::__internal::tuple<::std::decay_t<_Args>...>;
};

template <typename... _Args>
struct __decay_with_tuple_specialization<::std::tuple<_Args...>>
{
    using type = ::std::tuple<::std::decay_t<_Args>...>;
};

template <typename... _Args>
using __decay_with_tuple_specialization_t = typename __decay_with_tuple_specialization<_Args...>::type;

} // namespace __internal
} // namespace std::__onedpl

namespace std
{
template <size_t _Idx, typename... _Tp>
constexpr ::std::tuple_element_t<_Idx, __onedpl::__internal::tuple<_Tp...>>&
get(__onedpl::__internal::tuple<_Tp...>& __a)
{
    return __a.template get<_Idx>();
}

template <size_t _Idx, typename... _Tp>
constexpr ::std::tuple_element_t<_Idx, __onedpl::__internal::tuple<_Tp...>> const&
get(const __onedpl::__internal::tuple<_Tp...>& __a)
{
    return __a.template get<_Idx>();
}
template <size_t _Idx, typename... _Tp>
constexpr ::std::tuple_element_t<_Idx, __onedpl::__internal::tuple<_Tp...>>&&
get(__onedpl::__internal::tuple<_Tp...>&& __a)
{
    return ::std::move(__a).template get<_Idx>();
}

template <size_t _Idx, typename... _Tp>
constexpr ::std::tuple_element_t<_Idx, __onedpl::__internal::tuple<_Tp...>> const&&
get(const __onedpl::__internal::tuple<_Tp...>&& __a)
{
    return ::std::move(__a).template get<_Idx>();
}

// To enable __onedpl::zip_iterator to satisfy the requirements for the std::input_iterator concept in C++20,
// we must provide a basic_common_reference specialization for our internal tuple implementation. std::basic_common_reference
// is introduced in __cpp_lib_concepts, so we must ensure this feature is present.
#if _ONEDPL_CPP20_CONCEPTS_PRESENT
template <typename... _TTypes, typename... _UTypes, template <typename> typename _TQual,
          template <typename> typename _UQual>
struct basic_common_reference<__onedpl::__internal::tuple<_TTypes...>, __onedpl::__internal::tuple<_UTypes...>,
                              _TQual, _UQual>
{
    using type = __onedpl::__internal::tuple<::std::common_reference_t<_TQual<_TTypes>, _UQual<_UTypes>>...>;
};
#endif
} // namespace std

#endif // _ONEDPL_TUPLE_IMPL_H
