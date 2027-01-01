// Copyright (C) 2019-2027 Free Software Foundation, Inc.
//
// This file is part of the GNU ISO C++ Library.  This library is free
// software; you can redistribute it and/or modify it under the
// terms of the GNU General Public License as published by the
// Free Software Foundation; either version 3, or (at your option)
// any later version.

// This library is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.

// You should have received a copy of the GNU General Public License along
// with this library; see the file COPYING3.  If not see
// <http://www.gnu.org/licenses/>.

// { dg-do compile { target c++20 } }

#include <memory>

int i = 0;
static_assert( std::pointer_traits<int*>::pointer_to(i) == &i );

struct X { } x;
static_assert( std::pointer_traits<X*>::pointer_to(x) == &x );

template<typename T>
struct Ptr
{
  T* value;

  constexpr static Ptr
  pointer_to(T& t) { return Ptr{&t}; }

  friend bool operator==(Ptr, Ptr) = default;
};

static_assert( std::pointer_traits<Ptr<int>>::pointer_to(i) == Ptr<int>{&i} );
static_assert( std::pointer_traits<Ptr<X>>::pointer_to(x) == Ptr<X>{&x} );
