/* -*- C++ -*- helpers.
   Copyright (C) 2026 Free Software Foundation, Inc.

   This file is part of the GNU Offloading and Multi Processing Library
   (libgomp).

   Libgomp is free software; you can redistribute it and/or modify it
   under the terms of the GNU General Public License as published by
   the Free Software Foundation; either version 3, or (at your option)
   any later version.

   Libgomp is distributed in the hope that it will be useful, but WITHOUT ANY
   WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
   FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
   more details.

   Under Section 7 of GPL version 3, you are granted additional
   permissions described in the GCC Runtime Library Exception, version
   3.1, as published by the Free Software Foundation.

   You should have received a copy of the GNU General Public License and
   a copy of the GCC Runtime Library Exception along with this program;
   see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see
   <http://www.gnu.org/licenses/>.  */

#ifndef GOMP_CXX_UTILS_H
#define GOMP_CXX_UTILS_H

#include "config.h"

#include <utility>
#include <memory>
#include <type_traits>
#include <cstddef>

/* Forward decls, from libgomp{,-plugin}.h.  */
extern "C"
{
  extern void *gomp_malloc (size_t) __attribute__((malloc));
  extern void *gomp_malloc_cleared (size_t) __attribute__((malloc));
  extern void *gomp_realloc (void *, size_t);
  extern void *gomp_aligned_alloc (size_t, size_t)
    __attribute__((malloc, alloc_size (2)));
  extern void *GOMP_PLUGIN_malloc (size_t) __attribute__((malloc));
  extern void *GOMP_PLUGIN_malloc_cleared (size_t) __attribute__ ((malloc));
  extern void *GOMP_PLUGIN_realloc (void *, size_t);
}

namespace
/* Needs to be included in plugins too, so we have to do this logic by
   hand.  */
#ifdef HAVE_ATTRIBUTE_VISIBILITY
[[gnu::visibility("hidden")]]
#endif
__gomp
{
  /* Execute Fn at destruction time.  */
  template<typename Fn>
  struct finally
  {
    finally (Fn f)
      : f {std::move (f)}
    {}

    ~finally ()
    { f (); }

    /* Immobilize.  */
    finally (const finally &) = delete;
    finally (finally &&) = delete;
    finally &operator= (const finally &) = delete;
    finally &operator= (finally &&) = delete;
  private:
    Fn f;
  };

  /* Return size required to hold NELEMs of T, or NELEM if T=void.  */
  template<typename T>
  constexpr inline std::size_t
  array_alloc_size (std::size_t nelem)
  {
    if constexpr (std::is_void_v<T>)
      return nelem;
    else
      /* TODO(arsen): overflow check.  */
      return nelem * sizeof (T);
  }

  /* Delete and free X, an array of N elements.  */
  constexpr inline void
  delete_ (auto *x, std::size_t n = 1)
  {
    for (; n > 0; n--)
      std::destroy_at (x + (n - 1));
    std::free (x);
  }

  template<typename T>
  constexpr inline std::size_t
  type_alignment ()
  {
    if constexpr (std::is_void_v<T>)
      return 0;
    else
      return alignof (T);
  }

#ifdef _LIBGOMP_IN_PLUGIN
/* Hide all these definitions in a new namespace in plugins, so that the
   definition of gomp::alloc etc. does not depend on the
   _LIBGOMP_IN_PLUGIN macro.  This is technically required because, per
   the ODR, each definition of a template entity must consist of the same
   sequence of tokens.  Thus, gomp::alloc must be the same in plugins and in
   libgomp proper.  */
inline namespace plugin
{
#endif /* _LIBGOMP_IN_PLUGIN */

  /* Allocate properly-aligned uninitialized storage for N elements of size
     T.  */
  template<typename T>
  inline T *
  alloc_uninitialized (std::size_t n = 1)
  {
    auto sz = array_alloc_size<T> (n);
    if constexpr (type_alignment<T> () <= alignof(std::max_align_t))
      {
#ifdef _LIBGOMP_IN_PLUGIN
	return reinterpret_cast<T *> (GOMP_PLUGIN_malloc (sz));
#else
	return reinterpret_cast<T *> (gomp_malloc (sz));
#endif
      }
    else
      {
#ifdef _LIBGOMP_IN_PLUGIN
	/* TODO(arsen): There's no GOMP_PLUGIN_aligned_alloc yet.  */
	static_assert (false,
		       "Cannot use aligned allocation in plugins (yet)");
#else
	return reinterpret_cast<T *> (gomp_aligned_alloc (alignof (T), sz));
#endif
      }
  }

  /* Allocate *uninitialized* memory of a certain type, for an array of size
     N.  */
  template<typename T>
  requires std::is_void_v<T>
    || std::is_implicit_lifetime_v<T>
  inline T *
  alloc (std::size_t n = 1)
  { return alloc_uninitialized<T> (n); }

  /* Reallocate P such that its new size is sufficient for NEW_SZ elements of
     type T.  If that size is greater than the current size of P, then the
     newly allocated memory is uninitialized.  */
  template<typename T>
  requires std::is_void_v<T>
    || (std::is_implicit_lifetime_v<T>
	/* Requisite but insufficient condition.  */
	&& std::is_trivially_copyable_v<T>)
  inline T *
  realloc (T *p, std::size_t new_sz)
  {
    static_assert (alignof (T) <= alignof(std::max_align_t),
		   "T requires higher alignment than we provide");
    auto sz = array_alloc_size<T> (new_sz);
    auto p_ = reinterpret_cast<void *> (p);
#ifdef _LIBGOMP_IN_PLUGIN
    return reinterpret_cast<T *> (GOMP_PLUGIN_realloc (p_, sz));
#else
    return reinterpret_cast<T *> (gomp_realloc (p_, sz));
#endif
  }

  /* Allocate zero-initialized memory of a certain type, for an array of size
     N.  */
  template<typename T>
  requires std::is_implicit_lifetime_v<T>
  inline T *
  alloc_cleared (std::size_t n = 1)
  {
    static_assert (alignof (T) <= alignof(std::max_align_t),
		   "T requires higher alignment than we provide");
    auto sz = array_alloc_size<T> (n);
#ifdef _LIBGOMP_IN_PLUGIN
    return reinterpret_cast<T *> (GOMP_PLUGIN_malloc_cleared (sz));
#else
    return reinterpret_cast<T *> (gomp_malloc_cleared (sz));
#endif
  }

  /* A 'new' that uses the right gomp malloc.  */
  template<typename T, typename... Args>
  requires (!std::is_unbounded_array_v<T>)
  inline T *
  new_ (Args&&... args)
  {
    auto alloc = static_cast<void *> (alloc_uninitialized<T> ());
    if constexpr (std::is_array_v<T>)
      {
	static_assert (sizeof...(args) == 0, "Array-new cannot take args");
	return new (alloc) T[1] ();
      }
    else
      return new (alloc) T (std::forward<Args> (args)...);
  }

  /* A 'new' that uses the right gomp malloc.  */
  template<typename T, typename... Args,
	   typename Elem = std::remove_extent_t<T>>
  requires std::is_unbounded_array_v<T>
    && std::is_default_constructible_v<Elem>
  inline Elem *
  new_ (std::size_t nelem)
  {
    auto alloc = alloc_uninitialized<Elem> (nelem);
    std::uninitialized_default_construct_n (alloc, nelem);
    return alloc;
  }

#ifdef _LIBGOMP_IN_PLUGIN
} /* inline namespace plugin */
#endif /* _LIBGOMP_IN_PLUGIN */
} /* namespace __gomp */

#endif /* GOMP_CXX_UTILS_H */
