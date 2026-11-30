/* A simple allocation cache.  -*- C++ -*-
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

#ifndef _ALLOC_CACHE_H
#define _ALLOC_CACHE_H

#include <atomic>
#include <utility>
#include <memory>

#include <cassert>
#include <cerrno>
#include <cstddef>

#include <pthread.h>

#include "cxx-utils.h"


template<typename E = void>
struct alloc_cache
{
  alloc_cache () = default;

  /* A single cached allocation.  All fields immutable.  */
  struct node
  {
    node (const node &) = delete;
    node &operator= (const node &) = delete;
    node (node &&) = delete;
    node &operator= (node &&) = delete;

    E *allocation;

    void
    release ()
    { pthread_mutex_unlock (&lock); }

    ~node()
    { pthread_mutex_destroy (&lock); }

  private:
    node (E *allocation, std::size_t size)
      : allocation {allocation}, size {size}
    {}

    /* When taken, someone is using this node, and we can't.  */
    pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
    size_t size = 0;

    node *next = nullptr;

    friend struct alloc_cache;
  };

  /* It may be useful to implement one or more of these at some point.  Not
     now, though.  */
  alloc_cache (const alloc_cache &) = delete;
  alloc_cache &operator= (const alloc_cache &) = delete;
  alloc_cache (alloc_cache &&) = delete;
  alloc_cache &operator= (alloc_cache &&) = delete;

  std::atomic<node *> head = nullptr;

  /* Could be made better by breaking it up into buckets eventually.  Our
     current allocation pattern is such that most accesses are likely to only
     ever use the smallest practical allocation, so there isn't much gain in
     implementing buckets currently.

     Currently, as it is used, this cache will likely be of size O(T) where T
     is the max number of concurrently executing kernels during the lifetime of
     the process.  I suspect this value is low, so even with a single bucket,
     it is likely fast enough to search through.  */

  /* Search through cache, looking for a non-taken node of large enough to fit
     DESIRED_SIZE bytes.  Returns NULL if no such node exists.  */
  node *
  try_find (std::size_t desired_size)
  {
    for (auto node = head.load (std::memory_order_relaxed);
	 node;
	 node = node->next)
      {
	if (node->size < desired_size)
	  continue;

	int ret;
	if ((ret = pthread_mutex_trylock (&node->lock)) == EBUSY)
	  continue;
	assert (ret == 0);

	/* It worked!  We found a node that's large enough and free.  */
	return node;
      }

    return NULL;
  }

  /* Add a new node for allocation ALLOCATION of SIZE bytes into the cache.
     The new node is acquired on return.  */
  node *
  add_taken_node (E *allocation, std::size_t size)
  {
    auto new_node_ = std::malloc (sizeof (node));

    if (!new_node_)
      return nullptr;

    auto new_node = new (new_node_) node (allocation, size);
    pthread_mutex_lock (&new_node->lock);

    /* Place it on the top of the stack.  */
    node *top = head.load (std::memory_order_acquire);

    do new_node->next = top;
    while (!head.compare_exchange_weak (top, new_node,
					std::memory_order_acq_rel,
					std::memory_order_acquire));

    return new_node;
  }

  template<typename FreeFn>
  void
  clear_nodes (FreeFn free_fn) noexcept
  {
    for (auto node = head.exchange (nullptr, std::memory_order_acq_rel);
	 node;)
      {
	auto curr = node;
	node = node->next;

	free_fn (curr->allocation);
	std::destroy_at (curr);
	std::free (curr);
      }
  }
};

#endif /* _ALLOC_CACHE_H  */
