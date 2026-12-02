/* OMPT callback dispatch functions.  -*- C++ -*-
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

/* DO NOT EDIT THIS HEADER, EDIT THE CORRESPONDING .yml OR .h.j2 INSTEAD!  */

#ifndef LIBGOMP_OMPT_CALLBACK_DISPATCH_H
#define LIBGOMP_OMPT_CALLBACK_DISPATCH_H

#include <atomic>
#include <cassert>
#include <cstdint>
#include <utility>

#include "libgomp.h"
#include "omp-tools.h"
#include "omp.h"
#include "ompt.h"

namespace attribute_hidden __gomp { namespace ompt
{
  /* True iff we should emit trace records instead of callbacks.  */
  constexpr bool DO_TRACING =
#ifdef LIBGOMP_OFFLOADED_ONLY
    true
#else
    false
#endif
    ;

  /* Actual callback functions for each callback.  Host-only, and only
     modifiable during tool initialization.  */
  struct callback_functions
  {
    ompt_callback_cancel_t cancel = nullptr;
    ompt_callback_dependences_t dependences = nullptr;
    ompt_callback_device_finalize_t device_finalize = nullptr;
    ompt_callback_device_initialize_t device_initialize = nullptr;
    ompt_callback_device_load_t device_load = nullptr;
    ompt_callback_device_unload_t device_unload = nullptr;
    ompt_callback_dispatch_t dispatch = nullptr;
    ompt_callback_error_t error = nullptr;
    ompt_callback_flush_t flush = nullptr;
    ompt_callback_implicit_task_t implicit_task = nullptr;
    ompt_callback_mutex_t lock_destroy = nullptr;
    ompt_callback_mutex_acquire_t lock_init = nullptr;
    ompt_callback_masked_t masked = nullptr;
    ompt_callback_mutex_t mutex_acquired = nullptr;
    ompt_callback_mutex_acquire_t mutex_acquire = nullptr;
    ompt_callback_mutex_t mutex_released = nullptr;
    ompt_callback_nest_lock_t nest_lock = nullptr;
    ompt_callback_parallel_begin_t parallel_begin = nullptr;
    ompt_callback_parallel_end_t parallel_end = nullptr;
    ompt_callback_sync_region_t reduction = nullptr;
    ompt_callback_sync_region_t sync_region = nullptr;
    ompt_callback_sync_region_t sync_region_wait = nullptr;
    ompt_callback_task_create_t task_create = nullptr;
    ompt_callback_task_dependence_t task_dependence = nullptr;
    ompt_callback_task_schedule_t task_schedule = nullptr;
    ompt_callback_thread_begin_t thread_begin = nullptr;
    ompt_callback_thread_end_t thread_end = nullptr;
    ompt_callback_work_t work = nullptr;
    ompt_callback_target_data_op_emi_t target_data_op_emi = nullptr;
    /* As above, for older versions of OpenMP.  */
    ompt_callback_target_data_op_t target_data_op = nullptr;
    ompt_callback_target_emi_t target_emi = nullptr;
    /* As above, for older versions of OpenMP.  */
    ompt_callback_target_t target = nullptr;
    ompt_callback_target_map_emi_t target_map_emi = nullptr;
    /* As above, for older versions of OpenMP.  */
    ompt_callback_target_map_t target_map = nullptr;
    ompt_callback_target_submit_emi_t target_submit_emi = nullptr;
    /* As above, for older versions of OpenMP.  */
    ompt_callback_target_submit_t target_submit = nullptr;
    ompt_callback_control_tool_t control_tool = nullptr;
    /* Set callback for CALLBACK to CBFUN.  Returns true iff CALLBACK is
       known and was set.  */
    bool
    set_callback (ompt_callbacks_t callback, ompt_callback_t cbfun)
    {
      switch (callback)
	{
	case ompt_callback_cancel:
	  this->cancel = reinterpret_cast<ompt_callback_cancel_t> (cbfun);
	  return true;
	case ompt_callback_dependences:
	  this->dependences = reinterpret_cast<ompt_callback_dependences_t> (cbfun);
	  return true;
	case ompt_callback_device_finalize:
	  this->device_finalize = reinterpret_cast<ompt_callback_device_finalize_t> (cbfun);
	  return true;
	case ompt_callback_device_initialize:
	  this->device_initialize = reinterpret_cast<ompt_callback_device_initialize_t> (cbfun);
	  return true;
	case ompt_callback_device_load:
	  this->device_load = reinterpret_cast<ompt_callback_device_load_t> (cbfun);
	  return true;
	case ompt_callback_device_unload:
	  this->device_unload = reinterpret_cast<ompt_callback_device_unload_t> (cbfun);
	  return true;
	case ompt_callback_dispatch:
	  this->dispatch = reinterpret_cast<ompt_callback_dispatch_t> (cbfun);
	  return true;
	case ompt_callback_error:
	  this->error = reinterpret_cast<ompt_callback_error_t> (cbfun);
	  return true;
	case ompt_callback_flush:
	  this->flush = reinterpret_cast<ompt_callback_flush_t> (cbfun);
	  return true;
	case ompt_callback_implicit_task:
	  this->implicit_task = reinterpret_cast<ompt_callback_implicit_task_t> (cbfun);
	  return true;
	case ompt_callback_lock_destroy:
	  this->lock_destroy = reinterpret_cast<ompt_callback_mutex_t> (cbfun);
	  return true;
	case ompt_callback_lock_init:
	  this->lock_init = reinterpret_cast<ompt_callback_mutex_acquire_t> (cbfun);
	  return true;
	case ompt_callback_masked:
	  this->masked = reinterpret_cast<ompt_callback_masked_t> (cbfun);
	  return true;
	case ompt_callback_mutex_acquired:
	  this->mutex_acquired = reinterpret_cast<ompt_callback_mutex_t> (cbfun);
	  return true;
	case ompt_callback_mutex_acquire:
	  this->mutex_acquire = reinterpret_cast<ompt_callback_mutex_acquire_t> (cbfun);
	  return true;
	case ompt_callback_mutex_released:
	  this->mutex_released = reinterpret_cast<ompt_callback_mutex_t> (cbfun);
	  return true;
	case ompt_callback_nest_lock:
	  this->nest_lock = reinterpret_cast<ompt_callback_nest_lock_t> (cbfun);
	  return true;
	case ompt_callback_parallel_begin:
	  this->parallel_begin = reinterpret_cast<ompt_callback_parallel_begin_t> (cbfun);
	  return true;
	case ompt_callback_parallel_end:
	  this->parallel_end = reinterpret_cast<ompt_callback_parallel_end_t> (cbfun);
	  return true;
	case ompt_callback_reduction:
	  this->reduction = reinterpret_cast<ompt_callback_sync_region_t> (cbfun);
	  return true;
	case ompt_callback_sync_region:
	  this->sync_region = reinterpret_cast<ompt_callback_sync_region_t> (cbfun);
	  return true;
	case ompt_callback_sync_region_wait:
	  this->sync_region_wait = reinterpret_cast<ompt_callback_sync_region_t> (cbfun);
	  return true;
	case ompt_callback_task_create:
	  this->task_create = reinterpret_cast<ompt_callback_task_create_t> (cbfun);
	  return true;
	case ompt_callback_task_dependence:
	  this->task_dependence = reinterpret_cast<ompt_callback_task_dependence_t> (cbfun);
	  return true;
	case ompt_callback_task_schedule:
	  this->task_schedule = reinterpret_cast<ompt_callback_task_schedule_t> (cbfun);
	  return true;
	case ompt_callback_thread_begin:
	  this->thread_begin = reinterpret_cast<ompt_callback_thread_begin_t> (cbfun);
	  return true;
	case ompt_callback_thread_end:
	  this->thread_end = reinterpret_cast<ompt_callback_thread_end_t> (cbfun);
	  return true;
	case ompt_callback_work:
	  this->work = reinterpret_cast<ompt_callback_work_t> (cbfun);
	  return true;
	case ompt_callback_target_data_op_emi:
	  this->target_data_op_emi = reinterpret_cast<ompt_callback_target_data_op_emi_t> (cbfun);
	  return true;
	case ompt_callback_target_data_op:
	  this->target_data_op = reinterpret_cast<ompt_callback_target_data_op_t> (cbfun);
	  this->target_data_op_emi = nullptr;
	  return true;
	case ompt_callback_target_emi:
	  this->target_emi = reinterpret_cast<ompt_callback_target_emi_t> (cbfun);
	  return true;
	case ompt_callback_target:
	  this->target = reinterpret_cast<ompt_callback_target_t> (cbfun);
	  this->target_emi = nullptr;
	  return true;
	case ompt_callback_target_map_emi:
	  this->target_map_emi = reinterpret_cast<ompt_callback_target_map_emi_t> (cbfun);
	  return true;
	case ompt_callback_target_map:
	  this->target_map = reinterpret_cast<ompt_callback_target_map_t> (cbfun);
	  this->target_map_emi = nullptr;
	  return true;
	case ompt_callback_target_submit_emi:
	  this->target_submit_emi = reinterpret_cast<ompt_callback_target_submit_emi_t> (cbfun);
	  return true;
	case ompt_callback_target_submit:
	  this->target_submit = reinterpret_cast<ompt_callback_target_submit_t> (cbfun);
	  this->target_submit_emi = nullptr;
	  return true;
	case ompt_callback_control_tool:
	  this->control_tool = reinterpret_cast<ompt_callback_control_tool_t> (cbfun);
	  return true;
	default:
	  return false;
	}
    }

    /* Return current callback for CALLBACK, or nullptr if none or invalid.  */
    ompt_callback_t
    get_callback_for (ompt_callbacks_t callback)
    {
      switch (callback)
	{
	case ompt_callback_cancel:
	  return reinterpret_cast<ompt_callback_t> (this->cancel);
	case ompt_callback_dependences:
	  return reinterpret_cast<ompt_callback_t> (this->dependences);
	case ompt_callback_device_finalize:
	  return reinterpret_cast<ompt_callback_t> (this->device_finalize);
	case ompt_callback_device_initialize:
	  return reinterpret_cast<ompt_callback_t> (this->device_initialize);
	case ompt_callback_device_load:
	  return reinterpret_cast<ompt_callback_t> (this->device_load);
	case ompt_callback_device_unload:
	  return reinterpret_cast<ompt_callback_t> (this->device_unload);
	case ompt_callback_dispatch:
	  return reinterpret_cast<ompt_callback_t> (this->dispatch);
	case ompt_callback_error:
	  return reinterpret_cast<ompt_callback_t> (this->error);
	case ompt_callback_flush:
	  return reinterpret_cast<ompt_callback_t> (this->flush);
	case ompt_callback_implicit_task:
	  return reinterpret_cast<ompt_callback_t> (this->implicit_task);
	case ompt_callback_lock_destroy:
	  return reinterpret_cast<ompt_callback_t> (this->lock_destroy);
	case ompt_callback_lock_init:
	  return reinterpret_cast<ompt_callback_t> (this->lock_init);
	case ompt_callback_masked:
	  return reinterpret_cast<ompt_callback_t> (this->masked);
	case ompt_callback_mutex_acquired:
	  return reinterpret_cast<ompt_callback_t> (this->mutex_acquired);
	case ompt_callback_mutex_acquire:
	  return reinterpret_cast<ompt_callback_t> (this->mutex_acquire);
	case ompt_callback_mutex_released:
	  return reinterpret_cast<ompt_callback_t> (this->mutex_released);
	case ompt_callback_nest_lock:
	  return reinterpret_cast<ompt_callback_t> (this->nest_lock);
	case ompt_callback_parallel_begin:
	  return reinterpret_cast<ompt_callback_t> (this->parallel_begin);
	case ompt_callback_parallel_end:
	  return reinterpret_cast<ompt_callback_t> (this->parallel_end);
	case ompt_callback_reduction:
	  return reinterpret_cast<ompt_callback_t> (this->reduction);
	case ompt_callback_sync_region:
	  return reinterpret_cast<ompt_callback_t> (this->sync_region);
	case ompt_callback_sync_region_wait:
	  return reinterpret_cast<ompt_callback_t> (this->sync_region_wait);
	case ompt_callback_task_create:
	  return reinterpret_cast<ompt_callback_t> (this->task_create);
	case ompt_callback_task_dependence:
	  return reinterpret_cast<ompt_callback_t> (this->task_dependence);
	case ompt_callback_task_schedule:
	  return reinterpret_cast<ompt_callback_t> (this->task_schedule);
	case ompt_callback_thread_begin:
	  return reinterpret_cast<ompt_callback_t> (this->thread_begin);
	case ompt_callback_thread_end:
	  return reinterpret_cast<ompt_callback_t> (this->thread_end);
	case ompt_callback_work:
	  return reinterpret_cast<ompt_callback_t> (this->work);
	case ompt_callback_target_data_op_emi:
	  return reinterpret_cast<ompt_callback_t> (this->target_data_op_emi);
	case ompt_callback_target_emi:
	  return reinterpret_cast<ompt_callback_t> (this->target_emi);
	case ompt_callback_target_map_emi:
	  return reinterpret_cast<ompt_callback_t> (this->target_map_emi);
	case ompt_callback_target_submit_emi:
	  return reinterpret_cast<ompt_callback_t> (this->target_submit_emi);
	case ompt_callback_control_tool:
	  return reinterpret_cast<ompt_callback_t> (this->control_tool);
	default:
	  return nullptr;
	}
    }
  };

  /* State of the selector events.  Like callback_functions, only on the host
     and only modifiable during tool init.  */
  struct selector_state
  {
    /* Selector for implicit_task. */
    std::uint64_t selected_implicit_task = 0;
    bool
    implicit_task_selected_p (int selection) const
    {
      auto desired_bit = std::uint64_t (selection);
      return (selected_implicit_task & desired_bit) == desired_bit;
    }

    void
    implicit_task_select (int selection)
    {
      auto desired_bit = std::uint64_t (selection);
      selected_implicit_task |= desired_bit;
    }

    void
    implicit_task_deselect (int selection)
    {
      // TODO(arsen): needs to match *exact* selected flags, not just any flag.
      auto desired_bit = std::uint64_t (selection);
      selected_implicit_task &= ~desired_bit;
    }
    /* Selector for lock_destroy. */
    std::uint64_t selected_lock_destroy = 0;
    bool
    lock_destroy_selected_p (ompt_mutex_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_lock_destroy & desired_bit) == desired_bit;
    }

    void
    lock_destroy_select (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_lock_destroy |= desired_bit;
    }

    void
    lock_destroy_deselect (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_lock_destroy &= ~desired_bit;
    }
    /* Selector for lock_init. */
    std::uint64_t selected_lock_init = 0;
    bool
    lock_init_selected_p (ompt_mutex_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_lock_init & desired_bit) == desired_bit;
    }

    void
    lock_init_select (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_lock_init |= desired_bit;
    }

    void
    lock_init_deselect (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_lock_init &= ~desired_bit;
    }
    /* Selector for mutex_acquired. */
    std::uint64_t selected_mutex_acquired = 0;
    bool
    mutex_acquired_selected_p (ompt_mutex_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_mutex_acquired & desired_bit) == desired_bit;
    }

    void
    mutex_acquired_select (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_mutex_acquired |= desired_bit;
    }

    void
    mutex_acquired_deselect (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_mutex_acquired &= ~desired_bit;
    }
    /* Selector for mutex_acquire. */
    std::uint64_t selected_mutex_acquire = 0;
    bool
    mutex_acquire_selected_p (ompt_mutex_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_mutex_acquire & desired_bit) == desired_bit;
    }

    void
    mutex_acquire_select (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_mutex_acquire |= desired_bit;
    }

    void
    mutex_acquire_deselect (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_mutex_acquire &= ~desired_bit;
    }
    /* Selector for mutex_released. */
    std::uint64_t selected_mutex_released = 0;
    bool
    mutex_released_selected_p (ompt_mutex_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_mutex_released & desired_bit) == desired_bit;
    }

    void
    mutex_released_select (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_mutex_released |= desired_bit;
    }

    void
    mutex_released_deselect (ompt_mutex_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_mutex_released &= ~desired_bit;
    }
    /* Selector for parallel_begin. */
    std::uint64_t selected_parallel_begin = 0;
    bool
    parallel_begin_selected_p (int selection) const
    {
      auto desired_bit = std::uint64_t (selection);
      return (selected_parallel_begin & desired_bit) == desired_bit;
    }

    void
    parallel_begin_select (int selection)
    {
      auto desired_bit = std::uint64_t (selection);
      selected_parallel_begin |= desired_bit;
    }

    void
    parallel_begin_deselect (int selection)
    {
      // TODO(arsen): needs to match *exact* selected flags, not just any flag.
      auto desired_bit = std::uint64_t (selection);
      selected_parallel_begin &= ~desired_bit;
    }
    /* Selector for parallel_end. */
    std::uint64_t selected_parallel_end = 0;
    bool
    parallel_end_selected_p (int selection) const
    {
      auto desired_bit = std::uint64_t (selection);
      return (selected_parallel_end & desired_bit) == desired_bit;
    }

    void
    parallel_end_select (int selection)
    {
      auto desired_bit = std::uint64_t (selection);
      selected_parallel_end |= desired_bit;
    }

    void
    parallel_end_deselect (int selection)
    {
      // TODO(arsen): needs to match *exact* selected flags, not just any flag.
      auto desired_bit = std::uint64_t (selection);
      selected_parallel_end &= ~desired_bit;
    }
    /* Selector for reduction. */
    std::uint64_t selected_reduction = 0;
    bool
    reduction_selected_p (ompt_sync_region_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_reduction & desired_bit) == desired_bit;
    }

    void
    reduction_select (ompt_sync_region_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_reduction |= desired_bit;
    }

    void
    reduction_deselect (ompt_sync_region_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_reduction &= ~desired_bit;
    }
    /* Selector for sync_region. */
    std::uint64_t selected_sync_region = 0;
    bool
    sync_region_selected_p (ompt_sync_region_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_sync_region & desired_bit) == desired_bit;
    }

    void
    sync_region_select (ompt_sync_region_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_sync_region |= desired_bit;
    }

    void
    sync_region_deselect (ompt_sync_region_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_sync_region &= ~desired_bit;
    }
    /* Selector for sync_region_wait. */
    std::uint64_t selected_sync_region_wait = 0;
    bool
    sync_region_wait_selected_p (ompt_sync_region_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_sync_region_wait & desired_bit) == desired_bit;
    }

    void
    sync_region_wait_select (ompt_sync_region_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_sync_region_wait |= desired_bit;
    }

    void
    sync_region_wait_deselect (ompt_sync_region_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_sync_region_wait &= ~desired_bit;
    }
    /* Selector for work. */
    std::uint64_t selected_work = 0;
    bool
    work_selected_p (ompt_work_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_work & desired_bit) == desired_bit;
    }

    void
    work_select (ompt_work_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_work |= desired_bit;
    }

    void
    work_deselect (ompt_work_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_work &= ~desired_bit;
    }
    /* Selector for target_data_op_emi. */
    std::uint64_t selected_target_data_op_emi = 0;

    std::uint64_t selected_target_data_op_emi_impl_specific = 0;

    bool
    target_data_op_emi_selected_p (ompt_target_data_op_t selection) const
    {
      auto gen_select = selection & ~ompt_target_data_implementation_specific;
      auto desired_bit = UINT64_C (1) << (gen_select - 1);
      if (selection & ompt_target_data_implementation_specific)
	return ((selected_target_data_op_emi_impl_specific & desired_bit)
		== desired_bit);
      else
	return (selected_target_data_op_emi & desired_bit) == desired_bit;
    }

    void
    target_data_op_emi_select (ompt_target_data_op_t selection)
    {
      auto gen_select = selection & ~ompt_target_data_implementation_specific;
      auto desired_bit = UINT64_C (1) << (gen_select - 1);
      if (selection & ompt_target_data_implementation_specific)
	selected_target_data_op_emi_impl_specific |= desired_bit;
      else
	selected_target_data_op_emi |= desired_bit;
    }

    void
    target_data_op_emi_deselect (ompt_target_data_op_t selection)
    {
      auto gen_select = selection & ~ompt_target_data_implementation_specific;
      auto desired_bit = UINT64_C (1) << (gen_select - 1);
      if (selection & ompt_target_data_implementation_specific)
	selected_target_data_op_emi_impl_specific &= ~desired_bit;
      else
	selected_target_data_op_emi &= ~desired_bit;
    }
    /* Selector for target_emi. */
    std::uint64_t selected_target_emi = 0;
    bool
    target_emi_selected_p (ompt_target_t selection) const
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      return (selected_target_emi & desired_bit) == desired_bit;
    }

    void
    target_emi_select (ompt_target_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_target_emi |= desired_bit;
    }

    void
    target_emi_deselect (ompt_target_t selection)
    {
      auto desired_bit = UINT64_C (1) << (selection - 1);
      selected_target_emi &= ~desired_bit;
    }
    /* Helper function to handle (de)selecting any bit.  For implementing
       set_selective_callback.

       Returns true iff the CALLBACK was known.  */
    bool
    set_selective_callback (ompt_callbacks_t callback, uint64_t selection,
			    bool enabled)
    {
      switch (callback)
	{
	case ompt_callback_implicit_task:
	  if (enabled)
	    (this->implicit_task_select
	     (static_cast<int> (selection)));
	  else
	    (this->implicit_task_deselect
	     (static_cast<int> (selection)));
	  return true;
	case ompt_callback_lock_destroy:
	  if (enabled)
	    (this->lock_destroy_select
	     (static_cast<ompt_mutex_t> (selection)));
	  else
	    (this->lock_destroy_deselect
	     (static_cast<ompt_mutex_t> (selection)));
	  return true;
	case ompt_callback_lock_init:
	  if (enabled)
	    (this->lock_init_select
	     (static_cast<ompt_mutex_t> (selection)));
	  else
	    (this->lock_init_deselect
	     (static_cast<ompt_mutex_t> (selection)));
	  return true;
	case ompt_callback_mutex_acquired:
	  if (enabled)
	    (this->mutex_acquired_select
	     (static_cast<ompt_mutex_t> (selection)));
	  else
	    (this->mutex_acquired_deselect
	     (static_cast<ompt_mutex_t> (selection)));
	  return true;
	case ompt_callback_mutex_acquire:
	  if (enabled)
	    (this->mutex_acquire_select
	     (static_cast<ompt_mutex_t> (selection)));
	  else
	    (this->mutex_acquire_deselect
	     (static_cast<ompt_mutex_t> (selection)));
	  return true;
	case ompt_callback_mutex_released:
	  if (enabled)
	    (this->mutex_released_select
	     (static_cast<ompt_mutex_t> (selection)));
	  else
	    (this->mutex_released_deselect
	     (static_cast<ompt_mutex_t> (selection)));
	  return true;
	case ompt_callback_parallel_begin:
	  if (enabled)
	    (this->parallel_begin_select
	     (static_cast<int> (selection)));
	  else
	    (this->parallel_begin_deselect
	     (static_cast<int> (selection)));
	  return true;
	case ompt_callback_parallel_end:
	  if (enabled)
	    (this->parallel_end_select
	     (static_cast<int> (selection)));
	  else
	    (this->parallel_end_deselect
	     (static_cast<int> (selection)));
	  return true;
	case ompt_callback_reduction:
	  if (enabled)
	    (this->reduction_select
	     (static_cast<ompt_sync_region_t> (selection)));
	  else
	    (this->reduction_deselect
	     (static_cast<ompt_sync_region_t> (selection)));
	  return true;
	case ompt_callback_sync_region:
	  if (enabled)
	    (this->sync_region_select
	     (static_cast<ompt_sync_region_t> (selection)));
	  else
	    (this->sync_region_deselect
	     (static_cast<ompt_sync_region_t> (selection)));
	  return true;
	case ompt_callback_sync_region_wait:
	  if (enabled)
	    (this->sync_region_wait_select
	     (static_cast<ompt_sync_region_t> (selection)));
	  else
	    (this->sync_region_wait_deselect
	     (static_cast<ompt_sync_region_t> (selection)));
	  return true;
	case ompt_callback_work:
	  if (enabled)
	    (this->work_select
	     (static_cast<ompt_work_t> (selection)));
	  else
	    (this->work_deselect
	     (static_cast<ompt_work_t> (selection)));
	  return true;
	case ompt_callback_target_data_op_emi:
	  if (enabled)
	    (this->target_data_op_emi_select
	     (static_cast<ompt_target_data_op_t> (selection)));
	  else
	    (this->target_data_op_emi_deselect
	     (static_cast<ompt_target_data_op_t> (selection)));
	  return true;
	case ompt_callback_target_emi:
	  if (enabled)
	    (this->target_emi_select
	     (static_cast<ompt_target_t> (selection)));
	  else
	    (this->target_emi_deselect
	     (static_cast<ompt_target_t> (selection)));
	  return true;
	default:
	  return false;
	}
    }

    /* Helper function to handle (de)selecting all bits for a selector.  For
       implementing set_callback (which needs to set/clear all bits).

       Returns true iff the CALLBACK was known.  */
    bool
    set_all_selective_callback (ompt_callbacks_t callback, bool enabled)
    {
      switch (callback)
	{
	case ompt_callback_implicit_task:
	  selected_implicit_task = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_lock_destroy:
	  selected_lock_destroy = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_lock_init:
	  selected_lock_init = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_mutex_acquired:
	  selected_mutex_acquired = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_mutex_acquire:
	  selected_mutex_acquire = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_mutex_released:
	  selected_mutex_released = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_parallel_begin:
	  selected_parallel_begin = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_parallel_end:
	  selected_parallel_end = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_reduction:
	  selected_reduction = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_sync_region:
	  selected_sync_region = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_sync_region_wait:
	  selected_sync_region_wait = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_work:
	  selected_work = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_target_data_op_emi:
	  selected_target_data_op_emi = enabled * ~UINT64_C (0);
	  return true;
	case ompt_callback_target_emi:
	  selected_target_emi = enabled * ~UINT64_C (0);
	  return true;
	default:
	  return false;
	}
    }
  };

#ifndef LIBGOMP_OFFLOADED_ONLY
  inline selector_state &
  get_selector_state ()
  {
    extern selector_state sel_stubs;
    return sel_stubs;
  }

  inline callback_functions &
  get_callback_functions ()
  {
    extern callback_functions cb_funs;
    return cb_funs;
  }
#else
  callback_functions &get_callback_functions ();
  selector_state &get_selector_state ();
#endif

  /* TODO(arsen): an ID generator exists already.  */
  inline std::atomic<ompt_id_t> id_generator = 0;
  inline ompt_id_t assign_id ()
  { return id_generator.fetch_add (1, std::memory_order_relaxed) + 1; }

  /* Store a unique ID into DATA, if not a null pointer, and no ID is stored
     there.  TODO(arsen): check if this even needs to be atomic.  */
  inline void
  try_assign_id (ompt_data_t *data)
  {
    if (!data)
      return;

    /* Using __atomic because the actual ompt_data_t storage is not
       _Atomic/std::atomic.  */
    uint64_t old_id;
    __atomic_load (&data->value, &old_id, __ATOMIC_RELAXED);
    if (old_id)
      /* ID already set.  */
      return;
    uint64_t new_id = assign_id ();
    __atomic_compare_exchange (&data->value, &old_id, &new_id, false,
			       __ATOMIC_RELAXED, __ATOMIC_RELAXED);
  }

  /* Return task ID for TASK, or ompt_id_none if !TASK.  */
  inline ompt_id_t
  get_gomp_task_id (const gomp_task *task)
  {
    if (!task)
      return ompt_id_none;

    return task->ompt.with ([] (auto i)
    {
      return i->task_data.value;
    });
  }

  /* Return ID stored in DATA, or ompt_id_none if !DATA.  */
  inline ompt_id_t
  get_id_from_data (const ompt_data_t *data)
  { return data ? data->value : ompt_id_none; }

  namespace args
  {
    template<typename T>
    struct required_field
    {
      T v;

      constexpr
      required_field (T v)
	: v (std::move (v))
      {}
    };
  } /* namespace args */

  namespace args
  {
    struct cancel_args
    {
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      required_field<int> flags;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_cancel (args::cancel_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().cancel;
	if (!cb)
	  return;

	cb (
	    a.task_data,
	    a.flags.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct dependences_args
    {
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      required_field<const ompt_dependence_t*> deps;
      required_field<int> ndeps;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_dependences (args::dependences_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().dependences;
	if (!cb)
	  return;

	cb (
	    a.task_data,
	    a.deps.v,
	    a.ndeps.v
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct device_finalize_args
    {
      required_field<int> device_num;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_device_finalize (args::device_finalize_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().device_finalize;
	if (!cb)
	  return;

	cb (
	    a.device_num.v
	   );
      }
  }
  namespace args
  {
    struct device_initialize_args
    {
      required_field<int> device_num;
      required_field<const char*> type;
      required_field<ompt_device_t*> device;
      required_field<ompt_function_lookup_t> lookup;
      required_field<const char*> documentation;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_device_initialize (args::device_initialize_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().device_initialize;
	if (!cb)
	  return;

	cb (
	    a.device_num.v,
	    a.type.v,
	    a.device.v,
	    a.lookup.v,
	    a.documentation.v
	   );
      }
  }
  namespace args
  {
    struct device_load_args
    {
      required_field<int> device_num;
      required_field<const char*> filename;
      required_field<int64_t> offset_in_file;
      required_field<void*> vma_in_file;
      required_field<size_t> bytes;
      required_field<void*> host_addr;
      required_field<void*> device_addr;
      required_field<uint64_t> module_id;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_device_load (args::device_load_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().device_load;
	if (!cb)
	  return;

	cb (
	    a.device_num.v,
	    a.filename.v,
	    a.offset_in_file.v,
	    a.vma_in_file.v,
	    a.bytes.v,
	    a.host_addr.v,
	    a.device_addr.v,
	    a.module_id.v
	   );
      }
  }
  namespace args
  {
    struct device_unload_args
    {
      required_field<int> device_num;
      required_field<uint64_t> module_id;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_device_unload (args::device_unload_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().device_unload;
	if (!cb)
	  return;

	cb (
	    a.device_num.v,
	    a.module_id.v
	   );
      }
  }
  namespace args
  {
    struct dispatch_args
    {
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      required_field<ompt_dispatch_t> kind;
      required_field<ompt_data_t> instance;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_dispatch (args::dispatch_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().dispatch;
	if (!cb)
	  return;

	cb (
	    a.parallel_data,
	    a.task_data,
	    a.kind.v,
	    a.instance.v
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct error_args
    {
      required_field<ompt_severity_t> severity;
      required_field<const char*> message;
      required_field<size_t> length;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_error (args::error_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().error;
	if (!cb)
	  return;

	cb (
	    a.severity.v,
	    a.message.v,
	    a.length.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct flush_args
    {
      ompt_data_t* thread_data = ompt::thread_data ();
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_flush (args::flush_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().flush;
	if (!cb)
	  return;

	cb (
	    a.thread_data,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct implicit_task_args
    {
      required_field<ompt_scope_endpoint_t> endpoint;
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      required_field<unsigned int> actual_parallelism;
      required_field<unsigned int> index;
      required_field<int> flags;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_implicit_task (args::implicit_task_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().implicit_task;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .implicit_task_selected_p (a.flags.v))
	  return;
	cb (
	    a.endpoint.v,
	    a.parallel_data,
	    a.task_data,
	    a.actual_parallelism.v,
	    a.index.v,
	    a.flags.v
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct lock_destroy_args
    {
      required_field<ompt_mutex_t> kind;
      required_field<ompt_wait_id_t> wait_id;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_lock_destroy (args::lock_destroy_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().lock_destroy;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .lock_destroy_selected_p (a.kind.v))
	  return;
	cb (
	    a.kind.v,
	    a.wait_id.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct lock_init_args
    {
      required_field<ompt_mutex_t> kind;
      required_field<unsigned int> hint;
      required_field<unsigned int> impl;
      required_field<ompt_wait_id_t> wait_id;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_lock_init (args::lock_init_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().lock_init;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .lock_init_selected_p (a.kind.v))
	  return;
	cb (
	    a.kind.v,
	    a.hint.v,
	    a.impl.v,
	    a.wait_id.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct masked_args
    {
      required_field<ompt_scope_endpoint_t> endpoint;
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_masked (args::masked_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().masked;
	if (!cb)
	  return;

	cb (
	    a.endpoint.v,
	    a.parallel_data,
	    a.task_data,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct mutex_acquired_args
    {
      required_field<ompt_mutex_t> kind;
      required_field<ompt_wait_id_t> wait_id;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_mutex_acquired (args::mutex_acquired_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().mutex_acquired;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .mutex_acquired_selected_p (a.kind.v))
	  return;
	cb (
	    a.kind.v,
	    a.wait_id.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct mutex_acquire_args
    {
      required_field<ompt_mutex_t> kind;
      required_field<unsigned int> hint;
      required_field<unsigned int> impl;
      required_field<ompt_wait_id_t> wait_id;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_mutex_acquire (args::mutex_acquire_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().mutex_acquire;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .mutex_acquire_selected_p (a.kind.v))
	  return;
	cb (
	    a.kind.v,
	    a.hint.v,
	    a.impl.v,
	    a.wait_id.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct mutex_released_args
    {
      required_field<ompt_mutex_t> kind;
      required_field<ompt_wait_id_t> wait_id;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_mutex_released (args::mutex_released_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().mutex_released;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .mutex_released_selected_p (a.kind.v))
	  return;
	cb (
	    a.kind.v,
	    a.wait_id.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct nest_lock_args
    {
      required_field<ompt_scope_endpoint_t> endpoint;
      required_field<ompt_wait_id_t> wait_id;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_nest_lock (args::nest_lock_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().nest_lock;
	if (!cb)
	  return;

	cb (
	    a.endpoint.v,
	    a.wait_id.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct parallel_begin_args
    {
      required_field<gomp_task*> encountering_task;
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      required_field<unsigned int> requested_parallelism;
      required_field<int> flags;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_parallel_begin (args::parallel_begin_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().parallel_begin;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .parallel_begin_selected_p (a.flags.v))
	  return;
	cb (
	    (a.encountering_task.v)->ompt.with ([] (auto i){ return &i->task_data; }),
	    (a.encountering_task.v)->ompt.with ([] (auto i){ return &i->frame; }),
	    a.parallel_data,
	    a.requested_parallelism.v,
	    a.flags.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct parallel_end_args
    {
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      required_field<gomp_task*> encountering_task;
      required_field<int> flags;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_parallel_end (args::parallel_end_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().parallel_end;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .parallel_end_selected_p (a.flags.v))
	  return;
	cb (
	    a.parallel_data,
	    (a.encountering_task.v)->ompt.with ([] (auto i){ return &i->task_data; }),
	    a.flags.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct reduction_args
    {
      required_field<ompt_sync_region_t> kind;
      required_field<ompt_scope_endpoint_t> endpoint;
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_reduction (args::reduction_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().reduction;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .reduction_selected_p (a.kind.v))
	  return;
	cb (
	    a.kind.v,
	    a.endpoint.v,
	    a.parallel_data,
	    a.task_data,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct sync_region_args
    {
      required_field<ompt_sync_region_t> kind;
      required_field<ompt_scope_endpoint_t> endpoint;
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_sync_region (args::sync_region_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().sync_region;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .sync_region_selected_p (a.kind.v))
	  return;
	cb (
	    a.kind.v,
	    a.endpoint.v,
	    a.parallel_data,
	    a.task_data,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct sync_region_wait_args
    {
      required_field<ompt_sync_region_t> kind;
      required_field<ompt_scope_endpoint_t> endpoint;
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_sync_region_wait (args::sync_region_wait_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().sync_region_wait;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .sync_region_wait_selected_p (a.kind.v))
	  return;
	cb (
	    a.kind.v,
	    a.endpoint.v,
	    a.parallel_data,
	    a.task_data,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct task_create_args
    {
      required_field<gomp_task*> encountering_task;
      required_field<ompt_data_t*> new_task_data;
      required_field<int> flags;
      required_field<int> has_dependences;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_task_create (args::task_create_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().task_create;
	if (!cb)
	  return;

	cb (
	    (a.encountering_task.v)->ompt.with ([] (auto i){ return &i->task_data; }),
	    (a.encountering_task.v)->ompt.with ([] (auto i){ return &i->frame; }),
	    a.new_task_data.v,
	    a.flags.v,
	    a.has_dependences.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct task_dependence_args
    {
      required_field<ompt_data_t*> src_task_data;
      required_field<ompt_data_t*> sink_task_data;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_task_dependence (args::task_dependence_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().task_dependence;
	if (!cb)
	  return;

	cb (
	    a.src_task_data.v,
	    a.sink_task_data.v
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct task_schedule_args
    {
      required_field<ompt_data_t*> prior_task_data;
      required_field<ompt_task_status_t> prior_task_status;
      required_field<ompt_data_t*> next_task_data;
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_task_schedule (args::task_schedule_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().task_schedule;
	if (!cb)
	  return;

	cb (
	    a.prior_task_data.v,
	    a.prior_task_status.v,
	    a.next_task_data.v
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct thread_begin_args
    {
      required_field<ompt_thread_t> thread_type;
      ompt_data_t* thread_data = ompt::thread_data ();
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_thread_begin (args::thread_begin_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().thread_begin;
	if (!cb)
	  return;

	cb (
	    a.thread_type.v,
	    a.thread_data
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  namespace args
  {
    struct thread_end_args
    {
      ompt_data_t* thread_data = ompt::thread_data ();
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_thread_end (args::thread_end_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().thread_end;
	if (!cb)
	  return;

	cb (
	    a.thread_data
	   );
      }
  }
  namespace args
  {
    struct work_args
    {
      required_field<ompt_work_t> work_type;
      required_field<ompt_scope_endpoint_t> endpoint;
      ompt_data_t* parallel_data = cur_team_parallel_data ();
      ompt_data_t* task_data = ompt::task_data (gomp_thread ()->task);
      required_field<uint64_t> count;
      const void* codeptr_ra = __builtin_return_address (0);
    };
  } /* namespace args */

  [[gnu::always_inline]] inline void
  emit_work (args::work_args a)
  {
    if constexpr (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Host.  */
	auto cb = get_callback_functions ().work;
	if (!cb)
	  return;

	/* Check whether the selector argument matches our selection.  */
	if (!get_selector_state ()
	    .work_selected_p (a.work_type.v))
	  return;
	cb (
	    a.work_type.v,
	    a.endpoint.v,
	    a.parallel_data,
	    a.task_data,
	    a.count.v,
	    a.codeptr_ra
	   );
      }
    else
      /* No tracing support yet.  */;
  }
  /* The _emi callbacks are implemented separately, since each is slightly
     special in its own way.  In particular, most of them write traces on the
     host.

     We don't bother marking them always_inline since call overhead on the host
     is not significant, and these never fire on the device.  */

  /* For paired _emi target callbacks, i.e. target_data_op_emi and
     target_submit_emi, carries the data necessary for emitting the end
     callback that was collected on the start callback.  That's currently the
     operation start time. */
  struct emi_pair_data
  {
    ompt_device_time_t start_time;
  };

  /* Handle emitting a target_data_op_emi or target_data_op, for the start of
     an operation.  ENDPOINT most be begin or beginend.  In the latter case, do
     not call emit_target_data_op_emi_end.  */
  inline emi_pair_data
  emit_target_data_op_emi_begin (ompt_scope_endpoint_t endpoint,
				 ompt_data_t *target_task_data,
				 ompt_data_t *target_data,
				 ompt_id_t *host_op_id,
				 /* Selector.  */
				 ompt_target_data_op_t optype,
				 void *src_addr,
				 int src_device_num,
				 void *dest_addr,
				 int dest_device_num,
				 size_t bytes,
				 const void *codeptr_ra)
  {
    assert (endpoint == ompt_scope_begin || endpoint == ompt_scope_beginend);
    if constexpr (OMPT_ENABLED)
      {
	auto start_time = /* TODO device time */ 0U;
	auto id_assigned = false;
	auto &cbs = get_callback_functions ();

	/* First, try target_data_op_emi, which will let the tool assign an ID.
	   If deselected, we'll need to assign the ID.

	   If target_data_op_emi is not present at all, but target_data_op is,
	   we can't consult the selector, and we need to always assign the ID
	   ourselves. */

	if (auto cb = cbs.target_data_op_emi)
	  {
	    if (get_selector_state ().target_data_op_emi_selected_p (optype))
	      {
		cb (endpoint,
		    target_task_data,
		    target_data,
		    host_op_id,
		    optype,
		    src_addr,
		    src_device_num,
		    dest_addr,
		    dest_device_num,
		    bytes,
		    codeptr_ra);
		id_assigned = true;
	      }
	  }
	else if (auto cb = cbs.target_data_op)
	  {
	    *host_op_id = assign_id ();
	    id_assigned = true;

	    if (optype & ompt_target_data_implementation_specific)
	      /* This callback is not called for impl-specific ops.  */;
	    else if (optype == ompt_target_data_delete
		     || optype == ompt_target_data_delete_async
		     || optype == ompt_target_data_associate
		     || optype == ompt_target_data_disassociate)
	      /* These events on their begin(end) endpoints can be translated
		 into calls to the old callback.  */
	      cb (/* ???(arsen): I copied this out of the old
		     ompt_callback_target_data_op_emi_wrapper but I see no way
		     in which it is initialized if neither target or target_emi
		     are set.  */
		  target_data->value,
		  *host_op_id,
		  optype,
		  src_addr,
		  src_device_num,
		  dest_addr,
		  dest_device_num,
		  bytes,
		  codeptr_ra);
	  }

	if (!id_assigned)
	  *host_op_id = assign_id ();

	return {
	  .start_time = start_time,
	};
      }
    else
      return { 0 };
  }

  /* Handle emitting a target_data_op_emi or target_data_op, for the end of
     an operation.  */
  inline void
  emit_target_data_op_emi_end (emi_pair_data pair_data,
			       ompt_data_t *target_task_data,
			       ompt_data_t *target_data,
			       ompt_id_t *host_op_id,
			       /* Selector.  */
			       ompt_target_data_op_t optype,
			       void *src_addr,
			       int src_device_num,
			       void *dest_addr,
			       int dest_device_num,
			       size_t bytes,
			       const void *codeptr_ra)
  {
    if constexpr (OMPT_ENABLED)
      {
	auto &cbs = get_callback_functions ();
	if (auto cb = cbs.target_data_op_emi)
	  {
	    if (get_selector_state ().target_data_op_emi_selected_p (optype))
	      cb (ompt_scope_end,
		  target_task_data,
		  target_data,
		  host_op_id,
		  optype,
		  src_addr,
		  src_device_num,
		  dest_addr,
		  dest_device_num,
		  bytes,
		  codeptr_ra);

	    return;
	  }

	if (auto cb = cbs.target_data_op)
	  {
	    if (optype & ompt_target_data_implementation_specific)
	      /* This callback is not called for impl-specific ops.  */
	      return;

	    /* Translate to old names.  */
	    auto optype_compat = optype;
	    switch (optype)
	      {
	      case ompt_target_data_transfer:
	      case ompt_target_data_memset:
	      case ompt_target_data_transfer_rect:
		if (src_device_num == omp_initial_device && dest_device_num != omp_initial_device)
		  optype_compat = ompt_target_data_transfer_to_device;
		else
		  optype_compat = ompt_target_data_transfer_from_device;
		break;
	      case ompt_target_data_transfer_async:
	      case ompt_target_data_memset_async:
	      case ompt_target_data_transfer_rect_async:
		if (src_device_num == omp_initial_device && dest_device_num != omp_initial_device)
		  optype_compat = ompt_target_data_transfer_to_device_async;
		else
		  optype_compat = ompt_target_data_transfer_from_device_async;
		break;
	      default:
		break;
	      }

	    switch (optype_compat)
	      {
	      case ompt_target_data_alloc:
	      case ompt_target_data_alloc_async:
	      case ompt_target_data_transfer_to_device:
	      case ompt_target_data_transfer_to_device_async:
	      case ompt_target_data_transfer_from_device:
	      case ompt_target_data_transfer_from_device_async:
		cb (/* Same applies as above.  */
		    target_data->value,
		    *host_op_id,
		    optype_compat,
		    src_addr,
		    src_device_num,
		    dest_addr,
		    dest_device_num,
		    bytes,
		    codeptr_ra);
		break;
	      default:
		break;
	      }
	  }
      }
  }

  inline void
  emit_target_emi (/* Selector.  */
		   ompt_target_t kind,
		   ompt_scope_endpoint_t endpoint,
		   int device_num,
		   ompt_data_t *task_data,
		   ompt_data_t *target_task_data,
		   ompt_data_t *target_data,
		   const void *codeptr_ra)
  {
    if (!OMPT_ENABLED)
      /* Do nothing.  */;
    else if constexpr (!DO_TRACING)
      {
	/* Clear target data on begin.  */
	if (endpoint == ompt_scope_begin)
	  *target_data = ompt_data_none;

	auto &cbs = get_callback_functions ();
	if (auto cb = cbs.target_emi)
	  {
	    if (get_selector_state ().target_emi_selected_p (kind))
	      cb (kind,
		  endpoint,
		  device_num,
		  task_data,
		  target_task_data,
		  target_data,
		  codeptr_ra);
	    else
	      /* Fallback, assign value for ID.  N.B. if this is the end
		 endpoint, this call must have already happened for the start
		 endpoint, so an ID must already be assigned.  */
	      if (endpoint == ompt_scope_begin)
		target_data->value = assign_id ();
	  }
	else if (auto cb = cbs.target)
	  {
	    if (endpoint == ompt_scope_begin)
	      target_data->value = assign_id ();

	    cb (kind,
		endpoint,
		device_num,
		task_data,
		target_data->value,
		codeptr_ra);
	  }
	else if (endpoint == ompt_scope_begin)
	  /* Neither callback ran, so we need to assign an ID ourselves.  */
	  target_data->value = assign_id ();

	/* Clear target data on end, too.  */
	if (endpoint == ompt_scope_end)
	  *target_data = ompt_data_none;
      }

    /* Set target_region also.  */
    gomp_thread ()->set_in_target_region (endpoint == ompt_scope_begin);
  }

  inline void
  emit_target_map_emi (int dest_device_num,

		       ompt_data_t *target_data,
		       unsigned int nitems,
		       void **host_addr,
		       void **device_addr,
		       size_t *bytes,
		       unsigned int *mapping_flags,
		       const void *codeptr_ra)
  {
    if constexpr (OMPT_ENABLED)
      {
	auto &cbs = get_callback_functions ();
	if (auto cb = cbs.target_map_emi)
	  cb (target_data,
	      nitems,
	      host_addr,
	      device_addr,
	      bytes,
	      mapping_flags,
	      codeptr_ra);
	else if (auto cb = cbs.target_map)
	  cb (target_data->value,
	      nitems,
	      host_addr,
	      device_addr,
	      bytes,
	      mapping_flags,
	      codeptr_ra);
      }
  }

  struct target_submit_emi_pair_data
  {
    ompt_device_time_t start_time;

    ompt_data_t *target_data;
    ompt_id_t *host_op_id;
    unsigned int requested_num_teams;
    int dest_device_num;
  };

  /* Unlike all the other emit functions, never emits a trace record.  See
     trace_target_submit_emi below: it should be called on the device early to
     write the actual granted number of teams and so on.  */
  inline target_submit_emi_pair_data
  emit_target_submit_emi_begin (int dest_device_num,

				ompt_data_t *target_data,
				ompt_id_t *host_op_id,
				unsigned int requested_num_teams)
  {
    if constexpr (OMPT_ENABLED)
      {
	auto start_time = /* TODO device time */ 0U;
	auto &cbs = get_callback_functions ();
	if (auto cb = cbs.target_submit_emi)
	  cb (ompt_scope_begin, target_data, host_op_id, requested_num_teams);
	else
	  {
	    *host_op_id = assign_id ();
	    if (auto cb = cbs.target_submit)
	      cb (target_data->value,
		  *host_op_id,
		  requested_num_teams);
	  }

	return {
	  .start_time = start_time,
	  .target_data = target_data,
	  .host_op_id = host_op_id,
	  .requested_num_teams = requested_num_teams,
	  .dest_device_num = dest_device_num,
	};
      }
    else
      return { 0 };
  }

  inline void
  emit_target_submit_emi_end (const target_submit_emi_pair_data &pair_data,
			      unsigned int granted_num_teams)
  {
    if constexpr (OMPT_ENABLED)
      {
	auto &cbs = get_callback_functions ();
	if (auto cb = cbs.target_submit_emi)
	  cb (ompt_scope_end,
	      pair_data.target_data,
	      pair_data.host_op_id,
	      pair_data.requested_num_teams);
	else if (auto cb = cbs.target_submit)
	  cb (pair_data.target_data->value,
	      *pair_data.host_op_id,
	      pair_data.requested_num_teams);
      }
  }

}} /* namespace gomp::ompt */

#endif /* LIBGOMP_OMPT_CALLBACK_DISPATCH_H */

// Local Variables:
// buffer-read-only: t
// End:

