/* Copyright (C) 2026 Free Software Foundation, Inc.  -*- C++ -*-
   Contributed by Jan Kraus <kraus@itc.rwth-aachen.de>.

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

#ifndef OMPT_H
#define OMPT_H

// TODO: change to something configurable
#define OMPT_HAVE_WEAK_ATTRIBUTE 1
#define OMPT_HAVE_PSAPI 0
#ifdef __unix__
#define GOMP_OS_UNIX 1
#else
#define GOMP_OS_UNIX 0
#endif



#if GOMP_OS_UNIX
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include <dlfcn.h>
#endif

#ifdef __cplusplus
#define _OMPT_EXTERN extern "C"
#else
#define _OMPT_EXTERN
#endif

#include "libgomp.h"

namespace attribute_hidden __gomp { namespace ompt
{
  extern bool active;
  /* True iff OMPT is enabled and a tool is loaded.  */
  inline bool
  active_p ()
  {
#if LIBGOMP_OMPT_SUPPORT
    return active;
#else
    return false;
#endif
  }

  /* Given TEAM, return a pointer to its parallel_data if OMPT is enabled, or
     nullptr otherwise.  Useful to compute args for emit_ callbacks.  */
  inline ompt_data_t *
  team_parallel_data (gomp_team *team)
  {
    return team->ompt.with ([] (auto i)
    {
      return &i->parallel_data;
    });
  }

  /* Given TASK, return its task_data if OMPT is enabled, or nullptr
     otherwise.  Useful to compute args for emit_ callbacks.  */
  inline ompt_data_t *
  task_data (gomp_task *task)
  {
    return task->ompt.with ([] (auto i)
    {
      return &i->task_data;
    });
  }

  /* Given THREAD, return its thread_data if OMPT is enabled, or nullptr
     otherwise.  Useful to compute args for emit_ callbacks.  */
  inline ompt_data_t *
  thread_data (struct gomp_thread *thr = gomp_thread ())
  {
    return thr->ompt.with ([] (auto i)
    {
      return &i->thread_data;
    });
  }

  /* Given THR, return its stored return_address if OMPT is enabled, or
     nullptr otherwise.  Useful to compute args for emit_ callbacks.  */
  inline void *
  thread_return_address (struct gomp_thread *thr)
  {
    return thr->ompt.with ([] (auto i)
    {
      return i->return_address;
    });
  }

  /* Given TEAM, return its master_return_address if OMPT is enabled, or
     nullptr otherwise.  Useful to compute args for emit_ callbacks.  */
  inline void *
  team_master_return_address (struct gomp_team *team)
  {
    return team->ompt.with ([] (auto i)
    {
      return i->master_return_address;
    });
  }

  /* Return the ompt_team_s pointer for the current team.  */
#if !LIBGOMP_OMPT_SUPPORT
  [[gnu::error ("Cannot call unless OMPT enabled; guard the call")]]
  ompt_team_s *cur_team_info (struct gomp_thread *thr = gomp_thread ());
#else // LIBGOMP_OMPT_SUPPORT
  inline ompt_team_s *
  cur_team_info (struct gomp_thread *thr = gomp_thread ())
  {
    return (thr->ts.team
	    ? &thr->ts.team->ompt.get ()
	    : &thr->ompt->initial_team_info);
  }
#endif

  inline ompt_data_t *
  cur_team_parallel_data (struct gomp_thread *thr = gomp_thread ())
  {
    if constexpr (OMPT_ENABLED)
      if (active_p ())
	return &cur_team_info (thr)->parallel_data;

    return nullptr;
  }

  /* RAII helper.  Sets frame pointer on construction and clears it on
     destruction.  */
  struct [[nodiscard]] set_frame_ptr_scope
  {
    set_frame_ptr_scope () noexcept
      : frame_data {nullptr}
    {}

    set_frame_ptr_scope (ompt_data_t *frame_data,
			 void *frame_ptr_value = __builtin_frame_address (0))
      noexcept
      : frame_data {frame_data}
    {
      if (frame_data)
	frame_data->ptr = frame_ptr_value;
    }

    ~set_frame_ptr_scope () noexcept
    {
      if (frame_data)
	frame_data->ptr = nullptr;
    }

    set_frame_ptr_scope (const set_frame_ptr_scope &) = delete;
    set_frame_ptr_scope &operator =(const set_frame_ptr_scope &) = delete;
    set_frame_ptr_scope (set_frame_ptr_scope &&o) = delete;
    set_frame_ptr_scope &operator= (set_frame_ptr_scope &&o) = delete;

  private:
    ompt_data_t *frame_data;
  };

  /* Convenience helper for the above.  Return a set_frame_ptr_scope for
     enter_frame.  */
  inline auto
  task_set_enter_frame_in_scope (struct gomp_task *task,
				 void *fptr_val = __builtin_frame_address (0))
  {
    if (!task)
      return set_frame_ptr_scope {};

    return task->ompt.with ([&] (auto i)
    {
      return (__gomp::ompt::set_frame_ptr_scope
	      (&i->frame.enter_frame, fptr_val));
    });
  }

  /* Convenience helper for the above.  Return a set_frame_ptr_scope for
     exit_frame.  */
  inline auto
  task_set_exit_frame_in_scope (struct gomp_task *task,
				void *fptr_val = __builtin_frame_address (0))
  {
    if (!task)
      return set_frame_ptr_scope {};

    return task->ompt.with ([&] (auto i)
    {
      return (__gomp::ompt::set_frame_ptr_scope
	      (&i->frame.exit_frame, fptr_val));
    });
  }

  inline void
  task_set_enter_frame_ptr (struct gomp_task *task,
			    void *frame_addr = __builtin_frame_address (0))
  {
    if (!task)
      return;
    task->ompt.with ([&] (auto i)
    {
      i->frame.enter_frame.ptr = frame_addr;
    });
  }

  inline void
  task_set_exit_frame_ptr (struct gomp_task *task,
			   void *frame_addr = __builtin_frame_address (0))
  {
    if (!task)
      return;
    task->ompt.with ([&] (auto i)
    {
      i->frame.exit_frame.ptr = frame_addr;
    });
  }

  /* Store return address into THR, or the current thread if !THR.  */
  inline void
  thread_set_return_address (struct gomp_thread *thread = nullptr,
			     void *return_addr = __builtin_return_address (0))
  {
    if (!__gomp::ompt::active_p ())
      return;
    if (!thread)
      thread = gomp_thread ();
    if (!thread)
      return;
    thread->ompt.with ([&] (auto i)
    {
      i->return_address = return_addr;
    });
  }

  /* Clear return address in THR, or the current thread if !THR.  */
  inline void
  thread_clear_return_address (struct gomp_thread *thread = nullptr)
  { thread_set_return_address (thread, nullptr); }

  /* TODO(arsen): deduplicate.  */

  /* RAII helper.  Set/clear return address in thread.  */
  struct [[nodiscard]] set_return_addr_scope
  {
    set_return_addr_scope (struct gomp_thread *thr = nullptr,
			   void *ra_value = __builtin_return_address (0))
      noexcept
      : thread {nullptr}
    {
      if (!__gomp::ompt::active_p ())
	return;

      thread = thr;
      if (!thread)
	thread = gomp_thread ();
      if (!thread)
	return;
      thread->ompt.with ([&] (auto i)
      {
	prev_value = i->return_address;
	i->return_address = ra_value;
      });
    }

    ~set_return_addr_scope () noexcept
    {
      if (!thread)
	return;
      thread->ompt.with ([&] (auto i)
      {
	i->return_address = prev_value;
      });
    }

    set_return_addr_scope (const set_return_addr_scope &) = delete;
    set_return_addr_scope &operator =(const set_return_addr_scope &) = delete;
    set_return_addr_scope (set_return_addr_scope &&o) = delete;
    set_return_addr_scope &operator= (set_return_addr_scope &&o) = delete;

  private:
    struct gomp_thread *thread;
    void *prev_value = nullptr;
  };

  /* RAII helper.  Set/clear target_region flag in scope.  */
  struct [[nodiscard]] set_target_region_scope
  {
    set_target_region_scope (struct gomp_thread *thr = nullptr,
			     bool target_region = true)
      noexcept
      : thread {nullptr}
    {
      if (!__gomp::ompt::active_p ())
	return;

      thread = thr;
      if (!thread)
	thread = gomp_thread ();
      if (!thread)
	return;
      thread->ompt.with ([&] (auto i)
      {
	prev_value = i->target_region;
	i->target_region = target_region;
      });
    }

    ~set_target_region_scope () noexcept
    {
      if (!thread)
	return;
      thread->ompt.with ([&] (auto i)
      {
	i->target_region = prev_value;
      });
    }

    set_target_region_scope (const set_target_region_scope &) = delete;
    set_target_region_scope &operator =(const set_target_region_scope &) = delete;
    set_target_region_scope (set_target_region_scope &&o) = delete;
    set_target_region_scope &operator= (set_target_region_scope &&o) = delete;

  private:
    struct gomp_thread *thread;
    bool prev_value = false;
  };

  /* Given gomp_schedule_type, return ompt_work_t.  */
  inline ompt_work_t
  gomp_work_type (gomp_schedule_type sched)
  {
    switch (sched & ~GFS_MONOTONIC)
      {
      case GFS_STATIC:
	return ompt_work_loop_static;
      case GFS_DYNAMIC:
	return ompt_work_loop_dynamic;
      case GFS_GUIDED:
	return ompt_work_loop_guided;
      case GFS_SECTIONS:
	return ompt_work_sections;
      default:
	return ompt_work_loop_other;
      }
  }

  inline ompt_task_flag_t
  task_type_details (gomp_task *task)
  {
    return static_cast<ompt_task_flag_t>
      (((task->kind == GOMP_TASK_UNDEFERRED) * ompt_task_undeferred)
       | (task->final_task * ompt_task_final)
       | (task->untied * ompt_task_untied));
  }
}} /* namespace gomp::ompt */

#ifdef __cplusplus
extern "C" {
#endif

attribute_hidden void gomp_ompt_init (void);
attribute_hidden void gomp_ompt_fini (void);

#if LIBGOMP_OMPT_SUPPORT

/*****************************************************************************
 * forward declarations
 ****************************************************************************/

/// Entrypoint used by libomptarget to register callbacks in libomp, if not
/// done already

struct ompt_team_s *__ompt_get_teaminfo(int depth, int *size);

ompt_data_t *__ompt_get_task_data();

ompt_data_t *__ompt_get_target_task_data();

struct ompt_task_s *__ompt_get_task_info_object(int depth);

int __ompt_get_parallel_info_internal (int ancestor_level,
				       ompt_data_t **parallel_data,
				       int *team_size);

int __ompt_get_task_info_internal (int ancestor_level, int *type,
				   ompt_data_t **task_data,
				   ompt_frame_t **task_frame,
				   ompt_data_t **parallel_data,
				   int *thread_num);


static inline void
gomp_init_ompt_team (struct ompt_team_s* team)
{
  if (!__gomp::ompt::active_p ())
    return;

  if (team == NULL)
    {
      struct gomp_thread* thr = gomp_thread ();

      if (thr == NULL || thr->ts.team == NULL)
	return;

      team = &thr->ts.team->ompt.get ();
    }

  team->parallel_data = ompt_data_none;
  team->master_return_address = NULL;
  team->parent_info = NULL;
  team->work_kind = ompt_work_t {};
}

static inline void
gomp_init_ompt_thread(struct ompt_thread_s* thread){
  if (!__gomp::ompt::active_p ())
    return;

  if (thread == NULL)
    {
      struct gomp_thread* thr = gomp_thread ();
      if (thr == NULL)
	return;
      thread = &thr->ompt.get ();
    }

  thread->thread_data.ptr = NULL;
  thread->target_region = false;
  thread->target_task_data = NULL;
  thread->target_data.ptr = NULL;
  thread->host_op_id = 0;
  thread->return_address = NULL;
  thread->state = ompt_state_undefined;
  thread->wait_id = 0;
  thread->ompt_task_yielded = 0;
  thread->parallel_flags = 0;
  thread->curr_device = nullptr;
  gomp_init_ompt_team (&thread->initial_team_info);
}
#endif /* OMPT_SUPPORT */

#ifdef __cplusplus
}
#endif

#define _ompt_tokenpaste_helper(x, y) x##y
#define _ompt_tokenpaste(x, y) _ompt_tokenpaste_helper(x, y)
#define ompt_event_implementation_status(e) _ompt_tokenpaste(e, _implemented)

/*----------------------------------------------------------------------------
 | Specify whether an event may occur or not, and whether event callbacks
 | never, sometimes, or always occur.
 |
 | The values for these constants are defined in section 6.1.2 of
 | the OMPT TR. They are exposed to tools through ompt_set_callback.
 +--------------------------------------------------------------------------*/

#define ompt_event_UNIMPLEMENTED ompt_set_never
#define ompt_event_MAY_CONVENIENT ompt_set_sometimes
#define ompt_event_MAY_ALWAYS ompt_set_always

#if _LIBGOMP_OMPT_OPTIONAL
#define ompt_event_MAY_ALWAYS_OPTIONAL ompt_event_MAY_ALWAYS
#else
#define ompt_event_MAY_ALWAYS_OPTIONAL ompt_event_UNIMPLEMENTED
#endif

/*----------------------------------------------------------------------------
 | Mandatory Events
 +--------------------------------------------------------------------------*/

#define ompt_callback_thread_begin_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_thread_end_implemented ompt_event_MAY_ALWAYS

#define ompt_callback_parallel_begin_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_parallel_end_implemented ompt_event_MAY_ALWAYS

#define ompt_callback_task_create_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_task_schedule_implemented ompt_event_MAY_ALWAYS

#define ompt_callback_implicit_task_implemented ompt_event_MAY_ALWAYS

#define ompt_callback_target_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_target_emi_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_target_data_op_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_target_data_op_emi_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_target_submit_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_target_submit_emi_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_control_tool_implemented ompt_event_MAY_ALWAYS

#define ompt_callback_device_initialize_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_device_finalize_implemented ompt_event_MAY_ALWAYS

#define ompt_callback_device_load_implemented ompt_event_MAY_ALWAYS
#define ompt_callback_device_unload_implemented ompt_event_MAY_ALWAYS

/*----------------------------------------------------------------------------
 | Optional Events
 +--------------------------------------------------------------------------*/

#define ompt_callback_sync_region_wait_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_mutex_released_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_dependences_implemented ompt_event_MAY_ALWAYS_OPTIONAL
#define ompt_callback_task_dependence_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_work_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_masked_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_target_map_implemented ompt_event_UNIMPLEMENTED
#define ompt_callback_target_map_emi_implemented ompt_event_UNIMPLEMENTED

#define ompt_callback_sync_region_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_lock_init_implemented ompt_event_MAY_ALWAYS_OPTIONAL
#define ompt_callback_lock_destroy_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_mutex_acquire_implemented ompt_event_MAY_ALWAYS_OPTIONAL
#define ompt_callback_mutex_acquired_implemented ompt_event_MAY_ALWAYS_OPTIONAL
#define ompt_callback_nest_lock_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_flush_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_cancel_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_reduction_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_dispatch_implemented ompt_event_MAY_ALWAYS_OPTIONAL

#define ompt_callback_error_implemented ompt_event_MAY_ALWAYS_OPTIONAL

/* Provide ompt.h helpers.  */
#include "ompt-emit-stubs.h"

#endif
