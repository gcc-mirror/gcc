/* Copyright (C) 2026 Free Software Foundation, Inc.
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


#include "ompt.h"
#include "libgomp.h"
#include "omp-tools.h"
#include "omp.h.in"
#include "ompt-emit-stubs.h"

/*****************************************************************************
 * system include files
 ****************************************************************************/

#include <assert.h>

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifndef LIBGOMP_OFFLOADED_ONLY
/*****************************************************************************
 * ompt include files
 ****************************************************************************/

#define OMPT_WEAK_ATTRIBUTE __attribute__((weak))

constexpr unsigned OMPT_THREAD_ID_BITS = 16;

//******************************************************************************
// private operations
//******************************************************************************

#define TOLOWER(c) ((((c) >= 'A') && ((c) <= 'Z')) ? ((c) + 'a' - 'A') : (c))
static bool
__ompt_str_match (char const *haystack, int len, char const *needle)
{
  int i;
  if (haystack == NULL || needle == NULL)
    return 0;

  for (i = 0; haystack[i] && needle[i]; ++i)
    if (TOLOWER (haystack[i]) != TOLOWER (needle[i]))
      return 0;

  return ((len > 0) ? i >= len : (!haystack[i] && (len || !needle[i])));
}
#undef TOLOWER

#define OMPT_STR_MATCH(haystack, needle) __ompt_str_match(haystack, 0, needle)

//----------------------------------------------------------
// traverse the team and task hierarchy
// note: __ompt_get_teaminfo and __ompt_get_task_info_object
//       traverse the hierarchy similarly and need to be
//       kept consistent
//----------------------------------------------------------

struct ompt_team_s *
__ompt_get_teaminfo (int depth, int *size)
{
  struct gomp_thread *thr = gomp_thread ();

  if (size)
    *size = 1;

  if (!thr)
    return NULL;

  struct gomp_team *team = thr->ts.team;
  struct gomp_team *prev_team = NULL;

  while (depth > 0 && team)
    {
      prev_team = team;
      team = team->prev_ts.team;
      depth--;
    }

  if (depth > 0)
    return NULL;

  if (size && team)
    *size = team->nthreads;

  if (team)
    return &team->ompt.get ();

  if (prev_team)
    return prev_team->ompt->parent_info;

  return &thr->ompt->initial_team_info;
}

struct ompt_task_s *
__ompt_get_task_info (int depth)
{
  struct ompt_task_s *info = NULL;
  struct gomp_thread *thr = gomp_thread ();

  if (thr)
    {
      struct gomp_task *taskdata = thr->task;
      while (depth > 0 && taskdata)
	{
	  taskdata = taskdata->parent;
	  depth--;
	}
      if (taskdata)
	info = &taskdata->ompt.get ();
    }

  return info;
}

struct ompt_task_s *
__ompt_get_scheduling_taskinfo (int depth)
{
  struct gomp_thread *thr = gomp_thread ();

  if (!thr)
    return nullptr;

  struct gomp_task *taskdata = thr->task;

  while (depth > 0 && taskdata)
    {
      taskdata = taskdata->ompt->scheduling_parent;
      depth--;
    }

  if (taskdata)
    return &taskdata->ompt.get ();

  return nullptr;
}

//******************************************************************************
// interface operations
//******************************************************************************
//----------------------------------------------------------
// initialization support
//----------------------------------------------------------

//void __ompt_force_initialization() { __kmp_serial_initialize(); }

//----------------------------------------------------------
// state support
//----------------------------------------------------------

#if 0
void __ompt_thread_assign_wait_id(void *variable) {
  kmp_info_t *ti = gomp_thread();

  if (ti)
    ti->th.ompt->wait_id = (ompt_wait_id_t)(uintptr_t)variable;
}

int __ompt_get_state_internal(ompt_wait_id_t *omp_wait_id) {
  kmp_info_t *ti = gomp_thread();

  if (ti) {
    if (omp_wait_id)
      *omp_wait_id = ti->th.ompt->wait_id;
    return ti->th.ompt->state;
  }
  return ompt_state_undefined;
}
#endif

//----------------------------------------------------------
// parallel region support
//----------------------------------------------------------

int
__ompt_get_parallel_info_internal (int ancestor_level,
				   ompt_data_t **parallel_data,
				   int *team_size)
{
  auto info = __ompt_get_teaminfo (ancestor_level, team_size);

  if (parallel_data)
    *parallel_data = info ? &(info->parallel_data) : NULL;

  return info ? 2 : 0;
}

//----------------------------------------------------------
// task support
//----------------------------------------------------------

int
__ompt_get_task_info_internal (int ancestor_level,
			       int *type,
			       ompt_data_t **task_data,
			       ompt_frame_t **task_frame,
			       ompt_data_t **parallel_data,
			       int *thread_num)
{
  if (ancestor_level < 0)
    return 0;

  // copied from __ompt_get_scheduling_taskinfo
  struct ompt_task_s *info = NULL;
  struct ompt_team_s *team_info = NULL;
  struct gomp_team *prev_team = NULL;
  struct gomp_thread *thr = gomp_thread();
//  int level = ancestor_level;

  if (!thr)
    return 0;

  struct gomp_task *taskdata = thr->task;
  struct gomp_team_state *team = &thr->ts;

  while (ancestor_level > 0 && taskdata)
    {
      ancestor_level--;

      // First try scheduling parent (for explicit task scheduling)...
      if (taskdata->ompt->scheduling_parent)
	taskdata = taskdata->ompt->scheduling_parent;
      else
	{
	  if (team->team == NULL)
	    break;

	  // ... then go for implicit tasks.
	  prev_team = team->team;
	  taskdata = taskdata->parent;
	  team = &team->team->prev_ts;
	}
    }

  if (ancestor_level > 0)
    return 0;

  if (taskdata)
    {
      info = &taskdata->ompt.get ();
      if (type)
	{
	  if (taskdata->parent)
	    *type = ((taskdata->kind == GOMP_TASK_IMPLICIT
		      ? ompt_task_implicit
		      : ompt_task_explicit)
		     | __gomp::ompt::task_type_details (taskdata));
	  else
	    *type = ompt_task_initial;
	}
    }

  if (team->team)
    team_info = &team->team->ompt.get ();
  else if (prev_team)
    team_info = prev_team->ompt->parent_info;
  else
    team_info = &thr->ompt->initial_team_info;

  if (task_data)
    *task_data = info ? &info->task_data : NULL;

  if (task_frame)
    // OpenMP spec asks for the scheduling task to be returned.
    *task_frame = info ? &info->frame : NULL;

  if (parallel_data)
    *parallel_data = team_info ? &(team_info->parallel_data) : NULL;

  if (thread_num)
    *thread_num = team->team_id;

  return info ? 2 : 0;
}

#if 0
int __ompt_get_task_memory_internal(void **addr, size_t *size, int blocknum) {
  *size = 0;
  if (blocknum != 0)
    return 0; // support only a single block

  kmp_info_t *thr = gomp_thread();
  if (!thr)
    return 0;

  kmp_taskdata_t *taskdata = thr->th.th_current_task;

  if (taskdata->td_flags.tasktype != TASK_EXPLICIT)
    return 0; // support only explicit task

  *addr = taskdata;
  *size = taskdata->td_size_alloc;
  return 0;
}
#endif

//----------------------------------------------------------
// misc
//----------------------------------------------------------

static uint64_t
__ompt_get_unique_id_internal ()
{
  static uint64_t thread = 1;
  static thread_local uint64_t ID = 0;
  if (ID == 0)
    {
      /* Allocate a thread ID.  */
      uint64_t new_thread = __sync_fetch_and_add(&thread, 1);
      ID = new_thread << (sizeof(uint64_t) * 8 - OMPT_THREAD_ID_BITS);
    }
  return ++ID;
}


/*****************************************************************************
 * macros
 ****************************************************************************/

#define ompt_get_callback_success 1
#define ompt_get_callback_failure 0

#define no_tool_present 0

#define OMPT_API_ROUTINE static

#ifndef OMPT_STR_MATCH
#define OMPT_STR_MATCH(haystack, needle) (!strcasecmp(haystack, needle))
#endif

// prints for an enabled OMP_TOOL_VERBOSE_INIT.
// In the future a prefix could be added in the first define, the second define
// omits the prefix to allow for continued lines. Example: "PREFIX: Start
// tool... Success." instead of "PREFIX: Start tool... PREFIX: Success."
#define OMPT_VERBOSE_INIT_PRINT(...)					\
  do									\
    if (verbose_init)							\
      fprintf(verbose_file, __VA_ARGS__);				\
  while (0)

#define OMPT_VERBOSE_INIT_CONTINUED_PRINT(...)				\
  do									\
    if (verbose_init)							\
      fprintf(verbose_file, __VA_ARGS__);				\
  while (0)

static FILE *verbose_file;
static int verbose_init;

/*****************************************************************************
 * types
 ****************************************************************************/

typedef struct {
  const char *state_name;
  ompt_state_t state_id;
} ompt_state_info_t;

typedef struct {
  const char *name;
  ompt_mutex_impl_t id;
} gomp_mutex_impl_info_t;

enum tool_setting_e {
  omp_tool_error,
  omp_tool_unset,
  omp_tool_disabled,
  omp_tool_enabled
};

/*****************************************************************************
 * global variables
 ****************************************************************************/

attribute_hidden
gomp_mutex_impl_info_t gomp_mutex_impl_info[] = {
#define gomp_mutex_impl_macro(name, id) {#name, name},
  FOREACH_OMPT_MUTEX_IMPL(gomp_mutex_impl_macro)
#undef gomp_mutex_impl_macro
};


static ompt_start_tool_result_t *ompt_start_tool_result = NULL;

#if GOMP_OS_WINDOWS
static HMODULE ompt_tool_module = NULL;
#define OMPT_DLCLOSE(Lib) FreeLibrary(Lib)
#else
static void *ompt_tool_module = NULL;
#define OMPT_DLCLOSE(Lib) dlclose(Lib)
#endif

/// Used to track the initializer and the finalizer provided by libomptarget
//static ompt_start_tool_result_t *libomptarget_ompt_result = NULL;

/*****************************************************************************
 * forward declarations
 ****************************************************************************/

static ompt_interface_fn_t ompt_fn_lookup (const char *s);

OMPT_API_ROUTINE ompt_data_t *gomp_ompt_get_thread_data (void);

/*****************************************************************************
 * initialization and finalization (private operations)
 ****************************************************************************/

typedef ompt_start_tool_result_t *(*ompt_start_tool_t)(unsigned int,
                                                       const char *);

#if GOMP_OS_DARWIN

// While Darwin supports weak symbols, the library that wishes to provide a new
// implementation has to link against this runtime which defeats the purpose
// of having tools that are agnostic of the underlying runtime implementation.
//
// Fortunately, the linker includes all symbols of an executable in the global
// symbol table by default so dlsym() even finds static implementations of
// ompt_start_tool. For this to work on Linux, -Wl,--export-dynamic needs to be
// passed when building the application which we don't want to rely on.

static ompt_start_tool_result_t *
ompt_tool_darwin (unsigned int omp_version,
		  const char *runtime_version)
{
  ompt_start_tool_result_t *ret = NULL;
  auto start_tool = (ompt_start_tool_t) dlsym(RTLD_DEFAULT, "ompt_start_tool");

  if (start_tool)
    ret = start_tool (omp_version, runtime_version);

  return ret;
}

#elif OMPT_HAVE_WEAK_ATTRIBUTE

// On Unix-like systems that support weak symbols the following implementation
// of ompt_start_tool() will be used in case no tool-supplied implementation of
// this function is present in the address space of a process.

_OMPT_EXTERN OMPT_WEAK_ATTRIBUTE
attribute_default_vis
ompt_start_tool_result_t *
ompt_start_tool (unsigned int omp_version, const char *runtime_version)
{
  ompt_start_tool_result_t *ret = NULL;
  // Search next symbol in the current address space. This can happen if the
  // runtime library is linked before the tool. Since glibc 2.2 strong symbols
  // don't override weak symbols that have been found before unless the user
  // sets the environment variable LD_DYNAMIC_WEAK.
  //ompt_start_tool_t default_tool =
  //    (ompt_start_tool_t)dlsym(RTLD_DEFAULT, "ompt_start_tool");
  //if (default_tool && default_tool != ompt_start_tool) {
  //  ret = default_tool(omp_version, runtime_version);
  //  if (ret)
  //    return ret;
  //}
  auto next_tool = (ompt_start_tool_t) dlsym(RTLD_NEXT, "ompt_start_tool");
  if (next_tool) //&& next_tool != default_tool)
    ret = next_tool (omp_version, runtime_version);
  return ret;
}

#elif OMPT_HAVE_PSAPI

// On Windows, the ompt_tool_windows function is used to find the
// ompt_start_tool symbol across all modules loaded by a process. If
// ompt_start_tool is found, ompt_start_tool's return value is used to
// initialize the tool. Otherwise, NULL is returned and OMPT won't be enabled.

#include <psapi.h>
#pragma comment(lib, "psapi.lib")

// The number of loaded modules to start enumeration with EnumProcessModules()
#define NUM_MODULES 128

static ompt_start_tool_result_t *
ompt_tool_windows (unsigned int omp_version, const char *runtime_version)
{
  int i;
  DWORD needed, new_size;
  HMODULE *modules;
  HANDLE process = GetCurrentProcess();
  modules = (HMODULE *)malloc(NUM_MODULES * sizeof(HMODULE));
  ompt_start_tool_t ompt_tool_p = NULL;

#if OMPT_DEBUG
  printf("ompt_tool_windows(): looking for ompt_start_tool\n");
#endif

  if (!EnumProcessModules(process, modules, NUM_MODULES * sizeof(HMODULE),
                          &needed))
    {
      // Regardless of the error reason use the stub initialization function
      free(modules);
      return NULL;
    }

  // Check if NUM_MODULES is enough to list all modules
  new_size = needed / sizeof(HMODULE);
  if (new_size > NUM_MODULES)
    {
#if OMPT_DEBUG
      printf("ompt_tool_windows(): resize buffer to %d bytes\n", needed);
#endif
      modules = (HMODULE *) realloc(modules, needed);
      // If resizing failed use the stub function.
      if (!EnumProcessModules(process, modules, needed, &needed))
	{
	  free(modules);
	  return NULL;
	}
    }

  for (i = 0; i < new_size; ++i)
    {
      (FARPROC &)ompt_tool_p = GetProcAddress(modules[i], "ompt_start_tool");
      if (ompt_tool_p)
	{
#if OMPT_DEBUG
	  TCHAR modName[MAX_PATH];
	  if (GetModuleFileName(modules[i], modName, MAX_PATH))
	    printf("ompt_tool_windows(): ompt_start_tool found in module %s\n",
		   modName);
#endif
	  free(modules);
	  return (*ompt_tool_p) (omp_version, runtime_version);
	}
#if OMPT_DEBUG
      else
	{
	  TCHAR modName[MAX_PATH];
	  if (GetModuleFileName(modules[i], modName, MAX_PATH))
	    printf ("ompt_tool_windows(): ompt_start_tool not found in module %s\n",
		   modName);
	}
#endif
  }

  free(modules);
  return NULL;
}
#else
#error Activation of OMPT is not supported on this platform.
#endif

static ompt_start_tool_result_t *
gomp_ompt_try_start_tool (unsigned int omp_version,
			  const char *runtime_version)
{
  ompt_start_tool_result_t *ret = NULL;
  ompt_start_tool_t start_tool = NULL;

#if GOMP_OS_WINDOWS
  // Cannot use colon to describe a list of absolute paths on Windows
  const char *sep = ";";
#else
  const char *sep = ":";
#endif

  OMPT_VERBOSE_INIT_PRINT ("----- START LOGGING OF TOOL REGISTRATION -----\n");
  OMPT_VERBOSE_INIT_PRINT ("Search for OMP tool in current address space... ");

#if GOMP_OS_DARWIN
  // Try in the current address space
  ret = ompt_tool_darwin (omp_version, runtime_version);
#elif OMPT_HAVE_WEAK_ATTRIBUTE
  ret = ompt_start_tool (omp_version, runtime_version);
#elif OMPT_HAVE_PSAPI
  ret = ompt_tool_windows (omp_version, runtime_version);
#else
#error Activation of OMPT is not supported on this platform.
#endif

  if (ret)
    {
      OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Success.\n");
      OMPT_VERBOSE_INIT_PRINT ("Tool was started and is using the OMPT interface.\n");
      OMPT_VERBOSE_INIT_PRINT ("----- END LOGGING OF TOOL REGISTRATION -----\n");
      return ret;
    }

  // Try tool-libraries-var ICV
  OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Failed.\n");
  const char *tool_libs = getenv("OMP_TOOL_LIBRARIES");
  if (tool_libs)
    {
      OMPT_VERBOSE_INIT_PRINT ("Searching tool libraries...\n");
      OMPT_VERBOSE_INIT_PRINT ("OMP_TOOL_LIBRARIES = %s\n", tool_libs);
      char *libs = strdup (tool_libs);
      char *buf;

      // Reset dl-error
      dlerror();

      // strtok_r is POSIX 2001 - is it available on Windows?
      for (char *fname = strtok_r (libs, sep, &buf);
	   fname;
	   fname = strtok_r (nullptr, sep, &buf))
	{
	  start_tool = nullptr;
	  OMPT_VERBOSE_INIT_PRINT ("Opening %s... ", fname);
#if GOMP_OS_UNIX
	  void *h = dlopen (fname, RTLD_LAZY);
	  if (!h)
	    {
	      OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Failed: %s\n", dlerror());
	      continue;
	    }
	  OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Success. \n");
	  OMPT_VERBOSE_INIT_PRINT ("Searching for ompt_start_tool in %s... ",
				   fname);
	  dlerror (); // Clear any existing error
	  start_tool = (ompt_start_tool_t) dlsym(h, "ompt_start_tool");
	  if (!start_tool)
	    {
	      char *error = dlerror();
	      if (error != NULL)
		OMPT_VERBOSE_INIT_CONTINUED_PRINT("Failed: %s\n", error);
	      else
		OMPT_VERBOSE_INIT_CONTINUED_PRINT("Failed: %s\n",
						  "ompt_start_tool = NULL");
	    }
#elif GOMP_OS_WINDOWS
	  HMODULE h = LoadLibrary (fname);
	  if (!h)
	    {
	      OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Failed: Error %u\n",
						 (unsigned)GetLastError());
	      continue;
	    }
	  OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Success. \n");
	  OMPT_VERBOSE_INIT_PRINT ("Searching for ompt_start_tool in %s... ",
				   fname);
	  start_tool = (ompt_start_tool_t) GetProcAddress(h, "ompt_start_tool");
	  if (!start_tool)
	    OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Failed: Error %u\n",
					       (unsigned)GetLastError());
#else
#error Activation of OMPT is not supported on this platform.
#endif
	  if (start_tool)
	    {
	      ret = start_tool (omp_version, runtime_version);
	      if (ret)
		{
		  OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Success.\n");
		  OMPT_VERBOSE_INIT_PRINT("Tool was started and is using"
					  " the OMPT interface.\n");
		  ompt_tool_module = h;
		  break;
		}
	      OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Found but not using the"
						 " OMPT interface.\n");
	      OMPT_VERBOSE_INIT_PRINT ("Continuing search...\n");
	    }

	  OMPT_DLCLOSE (h);
	}
      free (libs);
    }
  else
    OMPT_VERBOSE_INIT_PRINT ("No OMP_TOOL_LIBRARIES defined.\n");

  // usable tool found in tool-libraries
  if (ret)
    {
      OMPT_VERBOSE_INIT_PRINT("----- END LOGGING OF TOOL REGISTRATION -----\n");
      return ret;
    }

#if GOMP_OS_UNIX
  { // Non-standard: load archer tool if application is built with TSan
    const char *fname = "libarcher.so";
    OMPT_VERBOSE_INIT_PRINT ("...searching tool libraries failed."
			     " Using archer tool.\n");
    OMPT_VERBOSE_INIT_PRINT("Opening %s... ", fname);
    void *h = dlopen (fname, RTLD_LAZY);
    if (h)
      {
	OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Success.\n");
	OMPT_VERBOSE_INIT_PRINT ("Searching for ompt_start_tool in %s... ",
				 fname);
	start_tool = (ompt_start_tool_t) dlsym(h, "ompt_start_tool");
	if (start_tool)
	  {
	    ret = start_tool (omp_version, runtime_version);
	    if (ret)
	      {
		OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Success.\n");
		OMPT_VERBOSE_INIT_PRINT ("Tool was started and is using the"
					 " OMPT interface.\n");
		OMPT_VERBOSE_INIT_PRINT ("----- END LOGGING OF TOOL"
					 " REGISTRATION -----\n");
		return ret;
	      }
	    OMPT_VERBOSE_INIT_CONTINUED_PRINT ("Found but not using the"
					       " OMPT interface.\n");
	  }
	else
	  OMPT_VERBOSE_INIT_CONTINUED_PRINT("Failed: %s\n", dlerror());
      }
  }
#endif

  OMPT_VERBOSE_INIT_PRINT ("No OMP tool loaded.\n");
  OMPT_VERBOSE_INIT_PRINT ("----- END LOGGING OF TOOL REGISTRATION -----\n");
  return ret;
}

static void
gomp_ompt_pre_init ()
{
  //--------------------------------------------------
  // Execute the pre-initialization logic only once.
  //--------------------------------------------------
  static int ompt_pre_initialized = 0;

  if (ompt_pre_initialized)
    return;

  ompt_pre_initialized = 1;

  //--------------------------------------------------
  // Use a tool iff a tool is enabled and available.
  //--------------------------------------------------
  const char *ompt_env_var = getenv ("OMP_TOOL");
  enum tool_setting_e tool_setting = omp_tool_error;

  if (!ompt_env_var || !strcmp(ompt_env_var, ""))
    tool_setting = omp_tool_unset;
  else if (OMPT_STR_MATCH (ompt_env_var, "disabled"))
    tool_setting = omp_tool_disabled;
  else if (OMPT_STR_MATCH (ompt_env_var, "enabled"))
    tool_setting = omp_tool_enabled;

  const char *ompt_env_verbose_init = getenv ("OMP_TOOL_VERBOSE_INIT");
  // possible options: disabled | stdout | stderr | <filename>
  // if set, not empty and not disabled -> prepare for logging
  if (ompt_env_verbose_init && strcmp (ompt_env_verbose_init, "") &&
      !OMPT_STR_MATCH (ompt_env_verbose_init, "disabled")) {
    verbose_init = 1;
    if (OMPT_STR_MATCH (ompt_env_verbose_init, "STDERR"))
      verbose_file = stderr;
    else if (OMPT_STR_MATCH (ompt_env_verbose_init, "STDOUT"))
      verbose_file = stdout;
    else
      verbose_file = fopen (ompt_env_verbose_init, "w");
  } else
    verbose_init = 0;

#if OMPT_DEBUG
  printf ("ompt_pre_init(): tool_setting = %d\n", tool_setting);
#endif
  switch (tool_setting)
    {
    case omp_tool_disabled:
      OMPT_VERBOSE_INIT_PRINT("OMP tool disabled. \n");
      break;

    case omp_tool_unset:
    case omp_tool_enabled:
      //--------------------------------------------------
      // Load tool iff specified in environment variable
      //--------------------------------------------------
      ompt_start_tool_result =
        gomp_ompt_try_start_tool (201511, "libgomp: GNU OpenMP runtime library");
      break;

    case omp_tool_error:
      fprintf (stderr,
	       "Warning: OMP_TOOL has invalid value \"%s\".\n"
	       "  legal values are (NULL,\"\",\"disabled\","
	       "\"enabled\").\n",
	       ompt_env_var);
      break;
    }
  if (verbose_init && verbose_file != stderr && verbose_file != stdout)
    fclose (verbose_file);
#if OMPT_DEBUG
  printf("ompt_pre_init(): ompt active? = %d\n", __gomp::ompt::active_p ());
#endif
}

static void
gomp_ompt_post_init ()
{
  //--------------------------------------------------
  // Execute the post-initialization logic only once.
  //--------------------------------------------------
  static int ompt_post_initialized = 0;

  if (ompt_post_initialized)
    return;

  ompt_post_initialized = 1;

  //--------------------------------------------------
  // Initialize the tool if so indicated.
  //--------------------------------------------------
  if (!ompt_start_tool_result)
    return;

  __gomp::ompt::active =
    (ompt_start_tool_result->initialize
     (ompt_fn_lookup, omp_get_initial_device (),
      &ompt_start_tool_result->tool_data));

  if (!__gomp::ompt::active)
    return;

  struct gomp_thread *thr = gomp_thread ();
  gomp_icv (true);
  gomp_init_ompt_thread (&thr->ompt.get ());
  //ompt_set_thread_state(root_thread, ompt_state_overhead);

  __gomp::ompt::emit_thread_begin ({
      .thread_type = ompt_thread_initial,
    });
  thr->task->ompt->frame.enter_frame = ompt_data_none;
  thr->task->ompt->frame.enter_frame_flags = ompt_frame_cfa | ompt_frame_runtime;
  thr->task->ompt->frame.exit_frame = ompt_data_none;
  thr->task->ompt->frame.exit_frame_flags = ompt_frame_cfa | ompt_frame_runtime;
  __gomp::ompt::emit_implicit_task ({
      .endpoint = ompt_scope_begin,
      .parallel_data = &thr->ompt->initial_team_info.parallel_data,
      .actual_parallelism = 1,
      .index = 1,
      .flags = ompt_task_initial,
    });
}

void
gomp_ompt_init (void)
{
  gomp_ompt_pre_init ();

  /*TODO Where is this best placed, conceptually?
     <https://git-ce.rwth-aachen.de/hpc-public/gcc-mirror/-/merge_requests/1> "Rework OMPT initialization/deinitialization"

     We want the following initialization vs. deinitialization order:
       - 'gomp_ompt_init'
       - 'gomp_target_init'
       - [...]
       - 'gomp_target_fini'
       - 'gomp_ompt_fini'

     We've got 'gomp_ompt_init' -> 'gomp_ompt_post_init' ->
     'omp_get_initial_device' -> 'gomp_get_num_devices' -> 'gomp_target_init',
     and at that point, we then 'atexit'-register 'gomp_target_fini', so we
     need to 'atexit'-register 'gomp_ompt_fini' before, here, so that upon
     program termination, they run in the opposite order.  */
  if (atexit (gomp_ompt_fini) != 0)
    gomp_fatal ("atexit failed");

  gomp_ompt_post_init ();
}

void
gomp_ompt_fini(void) {
  if (__gomp::ompt::active_p ())
    {
      // tear down host team
      gomp_pause_host ();
      __gomp::ompt::emit_implicit_task ({
	  .endpoint = ompt_scope_end,
	  .parallel_data = &gomp_thread()->ompt->initial_team_info.parallel_data,
	  .actual_parallelism = 1,
	  .index = 1,
	  .flags = ompt_task_initial,
	});
      __gomp::ompt::emit_thread_end ({});
      if (ompt_start_tool_result && ompt_start_tool_result->finalize) {
	ompt_start_tool_result->finalize(&(ompt_start_tool_result->tool_data));
      }
      /*if (libomptarget_ompt_result && libomptarget_ompt_result->finalize) {
	libomptarget_ompt_result->finalize(NULL);
	}*/
    }

  if (ompt_tool_module)
    OMPT_DLCLOSE (ompt_tool_module);
  ompt_tool_module = NULL;
  __gomp::ompt::active = 0;
}

/*****************************************************************************
 * interface operations
 ****************************************************************************/

/*****************************************************************************
 * state
 ****************************************************************************/

OMPT_API_ROUTINE int
gomp_ompt_enumerate_states (int current_state, int *next_state,
			    const char **next_state_name)
{
  assert(0 && "Not yet implemented");
  return 0;
}

OMPT_API_ROUTINE int
gomp_ompt_enumerate_mutex_impls (int current_impl,
				 int *next_impl,
				 const char **next_impl_name)
{
  constexpr auto len =
    sizeof(gomp_mutex_impl_info) / sizeof(gomp_mutex_impl_info_t);
  for (size_t i = 0; i < len - 1; i++)
    {
      if (gomp_mutex_impl_info[i].id != current_impl)
	continue;
      *next_impl = gomp_mutex_impl_info[i + 1].id;
      *next_impl_name = gomp_mutex_impl_info[i + 1].name;
      return 1;
    }
  return 0;
}

/*****************************************************************************
 * callbacks
 ****************************************************************************/

/* Return implementation status for WHICH.

   TODO move into header, demacroify.  */
static inline auto
ompt_callback_impl_status (ompt_callbacks_t which)
{
  switch (which)
    {
#define X(event_name, callback_type, foreach_selector)			\
      case event_name:							\
	return ompt_event_implementation_status(event_name);
      FOREACH_OMPT_EVENT(X)
#undef X
    default:
	__builtin_unreachable ();
    }
}


OMPT_API_ROUTINE ompt_set_result_t
gomp_ompt_set_callback (ompt_callbacks_t which,
			ompt_callback_t callback)
{
  /* TODO(arsen): don't ignore err.  */
  if (!__gomp::ompt::get_callback_functions ()
      .set_callback (which, callback))
    return ompt_set_error;

  /* Enable all selector values for this callback.  Return value ignored as we
     don't mind an unknown callback here (there was a check above).  */
  (void) __gomp::ompt::get_selector_state ()
    .set_all_selective_callback (which, !!callback);

  if (callback)
    return ompt_callback_impl_status (which);
  else
    return ompt_set_always;
}

OMPT_API_ROUTINE int
gomp_ompt_get_callback (ompt_callbacks_t which,
			ompt_callback_t *callback)
{
  if (!__gomp::ompt::active_p ())
    return ompt_get_callback_failure;

  if (auto cb = (__gomp::ompt::get_callback_functions ()
		 .get_callback_for (which)))
    {
      *callback = cb;
      return ompt_get_callback_success;
    }

  return ompt_get_callback_failure;
}

OMPT_API_ROUTINE ompt_set_result_t
gomp_ompt_set_selective_callback (uint64_t selection,
				  ompt_callbacks_t which,
				  ompt_callback_t callback)
{
  using namespace __gomp::ompt;
  if (auto prev_cb = get_callback_functions ().get_callback_for (which);
      callback && prev_cb && callback != prev_cb)
    /* "The callback argument must be the same for all calls that use the same
       event argument."

       Thus, if, previously, a callback was already set and we receive a
       different one, that's an error.  */
    return ompt_set_error;

  /* Enable or disable this concrete value.  This also checks whether WHICH
     even has a selector.  */
  if (!get_selector_state ()
      .set_selective_callback (which, selection, !!callback))
    return ompt_set_error;

  if (callback
      /* If a callback was passed, also remember it.  */
      && !get_callback_functions ().set_callback (which, callback))
    /* Such a callback does not exist.  */
    return ompt_set_error;

  if (!callback)
    /* We always respect a disabled value.  */
    return ompt_set_always;

  return ompt_callback_impl_status (which);
}


/*****************************************************************************
 * parallel regions
 ****************************************************************************/

OMPT_API_ROUTINE int
gomp_ompt_get_parallel_info (int ancestor_level,
			     ompt_data_t **parallel_data,
			     int *team_size)
{
  if (!__gomp::ompt::active_p ())
    return 0;
  return __ompt_get_parallel_info_internal (ancestor_level, parallel_data,
					    team_size);
}

OMPT_API_ROUTINE int gomp_ompt_get_state(ompt_wait_id_t *wait_id) {
  assert(0 && "Not yet implemented");
  return 0;
}

/*****************************************************************************
 * tasks
 ****************************************************************************/

OMPT_API_ROUTINE ompt_data_t *
gomp_ompt_get_thread_data (void)
{
  if (!__gomp::ompt::active_p ())
    return NULL;
  return __gomp::ompt::thread_data ();
}

OMPT_API_ROUTINE int
gomp_ompt_get_task_info (int ancestor_level, int *type,
			 ompt_data_t **task_data,
			 ompt_frame_t **task_frame,
			 ompt_data_t **parallel_data,
			 int *thread_num)
{
  if (!__gomp::ompt::active_p ())
    return 0;
  return __ompt_get_task_info_internal (ancestor_level, type, task_data,
					task_frame, parallel_data, thread_num);
}

OMPT_API_ROUTINE int
gomp_ompt_get_task_memory (void **addr, size_t *size, int block)
{
  if (block != 0)
    {
      *size = 0;
      *addr = NULL;
      return 0;
    }

  struct gomp_thread *thr = gomp_thread();
  struct gomp_task *task = thr->task;

  *size = task->ompt->arg_size;
  *addr = task->ompt->task_memory;
  return 0;
}

/*****************************************************************************
 * num_procs
 ****************************************************************************/

OMPT_API_ROUTINE int
gomp_ompt_get_num_procs (void)
{
  // OMPT can only be called when runtime is initialized, doesn't seem to
  // to matter for libgomp
  return omp_get_num_procs ();
}

/*****************************************************************************
 * places
 ****************************************************************************/

OMPT_API_ROUTINE int
gomp_ompt_get_num_places (void)
{
  return omp_get_num_places();
}

OMPT_API_ROUTINE int
gomp_ompt_get_place_proc_ids (int place_num, int ids_size, int *ids)
{
  int num_procs = omp_get_place_num_procs(place_num);
  if (ids_size >= num_procs)
    omp_get_place_proc_ids(place_num, ids);
  return num_procs;

}

OMPT_API_ROUTINE int
gomp_ompt_get_place_num(void)
{
  return omp_get_place_num();
}

OMPT_API_ROUTINE int
gomp_ompt_get_partition_place_nums (int place_nums_size, int *place_nums)
{
  int num_places = omp_get_partition_num_places();
  if (place_nums_size >= num_places)
      omp_get_partition_place_nums(place_nums);
  return num_places;
}

/*****************************************************************************
 * places
 ****************************************************************************/

OMPT_API_ROUTINE int
gomp_ompt_get_proc_id (void)
{
#if GOMP_OS_UNIX || GOMP_OS_DARWIN
  return sched_getcpu();
#else
  return -1;
#endif
}


/*****************************************************************************
 * misc
 ****************************************************************************/

OMPT_API_ROUTINE uint64_t
gomp_ompt_get_unique_id (void)
{
  return __ompt_get_unique_id_internal();
}

OMPT_API_ROUTINE void
gomp_ompt_finalize_tool (void)
{
  gomp_ompt_fini();
}

/*****************************************************************************
 * Target
 ****************************************************************************/

OMPT_API_ROUTINE int
gomp_ompt_get_target_info (uint64_t *device_num,
			   ompt_id_t *target_id,
			   ompt_id_t *host_op_id)
{
  struct gomp_thread *thr = gomp_thread();

  if (!thr->ompt->target_region)
      return 0;

  *device_num = omp_get_device_num();
  *target_id = thr->ompt->target_data.value;
  *host_op_id = thr->ompt->host_op_id;

  return 1;
}

OMPT_API_ROUTINE int
gomp_ompt_get_num_devices (void)
{
  return omp_get_num_devices ();
}

/*****************************************************************************
 * API inquiry for tool
 ****************************************************************************/

static ompt_interface_fn_t
ompt_fn_lookup (const char *s)
{
#define ompt_interface_fn(fn)						\
  fn##_t fn##_f = gomp_##fn;						\
  if (strcmp (s, #fn) == 0)						\
    return (ompt_interface_fn_t) fn##_f;

  FOREACH_OMPT_INQUIRY_FN(ompt_interface_fn)

#undef ompt_interface_fn

  return NULL;
}

/*static ompt_data_t *ompt_get_task_data() { return __ompt_get_task_data(); }

static ompt_data_t *ompt_get_target_task_data() {
  return __ompt_get_target_task_data();
}*/

/// Lookup function to query libomp callbacks registered by the tool
/*static ompt_interface_fn_t ompt_libomp_target_fn_lookup(const char *s) {
#define provide_fn(fn)                                                         \
  if (strcmp(s, #fn) == 0)                                                     \
    return (ompt_interface_fn_t)fn;

  provide_fn(ompt_get_callback);
  provide_fn(ompt_get_task_data);
  provide_fn(ompt_get_target_task_data);
#undef provide_fn

#define ompt_interface_fn(fn, type, code)                                      \
  if (strcmp(s, #fn) == 0)                                                     \
    return (ompt_interface_fn_t)ompt_callbacks.ompt_callback(fn);

  FOREACH_OMPT_DEVICE_EVENT(ompt_interface_fn)
  FOREACH_OMPT_EMI_EVENT(ompt_interface_fn)
  FOREACH_OMPT_NOEMI_EVENT(ompt_interface_fn)
#undef ompt_interface_fn

  return (ompt_interface_fn_t)0;
}*/

#if 0
/// This function is called by the libomptarget connector to assign
/// callbacks already registered with libomp.
_OMP_EXTERN void ompt_libomp_connect(ompt_start_tool_result_t *result) {
  OMPT_VERBOSE_INIT_PRINT("libomp --> OMPT: Enter ompt_libomp_connect\n");

  // Ensure libomp callbacks have been added if not already
  __ompt_force_initialization();

  if (ompt_enabled.enabled &&
      // Callbacks are initiated only if the device initialize callback
      // has been registered by the tool
      ompt_callbacks.ompt_callback(ompt_callback_device_initialize)) {
    if (result) {
      OMPT_VERBOSE_INIT_PRINT(
          "libomp --> OMPT: Connecting with libomptarget\n");
      // Pass in the libomp lookup function so that the already registered
      // functions can be extracted and assigned to the callbacks in
      // libomptarget
      result->initialize(ompt_libomp_target_fn_lookup,
                         /* initial_device_num */ 0, /* tool_data */ NULL);
      // Track the object provided by libomptarget so that the finalizer can be
      // called during OMPT finalization
      libomptarget_ompt_result = result;
    }
  }
  OMPT_VERBOSE_INIT_PRINT("libomp --> OMPT: Exit ompt_libomp_connect\n");
}
#endif

#endif /* LIBGOMP_OFFLOADED_ONLY */

namespace attribute_hidden __gomp { namespace ompt
{
#ifndef LIBGOMP_OFFLOADED_ONLY
  callback_functions cb_funs;
  selector_state sel_stubs;
#endif /* LIBGOMP_OFFLOADED_ONLY */
}} /* namespace __gomp::ompt */
