/* Caching input files for use by diagnostics.
   Copyright (C) 2004-2026 Free Software Foundation, Inc.

This file is part of GCC.

GCC is free software; you can redistribute it and/or modify it under
the terms of the GNU General Public License as published by the Free
Software Foundation; either version 3, or (at your option) any later
version.

GCC is distributed in the hope that it will be useful, but WITHOUT ANY
WARRANTY; without even the implied warranty of MERCHANTABILITY or
FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
for more details.

You should have received a copy of the GNU General Public License
along with GCC; see the file COPYING3.  If not see
<http://www.gnu.org/licenses/>.  */

#include "config.h"
#include "system.h"
#include "coretypes.h"
#include "cpplib.h"
#include "diagnostics/file-cache.h"
#include "diagnostics/dumping.h"
#include "selftest.h"

#ifndef HAVE_ICONV
#define HAVE_ICONV 0
#endif

namespace diagnostics {

/* Input charset configuration.  */
static const char *default_charset_callback (const char *)
{
  return nullptr;
}

void
file_cache::initialize_input_context (diagnostic_input_charset_callback ccb,
				      bool should_skip_bom)
{
  m_input_context.ccb = (ccb ? ccb : default_charset_callback);
  m_input_context.should_skip_bom = should_skip_bom;
}

/* Contains info about a single linemarker seen in a preprocessed file.
   Is used by the linemarker_cache.  */
struct linemarker_cache_entry
{
  /* The source file name.  */
  char *source_name;

  /* The line in the file containing the linemarker, counting from 1.  */
  int line;

  /* The line the linemarker refers to.  */
  int source_line;

  /* The entry's index in the sorted record of all entries.  */
  unsigned int record_idx;

  linemarker_cache_entry (char_span sn, int l, int sl, unsigned int i)
    : source_name (sn.xstrdup ()), line (l), source_line (sl), record_idx (i)
  {}
  ~linemarker_cache_entry ()
  {
    free (source_name);
  }
};

/* A cache that is used by get_source_line_preprocessed to speed up
   finding the correct line to read based on linemarker data.
   The file_cache owns a single cache for the preprocessed input file.
   Helps to avoid repeatedly scanning the whole file for linemarkers via
   read_line_num.  */
struct linemarker_cache
{
  /* String portion of the hash is owned by linemarker_cache_entry,
     so we use nofree for the linemarker_hash_map.  */
  typedef hash_map<nofree_string_hash, vec<linemarker_cache_entry *, va_heap>>
    linemarker_hash_map;

  /* For the memoization map, source names are copied so we use
     free_string_hash.  */
  typedef pair_hash<free_string_hash, int_hash<int, -1, -2>>
    source_file_line_hash;
  typedef hash_map<source_file_line_hash, int> result_line_map;

  /* The maximum line number of all linemarkers we've seen so far.  */
  int m_max_linemarker_line;

  /* This hash map is the main entry point to the cache.
     It maps source paths to a vector of linemarker_cache_entry pointers.
     It allows efficient lookup of the closest linemarker.
     For each source file, linemarkers are unique with both physical line
     and referenced source line numbers in ascending order.
     The same source line number can be referenced by multiple linemarkers.
  */
  linemarker_hash_map *m_linemarkers_by_source_name;

  /* A sorted (by line number ascending) record of all unique linemarkers
     we encounter.  This is used for efficiently determining if a candidate
     from the cache is the best candidate.  */
  vec<linemarker_cache_entry *, va_heap> m_linemarkers;

  /* This map is used for plain memoization of linemarker to
     physical source line mappings.  This is an additional optimization used
     to avoid repeated calls to get_source_line_preprocessed
     for the same source_file and line.
     Expects a copy of the source_file string and assumes ownership.
  */
  result_line_map *m_result_lines_by_source;

  /* Default ctor.  */
  linemarker_cache ()
    : m_max_linemarker_line (0),
      m_linemarkers_by_source_name (new linemarker_hash_map),
      m_result_lines_by_source (new result_line_map)
  {
    m_linemarkers.create (0);
  }

  /* Used in map traversal to clean up linemarker vectors.  */
  static bool
  release_linemarker_cache_vector (ATTRIBUTE_UNUSED const char *const &,
				   vec<linemarker_cache_entry *> *vec,
				   ATTRIBUTE_UNUSED void *)
  {
    // linemarker_cache_entry is owned by m_linemarkers so
    // we only need to release the vector.
    vec->release ();
    return true;
  }

  /* Destructor.  */
  ~linemarker_cache ()
  {
    m_linemarkers_by_source_name
      ->traverse<void *, &release_linemarker_cache_vector> (NULL);
    delete m_linemarkers_by_source_name;
    delete m_result_lines_by_source;

    for (unsigned i = 0; i < m_linemarkers.length (); ++i)
      delete m_linemarkers[i];
    m_linemarkers.release ();
  }

  int get_max_linemarker_line () const
  {
    return m_max_linemarker_line;
  }
  void set_max_linemarker_line (int l)
  {
    m_max_linemarker_line = l;
  }

  int get_result_line (const char *source_name, int source_line) const;
  void add_result_line (const char *source_name, int source_line, int line);
  bool get_closest_linemarker (const char *source_name, int source_line,
			       int *out_linemarker_line,
			       int *out_linemarker_source_line) const;
  void add_linemarker_unique (char_span source_name, int line,
			      int source_line);
};

/* This is a cache used by get_next_line to store the content of a
   file to be searched for file lines.  */
class file_cache_slot
{
public:
  file_cache_slot ();
  ~file_cache_slot ();

  void dump (FILE *out, int indent) const;
  void DEBUG_FUNCTION dump () const { dump (stderr, 0); }

  bool read_line_num (size_t line_num,
		      char ** line, ssize_t *line_len);

  /* Accessors.  */
  const char *get_file_path () const { return m_file_path; }
  unsigned get_use_count () const { return m_use_count; }
  bool missing_trailing_newline_p () const
  {
    return m_missing_trailing_newline;
  }
  char_span get_full_file_content ();

  void inc_use_count () { m_use_count++; }

  bool create (const file_cache::input_context &in_context,
	       const char *file_path, FILE *fp, unsigned highest_use_count);
  void evict ();
  void set_content (const char *buf, size_t sz);

  static size_t tune (size_t line_record_size_)
  {
    size_t ret = line_record_size;
    line_record_size = line_record_size_;
    return ret;
  }

 private:
  /* These are information used to store a line boundary.  */
  class line_info
  {
  public:
    /* The line number.  It starts from 1.  */
    size_t line_num;

    /* The position (byte count) of the beginning of the line,
       relative to the file data pointer.  This starts at zero.  */
    size_t start_pos;

    /* The position (byte count) of the last byte of the line.  This
       normally points to the '\n' character, or to one byte after the
       last byte of the file, if the file doesn't contain a '\n'
       character.  */
    size_t end_pos;

    line_info (size_t l, size_t s, size_t e)
      : line_num (l), start_pos (s), end_pos (e)
    {}

    line_info ()
      :line_num (0), start_pos (0), end_pos (0)
    {}

    static bool less_than(const line_info &a, const line_info &b)
    {
      return a.line_num < b.line_num;
    }
  };

  bool needs_read_p () const;
  bool needs_grow_p () const;
  void maybe_grow ();
  bool read_data ();
  bool maybe_read_data ();
  bool get_next_line (char **line, ssize_t *line_len);
  bool read_next_line (char ** line, ssize_t *line_len);
  bool goto_next_line ();

  static const size_t buffer_size = 4 * 1024;
  static size_t line_record_size;
  static size_t recent_cached_lines_shift;

  /* The number of time this file has been accessed.  This is used
     to designate which file cache to evict from the cache
     array.  */
  unsigned m_use_count;

  /* The file_path is the key for identifying a particular file in
     the cache.  This copy is owned by the slot.  */
  char *m_file_path;

  FILE *m_fp;

  /* True when an read error happened.  */
  bool m_error;

  /* This points to the content of the file that we've read so
     far.  */
  char *m_data;

  /* The allocated buffer to be freed may start a little earlier than DATA,
     e.g. if a UTF8 BOM was skipped at the beginning.  */
  int m_alloc_offset;

  /*  The size of the DATA array above.*/
  size_t m_size;

  /* The number of bytes read from the underlying file so far.  This
     must be less (or equal) than SIZE above.  */
  size_t m_nb_read;

  /* The index of the beginning of the current line.  */
  size_t m_line_start_idx;

  /* The number of the previous line read.  This starts at 1.  Zero
     means we've read no line so far.  */
  size_t m_line_num;

  /* Could this file be missing a trailing newline on its final line?
     Initially true (to cope with empty files), set to true/false
     as each line is read.  */
  bool m_missing_trailing_newline;

  /* This is a record of the beginning and end of the lines we've seen
     while reading the file.  This is useful to avoid walking the data
     from the beginning when we are asked to read a line that is
     before LINE_START_IDX above.  When the lines exceed line_record_size
     this is scaled down dynamically, with the line_info becoming anchors.  */
  vec<line_info, va_heap> m_line_record;

  /* A cache of the recently seen lines. This is maintained as a ring
     buffer. */
  vec<line_info, va_heap> m_line_recent;

  /* First and last valid entry in m_line_recent.  */
  size_t m_line_recent_last, m_line_recent_first;

  void offset_buffer (int offset)
  {
    gcc_assert (offset < 0 ? m_alloc_offset + offset >= 0
		: (size_t) offset <= m_size);
    gcc_assert (m_data);
    m_alloc_offset += offset;
    m_data += offset;
    m_size -= offset;
  }
};

size_t file_cache_slot::line_record_size = 0;
size_t file_cache_slot::recent_cached_lines_shift = 8;

/* Tune file_cache.  */
void
file_cache::tune (size_t num_file_slots, size_t lines)
{
  if (file_cache_slot::tune (lines) != lines
      || m_num_file_slots != num_file_slots)
    {
      delete[] m_file_slots;
      m_file_slots = new file_cache_slot[num_file_slots];
    }
  m_num_file_slots = num_file_slots;
}

static const char *
find_end_of_line (const char *s, size_t len);

/* Lookup the cache used for the content of a given file accessed by
   caret diagnostic.  Return the found cached file, or NULL if no
   cached file was found.  */

file_cache_slot *
file_cache::lookup_file (const char *file_path)
{
  gcc_assert (file_path);

  /* This will contain the found cached file.  */
  file_cache_slot *r = NULL;
  for (unsigned i = 0; i < m_num_file_slots; ++i)
    {
      file_cache_slot *c = &m_file_slots[i];
      if (c->get_file_path () && !strcmp (c->get_file_path (), file_path))
	{
	  c->inc_use_count ();
	  r = c;
	}
    }

  if (r)
    r->inc_use_count ();

  return r;
}

/* Purge any mention of FILENAME from the cache of files used for
   printing source code.  For use in selftests when working
   with tempfiles.  */

void
file_cache::forcibly_evict_file (const char *file_path)
{
  gcc_assert (file_path);

  file_cache_slot *r = lookup_file (file_path);
  if (!r)
    /* Not found.  */
    return;

  r->evict ();
}

/* Determine if FILE_PATH missing a trailing newline on its final line.
   Only valid to call once all of the file has been loaded, by
   requesting a line number beyond the end of the file.  */

bool
file_cache::missing_trailing_newline_p (const char *file_path)
{
  gcc_assert (file_path);

  file_cache_slot *r = lookup_or_add_file (file_path);
  return r->missing_trailing_newline_p ();
}

void
file_cache::add_buffered_content (const char *file_path,
				  const char *buffer,
				  size_t sz)
{
  gcc_assert (file_path);

  file_cache_slot *r = lookup_file (file_path);
  if (!r)
    {
      unsigned highest_use_count = 0;
      r = evicted_cache_tab_entry (&highest_use_count);
      if (!r->create (m_input_context, file_path, nullptr, highest_use_count))
	return;
    }

  r->set_content (buffer, sz);
}

void
file_cache_slot::evict ()
{
  free (m_file_path);
  m_file_path = NULL;
  if (m_fp)
    fclose (m_fp);
  m_error = false;
  m_fp = NULL;
  m_nb_read = 0;
  m_line_start_idx = 0;
  m_line_num = 0;
  m_line_record.truncate (0);
  m_line_recent_first = 0;
  m_line_recent_last = 0;
  m_use_count = 0;
  m_missing_trailing_newline = true;
}

/* Return the file cache that has been less used, recently, or the
   first empty one.  If HIGHEST_USE_COUNT is non-null,
   *HIGHEST_USE_COUNT is set to the highest use count of the entries
   in the cache table.  */

file_cache_slot*
file_cache::evicted_cache_tab_entry (unsigned *highest_use_count)
{
  file_cache_slot *to_evict = &m_file_slots[0];
  unsigned huc = to_evict->get_use_count ();
  for (unsigned i = 1; i < m_num_file_slots; ++i)
    {
      file_cache_slot *c = &m_file_slots[i];
      bool c_is_empty = (c->get_file_path () == NULL);

      if (c->get_use_count () < to_evict->get_use_count ()
	  || (to_evict->get_file_path () && c_is_empty))
	/* We evict C because it's either an entry with a lower use
	   count or one that is empty.  */
	to_evict = c;

      if (huc < c->get_use_count ())
	huc = c->get_use_count ();

      if (c_is_empty)
	/* We've reached the end of the cache; subsequent elements are
	   all empty.  */
	break;
    }

  if (highest_use_count)
    *highest_use_count = huc;

  return to_evict;
}

/* Create the cache used for the content of a given file to be
   accessed by caret diagnostic.  This cache is added to an array of
   cache and can be retrieved by lookup_file_in_cache_tab.  This
   function returns the created cache.  Note that only the last
   m_num_file_slots files are cached.

   This can return nullptr if the FILE_PATH can't be opened for
   reading, or if the content can't be converted to the input_charset.  */

file_cache_slot*
file_cache::add_file (const char *file_path)
{

  FILE *fp = fopen (file_path, "r");
  if (fp == NULL)
    return NULL;

  unsigned highest_use_count = 0;
  file_cache_slot *r = evicted_cache_tab_entry (&highest_use_count);
  if (!r->create (m_input_context, file_path, fp, highest_use_count))
    return NULL;
  return r;
}

/* Get a borrowed char_span to the full content of this file
   as decoded according to the input charset, encoded as UTF-8.  */

char_span
file_cache_slot::get_full_file_content ()
{
  char *line;
  ssize_t line_len;
  while (get_next_line (&line, &line_len))
    {
    }
  return char_span (m_data, m_nb_read);
}

/* Populate this slot for use on FILE_PATH and FP, dropping any
   existing cached content within it.  */

bool
file_cache_slot::create (const file_cache::input_context &in_context,
			 const char *file_path, FILE *fp,
			 unsigned highest_use_count)
{
  m_file_path = file_path ? xstrdup (file_path) : nullptr;
  if (m_fp)
    fclose (m_fp);
  m_error = false;
  m_fp = fp;
  if (m_alloc_offset)
    offset_buffer (-m_alloc_offset);
  m_nb_read = 0;
  m_line_start_idx = 0;
  m_line_num = 0;
  m_line_recent_first = 0;
  m_line_recent_last = 0;
  m_line_record.truncate (0);
  /* Ensure that this cache entry doesn't get evicted next time
     add_file_to_cache_tab is called.  */
  m_use_count = ++highest_use_count;
  m_missing_trailing_newline = true;


  /* Check the input configuration to determine if we need to do any
     transformations, such as charset conversion or BOM skipping.  */
  if (const char *input_charset = in_context.ccb (file_path))
    {
      /* Need a full-blown conversion of the input charset.  */
      fclose (m_fp);
      m_fp = NULL;
      const cpp_converted_source cs
	= cpp_get_converted_source (file_path, input_charset);
      if (!cs.data)
	return false;
      if (m_data)
	XDELETEVEC (m_data);
      m_data = cs.data;
      m_nb_read = m_size = cs.len;
      m_alloc_offset = cs.data - cs.to_free;
    }
  else if (in_context.should_skip_bom)
    {
      if (read_data ())
	{
	  const int offset = cpp_check_utf8_bom (m_data, m_nb_read);
	  offset_buffer (offset);
	  m_nb_read -= offset;
	}
    }

  return true;
}

void
file_cache_slot::set_content (const char *buf, size_t sz)
{
  m_data = (char *)xmalloc (sz);
  memcpy (m_data, buf, sz);
  m_nb_read = m_size = sz;
  m_alloc_offset = 0;

  if (m_fp)
    {
      fclose (m_fp);
      m_fp = nullptr;
    }
}

/* file_cache's ctor.  */

file_cache::file_cache ()
: m_num_file_slots (16), m_file_slots (new file_cache_slot[m_num_file_slots]),
  m_linemarker_cache (new linemarker_cache),
  m_main_input_file_path (nullptr), m_is_preprocessed (false)
{
  initialize_input_context (nullptr, false);
}

/* file_cache's dtor.  */

file_cache::~file_cache ()
{
  delete[] m_file_slots;
  delete m_linemarker_cache;
}

void
file_cache::dump (FILE *out, int indent) const
{
  for (size_t i = 0; i < m_num_file_slots; ++i)
    {
      dumping::emit_indent (out, indent);
      fprintf (out, "slot[%i]:\n", (int)i);
      m_file_slots[i].dump (out, indent + 2);
    }
}

void
file_cache::dump () const
{
  dump (stderr, 0);
}

/* Lookup the cache used for the content of a given file accessed by
   caret diagnostic.  If no cached file was found, create a new cache
   for this file, add it to the array of cached file and return
   it.

   This can return nullptr on a cache miss if FILE_PATH can't be opened for
   reading, or if the content can't be converted to the input_charset.  */

file_cache_slot*
file_cache::lookup_or_add_file (const char *file_path)
{
  file_cache_slot *r = lookup_file (file_path);
  if (r == NULL)
    r = add_file (file_path);
  return r;
}

/* Default constructor for a cache of file used by caret
   diagnostic.  */

file_cache_slot::file_cache_slot ()
: m_use_count (0), m_file_path (NULL), m_fp (NULL), m_error (false), m_data (0),
  m_alloc_offset (0), m_size (0), m_nb_read (0), m_line_start_idx (0),
  m_line_num (0), m_missing_trailing_newline (true),
  m_line_recent_last (0), m_line_recent_first (0)
{
  m_line_record.create (0);
  m_line_recent.create (1U << recent_cached_lines_shift);
  for (int i = 0; i < 1 << recent_cached_lines_shift; i++)
    m_line_recent.quick_push (file_cache_slot::line_info (0, 0, 0));
}

/* Destructor for a cache of file used by caret diagnostic.  */

file_cache_slot::~file_cache_slot ()
{
  free (m_file_path);
  if (m_fp)
    {
      fclose (m_fp);
      m_fp = NULL;
    }
  if (m_data)
    {
      offset_buffer (-m_alloc_offset);
      XDELETEVEC (m_data);
      m_data = 0;
    }
  m_line_record.release ();
  m_line_recent.release ();
}

void
file_cache_slot::dump (FILE *out, int indent) const
{
  if (!m_file_path)
    {
      dumping::emit_indent (out, indent);
      fprintf (out, "(unused)\n");
      return;
    }
  dumping::emit_string_field (out, indent, "file_path", m_file_path);
  {
    dumping::emit_indent (out, indent);
    fprintf (out, "fp: %p\n", (void *)m_fp);
  }
  dumping::emit_bool_field (out, indent, "needs_read_p", needs_read_p ());
  dumping::emit_bool_field (out, indent, "needs_grow_p", needs_grow_p ());
  dumping::emit_unsigned_field (out, indent, "use_count", m_use_count);
  dumping::emit_size_t_field (out, indent, "size", m_size);
  dumping::emit_size_t_field (out, indent, "nb_read", m_nb_read);
  dumping::emit_size_t_field (out, indent, "start_line_idx", m_line_start_idx);
  dumping::emit_size_t_field (out, indent, "line_num", m_line_num);
  dumping::emit_bool_field (out, indent, "missing_trailing_newline",
			    m_missing_trailing_newline);
  {
    dumping::emit_indent (out, indent);
    fprintf (out, "line records (%i):\n", m_line_record.length ());
  }
  int idx = 0;
  for (auto &line : m_line_record)
    {
      dumping::emit_indent (out, indent);
      fprintf (out, ("[%i]:"
		     " line " HOST_SIZE_T_PRINT_DEC ":"
		     " byte offsets: " HOST_SIZE_T_PRINT_DEC
		     "-" HOST_SIZE_T_PRINT_DEC "\n"),
	       idx++, line.line_num, line.start_pos, line.end_pos);
    }
}

/* Returns TRUE iff the cache would need to be filled with data coming
   from the file.  That is, either the cache is empty or full or the
   current line is empty.  Note that if the cache is full, it would
   need to be extended and filled again.  */

bool
file_cache_slot::needs_read_p () const
{
  return m_fp && (m_nb_read == 0
	  || m_nb_read == m_size
	  || (m_line_start_idx >= m_nb_read - 1));
}

/*  Return TRUE iff the cache is full and thus needs to be
    extended.  */

bool
file_cache_slot::needs_grow_p () const
{
  return m_nb_read == m_size;
}

/* Grow the cache if it needs to be extended.  */

void
file_cache_slot::maybe_grow ()
{
  if (!needs_grow_p ())
    return;

  if (!m_data)
    {
      gcc_assert (m_size == 0 && m_alloc_offset == 0);
      m_size = buffer_size;
      m_data = XNEWVEC (char, m_size);
    }
  else
    {
      const int offset = m_alloc_offset;
      offset_buffer (-offset);
      m_size *= 2;
      m_data = XRESIZEVEC (char, m_data, m_size);
      offset_buffer (offset);
    }
}

/*  Read more data into the cache.  Extends the cache if need be.
    Returns TRUE iff new data could be read.  */

bool
file_cache_slot::read_data ()
{
  if (feof (m_fp) || ferror (m_fp))
    return false;

  maybe_grow ();

  char * from = m_data + m_nb_read;
  size_t to_read = m_size - m_nb_read;
  size_t nb_read = fread (from, 1, to_read, m_fp);

  if (ferror (m_fp))
    {
      m_error = true;
      return false;
    }

  m_nb_read += nb_read;
  return !!nb_read;
}

/* Read new data iff the cache needs to be filled with more data
   coming from the file FP.  Return TRUE iff the cache was filled with
   mode data.  */

bool
file_cache_slot::maybe_read_data ()
{
  if (!needs_read_p ())
    return false;
  return read_data ();
}

/* Helper function for file_cache_slot::get_next_line (), to find the end of
   the next line.  Returns with the memchr convention, i.e. nullptr if a line
   terminator was not found.  We need to determine line endings in the same
   manner that libcpp does: any of \n, \r\n, or \r is a line ending.  */

static const char *
find_end_of_line (const char *s, size_t len)
{
  for (const auto end = s + len; s != end; ++s)
    {
      if (*s == '\n')
	return s;
      if (*s == '\r')
	{
	  const auto next = s + 1;
	  if (next == end)
	    {
	      /* Don't find the line ending if \r is the very last character
		 in the buffer; we do not know if it's the end of the file or
		 just the end of what has been read so far, and we wouldn't
		 want to break in the middle of what's actually a \r\n
		 sequence.  Instead, we will handle the case of a file ending
		 in a \r later.  */
	      break;
	    }
	  return (*next == '\n' ? next : s);
	}
    }
  return nullptr;
}

/* Read a new line from file FP, using C as a cache for the data
   coming from the file.  Upon successful completion, *LINE is set to
   the beginning of the line found.  *LINE points directly in the
   line cache and is only valid until the next call of get_next_line.
   *LINE_LEN is set to the length of the line.  Note that the line
   does not contain any terminal delimiter.  This function returns
   true if some data was read or process from the cache, false
   otherwise.  Note that subsequent calls to get_next_line might
   make the content of *LINE invalid.  */

bool
file_cache_slot::get_next_line (char **line, ssize_t *line_len)
{
  /* Fill the cache with data to process.  */
  maybe_read_data ();

  size_t remaining_size = m_nb_read - m_line_start_idx;
  if (remaining_size == 0)
    /* There is no more data to process.  */
    return false;

  const char *line_start = m_data + m_line_start_idx;

  const char *next_line_start = NULL;
  size_t len = 0;
  const char *line_end = find_end_of_line (line_start, remaining_size);
  if (line_end == NULL)
    {
      /* We haven't found an end-of-line delimiter in the cache.
	 Fill the cache with more data from the file and look again.  */
      while (maybe_read_data ())
	{
	  line_start = m_data + m_line_start_idx;
	  remaining_size = m_nb_read - m_line_start_idx;
	  line_end = find_end_of_line (line_start, remaining_size);
	  if (line_end != NULL)
	    {
	      next_line_start = line_end + 1;
	      break;
	    }
	}
      if (line_end == NULL)
	{
	  /* We've loaded all the file into the cache and still no
	     terminator.  Let's say the line ends up at one byte past the
	     end of the file.  This is to stay consistent with the case
	     of when the line ends up with a terminator and line_end points to
	     that.  That consistency is useful below in the len calculation.

	     If the file ends in a \r, we didn't identify it as a line
	     terminator above, so do that now instead.  */
	  line_end = m_data + m_nb_read;
	  if (m_nb_read && line_end[-1] == '\r')
	    {
	      --line_end;
	      m_missing_trailing_newline = false;
	    }
	  else
	    m_missing_trailing_newline = true;
	}
      else
	m_missing_trailing_newline = false;
    }
  else
    {
      next_line_start = line_end + 1;
      m_missing_trailing_newline = false;
    }

  if (m_error)
    return false;

  /* At this point, we've found the end of the of line.  It either points to
     the line terminator or to one byte after the last byte of the file.  */
  gcc_assert (line_end != NULL);

  len = line_end - line_start;

  if (m_line_start_idx < m_nb_read)
    *line = const_cast<char *> (line_start);

  ++m_line_num;

  /* Now update our line record so that re-reading lines from the
     before m_line_start_idx is faster.  */
  size_t rlen = m_line_record.length ();
  /* Only update when beyond the previously cached region.  */
  if (rlen == 0 || m_line_record[rlen - 1].line_num < m_line_num)
    {
      size_t spacing
	= (rlen >= 2
	   ? (m_line_record[rlen - 1].line_num
	      - m_line_record[rlen - 2].line_num) : 1);
      size_t delta
	= rlen >= 1 ? m_line_num - m_line_record[rlen - 1].line_num : 1;

      size_t max_size = line_record_size;
      /* One anchor per hundred input lines.  */
      if (max_size == 0)
	max_size = m_line_num / 100;

      /* If we're too far beyond drop half of the lines to rebalance.  */
      if (rlen == max_size && delta >= spacing * 2)
	{
	  size_t j = 0;
	  for (size_t i = 1; i < rlen; i += 2)
	    m_line_record[j++] = m_line_record[i];
	  m_line_record.truncate (j);
	  rlen = j;
	  spacing *= 2;
	}

      if (rlen < max_size && delta >= spacing)
	{
	  file_cache_slot::line_info li (m_line_num, m_line_start_idx,
					 line_end - m_data);
	  m_line_record.safe_push (li);
	}
    }

  /* Cache recent tail lines separately for fast access. This assumes
     most accesses do not skip backwards.  */
  if (m_line_recent_last == m_line_recent_first
      || m_line_recent[m_line_recent_last].line_num == m_line_num - 1)
    {
      size_t mask = ((size_t) 1 << recent_cached_lines_shift) - 1;
      m_line_recent_last = (m_line_recent_last + 1) & mask;
      if (m_line_recent_last == m_line_recent_first)
	m_line_recent_first = (m_line_recent_first + 1) & mask;
      m_line_recent[m_line_recent_last]
	= file_cache_slot::line_info (m_line_num, m_line_start_idx,
				      line_end - m_data);
    }

  /* Update m_line_start_idx so that it points to the next line to be
     read.  */
  if (next_line_start)
    m_line_start_idx = next_line_start - m_data;
  else
    /* We didn't find any terminal '\n'.  Let's consider that the end
       of line is the end of the data in the cache.  The next
       invocation of get_next_line will either read more data from the
       underlying file or return false early because we've reached the
       end of the file.  */
    m_line_start_idx = m_nb_read;

  *line_len = len;

  return true;
}

/* Consume the next bytes coming from the cache (or from its
   underlying file if there are remaining unread bytes in the file)
   until we reach the next end-of-line (or end-of-file).  There is no
   copying from the cache involved.  Return TRUE upon successful
   completion.  */

bool
file_cache_slot::goto_next_line ()
{
  char *l;
  ssize_t len;

  return get_next_line (&l, &len);
}

/* Read an arbitrary line number LINE_NUM from the file cached in C.
   If the line was read successfully, *LINE points to the beginning
   of the line in the file cache and *LINE_LEN is the length of the
   line.  *LINE is not nul-terminated, but may contain zero bytes.
   *LINE is only valid until the next call of read_line_num.
   This function returns bool if a line was read.  */

bool
file_cache_slot::read_line_num (size_t line_num,
				char ** line, ssize_t *line_len)
{
  gcc_assert (line_num > 0);

  /* Is the line in the recent line cache?
     This assumes the main file processing is only using
     a single contiguous cursor with only temporary excursions.  */
  if (m_line_recent_first != m_line_recent_last
	&& m_line_recent[m_line_recent_first].line_num <= line_num
	&& m_line_recent[m_line_recent_last].line_num >= line_num)
    {
      line_info &last = m_line_recent[m_line_recent_last];
      size_t mask = (1U << recent_cached_lines_shift) - 1;
      size_t idx = (m_line_recent_last - (last.line_num - line_num)) & mask;
      line_info &recent = m_line_recent[idx];
      gcc_assert (recent.line_num == line_num);
      *line = m_data + recent.start_pos;
      *line_len = recent.end_pos - recent.start_pos;
      return true;
    }

  if (line_num <= m_line_num)
    {
      line_info l (line_num, 0, 0);
      int i = m_line_record.lower_bound (l, line_info::less_than);
      if (i == 0)
	{
	  m_line_start_idx = 0;
	  m_line_num = 0;
	}
      else if (m_line_record[i - 1].line_num == line_num)
	{
	  /* We have the start/end of the line.  */
	  *line = m_data + m_line_record[i - 1].start_pos;
	  *line_len = m_line_record[i - 1].end_pos - m_line_record[i - 1].start_pos;
	  return true;
	}
      else
       {
	 gcc_assert (m_line_record[i - 1].line_num < m_line_num);
	 m_line_start_idx = m_line_record[i - 1].start_pos;
	 m_line_num = m_line_record[i - 1].line_num - 1;
       }
    }

  /*  Let's walk from line m_line_num up to line_num - 1, without
      copying any line.  */
  while (m_line_num < line_num - 1)
    if (!goto_next_line ())
      return false;

  /* The line we want is the next one.  Let's read it.  */
  return get_next_line (line, line_len);
}

/* Return the physical source line that corresponds to FILE_PATH/LINE.
   The line is not nul-terminated.  The returned pointer is only
   valid until the next call of location_get_source_line.
   Note that the line can contain several null characters,
   so the returned value's length has the actual length of the line.
   If the function fails, a NULL char_span is returned.  */

char_span
file_cache::get_source_line (const char *file_path, int line)
{
  char *buffer = NULL;
  ssize_t len;

  if (line == 0)
    return char_span (NULL, 0);

  if (file_path == NULL)
    return char_span (NULL, 0);

  file_cache_slot *c = lookup_or_add_file (file_path);
  if (c == NULL)
    return char_span (NULL, 0);

  bool read = c->read_line_num (line, &buffer, &len);
  if (!read)
    return char_span (NULL, 0);

  return char_span (buffer, len);
}

char_span
file_cache::get_source_file_content (const char *file_path)
{
  file_cache_slot *c = lookup_or_add_file (file_path);
  if (c == nullptr)
    return char_span (nullptr, 0);
  return c->get_full_file_content ();
}

/* Find the closest cached linemarker for a given SOURCE_LINE and SOURCE_NAME.

   Closest is defined by the smallest distance between the cached source line
   and the given source line (i.e. the nearest left neighbor or exact match).
   If we can safely determine that the cached linemarker is the best candidate,
   return true, otherwise false.  If we have a valid match, store the linemarker
   physical line number in OUT_LINEMARKER_LINE and the referenced source line
   in OUT_LINEMARKER_SOURCE_LINE.

   If we are certain that the candidate not the best because we know
   about more linemarkers after, set OUT_LINEMARKER_LINE to the line of the
   last known linemarker and OUT_LINEMARKER_SOURCE_LINE to 0.
   This way, the caller does not have to rescan lines.  */

bool
linemarker_cache::get_closest_linemarker (
  const char *source_name, int source_line, int *out_linemarker_line,
  int *out_linemarker_source_line) const
{
  *out_linemarker_source_line = 0;
  *out_linemarker_line = 0;

  // get sorted list of linemarkers for the given source file from cache
  vec<linemarker_cache_entry *, va_heap> *linemarkers
    = m_linemarkers_by_source_name->get (source_name);
  if (!linemarkers)
    return false;
  if (linemarkers->length () == 0)
    return false;

  // perform a binary search to find the nearest left neighbor or exact match
  int left = 0, right = linemarkers->length () - 1;
  while (left <= right)
    {
      int mid = left + (right - left) / 2;
      if ((*linemarkers)[mid]->source_line > source_line)
       {
	 right = mid - 1;
       }
      else
       {
	 left = mid + 1;
       }
    }
  if (right < 0)
    return false;

  *out_linemarker_source_line = (*linemarkers)[right]->source_line;
  *out_linemarker_line = (*linemarkers)[right]->line;

  // If there is a linemarker for any file above the candidate, we can
  // check if the target source line falls in the range between.
  // If so, the candidate is the best.
  if (m_linemarkers.length () > (*linemarkers)[right]->record_idx + 1)
    {
      linemarker_cache_entry *next_lm
	= m_linemarkers[(*linemarkers)[right]->record_idx + 1];
      size_t lines_to_next_lm = next_lm->line - (*linemarkers)[right]->line - 1;
      size_t offset = source_line - (*linemarkers)[right]->source_line;
      if (offset < lines_to_next_lm)
       return true;
      else
       {
	 // we know this candidate cannot be the right one
	 // because the space between the candidate and the next linemarker
	 // is not large enough for the offset.
	 *out_linemarker_source_line = 0;
	 *out_linemarker_line = 0;
       }
    }

  return false;
}

/* Add a linemarker to the linemarker record in the file_cache_slot  **/
void
linemarker_cache::add_linemarker_unique (char_span source_name,
							  int line,
							  int source_line)
{
  if (line <= get_max_linemarker_line ())
    return; // seen already
  set_max_linemarker_line (line);

  // first, add the linemarker to the sorted record along with its index
  linemarker_cache_entry *entry
    = new linemarker_cache_entry{source_name, line, source_line,
				 m_linemarkers.length ()};

  m_linemarkers.safe_push (entry);

  // then, link the entry to the source_file based lookup table,
  // creating the table entry if it doesn't exist yet
  vec<linemarker_cache_entry *, va_heap> *linemarkers
    = m_linemarkers_by_source_name->get (entry->source_name);
  if (!linemarkers)
    {
      vec<linemarker_cache_entry *, va_heap> linemarkers_vec
	= vec<linemarker_cache_entry *, va_heap> ();
      linemarkers_vec.create (1);
      linemarkers_vec.safe_push (entry);
      m_linemarkers_by_source_name->put (entry->source_name, linemarkers_vec);
    }
  else
    {
      linemarkers->safe_push (entry);
    }
}

/* Memoize a result line for get_source_line_preprocessed calls.  */
void
linemarker_cache::add_result_line (const char *source_name,
						    int source_line,
						    int result_line)
{
  m_result_lines_by_source->put (string_int_pair (xstrdup (source_name),
						  source_line),
				 result_line);
}

/* Return a memoized line number for the given SOURCE_NAME and SOURCE_LINE.
   If no result is cached, return 0.
   The cached line number is the physical line which is referenced by
   the cached linemarker for these inputs.  */
int
linemarker_cache::get_result_line (const char *source_name,
						    int source_line) const
{
  int *cached_line = m_result_lines_by_source->get (
    string_int_pair (source_name, source_line));
  return cached_line ? *cached_line : 0;
}

/* Return true if LINE is a linemarker for the given SOURCE_NAME.
   Linemarkers are of the form:
   # LINENUM "SOURCE_NAME" [FLAGS]
   Store the referenced line number in OUT_LINE_NUM.
   If it is any linemarker, even for a different file, write the file name
   out to OUT_LINEMARKER_SOURCE_NAME.  */
static bool
is_linemarker_for_file (char_span line, const char *source_name,
			int *out_line_num,
			char_span *out_linemarker_source_name)
{
  // skip leading whitespace
  size_t i = 0;
  while (line.length () > i && ISBLANK (line[i]))
    ++i;

  // a linemarker starts with '# ' followed by a line number
  if (line.length () <= i + 2 || line[i] != '#' || line[i + 1] != ' '
      || !ISDIGIT (line[i + 2]))
    return false;

  *out_line_num = atoi (line.get_buffer () + i + 2);

  // find the leading quote of the source name
  for (i += 3; i < line.length () && line[i] != '"'; ++i)
    ;
  if (i >= line.length ())
    return false;

  // find the trailing quote of the source name
  size_t source_name_start = i + 1;
  size_t j = source_name_start;
  for (; j < line.length () && line[j] != '"'; ++j)
    ;
  if (j >= line.length ())
    return false;

  size_t source_name_length = j - source_name_start;
  *out_linemarker_source_name = line.subspan (source_name_start,
					      source_name_length);

  // the linemarker is only for SOURCE_NAME if the names match exactly
  if (strlen (source_name) != source_name_length)
    return false;
  return memcmp (out_linemarker_source_name->get_buffer (), source_name,
		 source_name_length) == 0;
}

/* Return the physical source line that corresponds to SOURCE_NAME/LINE.
   Read the line from the preprocessed file at FILE_PATH.
   The line is not nul-terminated.  The returned pointer is only
   valid until the next call of get_source_line.
   Note that the line can contain several null characters,
   so the returned value's length has the actual length of the line.
   If the function fails, a NULL char_span is returned.

   If we for example want to get line 7 of file.cpp from the preprocessed
   output, the corresponding line marker might look like this:
   # 5 "file.cpp"    // line 2050 of the preprocessed file
   int func ()
   {
     int a = 4;
     int b = 5;

   This means that line 2051 of the preprocessed file is line 5 of the
   original file.cpp.  So to get line 7 of file.cpp we have to read line
   2053 of the preprocessed file.  */

char_span
file_cache::get_source_line_preprocessed (const char *source_name,
					  const char *file_path, int line)
{
  char *buffer = NULL;
  ssize_t len;

  if (line == 0)
    return char_span (NULL, 0);

  file_cache_slot *c = lookup_or_add_file (file_path);
  if (c == NULL)
    return char_span (NULL, 0);

  // return memoized result if available
  int cached_line = m_linemarker_cache->get_result_line (source_name, line);
  if (cached_line != 0)
    {
      bool read = c->read_line_num (cached_line, &buffer, &len);
      if (read)
       return char_span (buffer, len);
    }

  // attempt to find a linemarker in the cache
  int linemarker_line = 0; // the physical line num of the candidate
  int linemarker_loc = 0;  // the referenced source line num of the candidate
  bool is_best
    = m_linemarker_cache->get_closest_linemarker (source_name, line,
						  &linemarker_line,
						  &linemarker_loc);

  // we continue reading from (highest) cached location if the potential
  // candidate is not the best already
  int current_line = m_linemarker_cache->get_max_linemarker_line () + 1;
  char_span linemarker_source_name = char_span (NULL, 0);
  int linemarker_source_line = 0;
  bool is_match = false;
  while (!is_best && c->read_line_num (current_line, &buffer, &len))
    {
      linemarker_source_name = char_span (NULL, 0);
      linemarker_source_line = 0;
      is_match = is_linemarker_for_file (char_span (buffer, len), source_name,
					 &linemarker_source_line,
					 &linemarker_source_name);

      if (linemarker_source_name)
       {
	 m_linemarker_cache->add_linemarker_unique (linemarker_source_name,
						    current_line,
						    linemarker_source_line);
	 if (linemarker_line > 0 && linemarker_loc > 0)
	    {
	      // if our last candidate fits the range to the next linemarker,
	      // we can stop searching
	      int lines_to_next_lm = current_line - linemarker_line - 1;
	      int offset = line - linemarker_loc;
	      if (offset < lines_to_next_lm)
		break;
	      else
		{
		  // reset the candidate if we have passed the range
		  linemarker_line = 0;
		  linemarker_loc = 0;
		}
	    }
	 if (is_match)
	    {
	      // new candidate
	      linemarker_line = current_line;
	      linemarker_loc = linemarker_source_line;
	    }
       }
      ++current_line;
    }

  if (linemarker_line == 0 || linemarker_loc == 0)
    return char_span (NULL, 0);

  // we have a matching linemarker, read the indicated line
  size_t physical_line = linemarker_line + (line - linemarker_loc) + 1;
  bool read = c->read_line_num (physical_line, &buffer, &len);
  if (!read)
    return char_span (NULL, 0);

  // memoize result line
  m_linemarker_cache->add_result_line (source_name, line, physical_line);
  return char_span (buffer, len);
}

/* Get the source line for FILE_PATH/LINE.  When compiling preprocessed input,
   read the line from the preprocessed input file instead, so that diagnostics
   remain correct when the original source file is unavailable (e.g. within a
   compile cluster) or has changed since preprocessing.  */

char_span
file_cache::get_source_line_maybe_preprocessed (const char *file_path, int line)
{
  if (m_is_preprocessed && m_main_input_file_path != nullptr)
    return get_source_line_preprocessed (file_path, m_main_input_file_path,
					 line);
  return get_source_line (file_path, line);
}

#if CHECKING_P

namespace selftest {

 using temp_source_file = ::selftest::temp_source_file;

/* Verify reading of a specific line LINENUM in TMP, FC.  */

static void
check_line (temp_source_file &tmp, file_cache &fc, int linenum)
{
  char_span line = fc.get_source_line (tmp.get_filename (), linenum);
  int n;
  const char *b = line.get_buffer ();
  size_t l = line.length ();
  char buf[5];
  ASSERT_LT (l, 5);
  memcpy (buf, b, l);
  buf[l] = '\0';
  ASSERT_TRUE (sscanf (buf, "%d", &n) == 1);
  ASSERT_EQ (n, linenum);
}

/* Test file cache replacement.  */

static void
test_replacement ()
{
  const int maxline = 1000;

  char *vec = XNEWVEC (char, maxline * 5);
  char *p = vec;
  int i;
  for (i = 1; i <= maxline; i++)
    p += sprintf (p, "%d\n", i);

  temp_source_file tmp (SELFTEST_LOCATION, ".txt", vec);
  free (vec);
  file_cache fc;

  for (i = 2; i <= maxline; i++)
    {
      check_line (tmp, fc, i);
      check_line (tmp, fc, i - 1);
      if (i >= 10)
	check_line (tmp, fc, i - 9);
      if (i >= 350) /* Exceed the look behind cache.  */
	check_line (tmp, fc, i - 300);
    }
  for (i = 5; i <= maxline; i += 100)
    check_line (tmp, fc, i);
  for (i = 1; i <= maxline; i++)
    check_line (tmp, fc, i);
}

/* Verify reading of input files (e.g. for caret-based diagnostics).  */

static void
test_reading_source_line ()
{
  /* Create a tempfile and write some text to it.  */
  temp_source_file tmp (SELFTEST_LOCATION, ".txt",
			"01234567890123456789\n"
			"This is the test text\n"
			"This is the 3rd line");
  file_cache fc;

  /* Read back a specific line from the tempfile.  */
  char_span source_line = fc.get_source_line (tmp.get_filename (), 3);
  ASSERT_TRUE (source_line);
  ASSERT_TRUE (source_line.get_buffer () != NULL);
  ASSERT_EQ (20, source_line.length ());
  ASSERT_TRUE (!strncmp ("This is the 3rd line",
			 source_line.get_buffer (), source_line.length ()));

  source_line = fc.get_source_line (tmp.get_filename (), 2);
  ASSERT_TRUE (source_line);
  ASSERT_TRUE (source_line.get_buffer () != NULL);
  ASSERT_EQ (21, source_line.length ());
  ASSERT_TRUE (!strncmp ("This is the test text",
			 source_line.get_buffer (), source_line.length ()));

  source_line = fc.get_source_line (tmp.get_filename (), 4);
  ASSERT_FALSE (source_line);
  ASSERT_TRUE (source_line.get_buffer () == NULL);
}

/* Verify reading from buffers (e.g. for sarif-replay).  */

static void
test_reading_source_buffer ()
{
  const char *text = ("01234567890123456789\n"
		      "This is the test text\n"
		      "This is the 3rd line");
  const char *filename = "foo.txt";
  file_cache fc;
  fc.add_buffered_content (filename, text, strlen (text));

  /* Read back a specific line from the tempfile.  */
  char_span source_line = fc.get_source_line (filename, 3);
  ASSERT_TRUE (source_line);
  ASSERT_TRUE (source_line.get_buffer () != NULL);
  ASSERT_EQ (20, source_line.length ());
  ASSERT_TRUE (!strncmp ("This is the 3rd line",
			 source_line.get_buffer (), source_line.length ()));

  source_line = fc.get_source_line (filename, 2);
  ASSERT_TRUE (source_line);
  ASSERT_TRUE (source_line.get_buffer () != NULL);
  ASSERT_EQ (21, source_line.length ());
  ASSERT_TRUE (!strncmp ("This is the test text",
			 source_line.get_buffer (), source_line.length ()));

  source_line = fc.get_source_line (filename, 4);
  ASSERT_FALSE (source_line);
  ASSERT_TRUE (source_line.get_buffer () == NULL);
}

/* Verify reading of preprocessed input files
   (e.g. for caret-based diagnostics).  */

static void
test_parsing_linemarker ()
{
  auto assert_is_linemarker_for_file = [] (const ::selftest::location &loc,
					   const char *buf,
					   const char *expected_file_name,
					   int expected_line_num)
  {
    int line_num;
    char_span file_name (nullptr, 0);
    bool result = is_linemarker_for_file (char_span (buf, strlen (buf)),
					  expected_file_name,
					  &line_num, &file_name);
    ASSERT_TRUE_AT (loc, result);
    ASSERT_EQ_AT (loc, line_num, expected_line_num);
    ASSERT_TRUE_AT (loc, file_name);
    char *actual_file_name = file_name.xstrdup ();
    ASSERT_STREQ_AT (loc, expected_file_name, actual_file_name);
    free (actual_file_name);
  };
#define ASSERT_IS_LINEMARKER_FOR_FILE(BUF, EXPECTED_FILENAME, EXPECTED_LINE_NUM) \
  SELFTEST_BEGIN_STMT							\
    assert_is_linemarker_for_file (SELFTEST_LOCATION, (BUF),		\
				   (EXPECTED_FILENAME), (EXPECTED_LINE_NUM)); \
  SELFTEST_END_STMT

  /* EXPECTED_PARSED_NAME asserts the source name parsed out of the linemarker
     for cases where it does not match the file we search for; it is nullptr
     when the input is not a linemarker at all.  */
  auto assert_is_not_linemarker_for_file
    = [] (const ::selftest::location &loc, const char *buf,
	  const char *file_to_match, const char *expected_parsed_name)
  {
    int line_num;
    char_span file_name (nullptr, 0);
    bool result = is_linemarker_for_file (char_span (buf, strlen (buf)),
					  file_to_match, &line_num, &file_name);
    ASSERT_FALSE_AT (loc, result);
    if (expected_parsed_name)
      {
	ASSERT_TRUE_AT (loc, file_name);
	char *actual_file_name = file_name.xstrdup ();
	ASSERT_STREQ_AT (loc, expected_parsed_name, actual_file_name);
	free (actual_file_name);
      }
    else
      ASSERT_FALSE_AT (loc, file_name);
  };
#define ASSERT_IS_NOT_LINEMARKER_FOR_FILE(BUF, FILENAME, EXPECTED_PARSED_NAME) \
  SELFTEST_BEGIN_STMT							\
    assert_is_not_linemarker_for_file (SELFTEST_LOCATION, (BUF), (FILENAME), \
				       (EXPECTED_PARSED_NAME));		\
  SELFTEST_END_STMT

  ASSERT_IS_LINEMARKER_FOR_FILE ("# 112 \"test.cpp\"\n", "test.cpp", 112);

  /* Linemarker but for a different file.  */
  ASSERT_IS_NOT_LINEMARKER_FOR_FILE ("# 23 \"test.hpp\"\n", "test.h",
				     "test.hpp");
  ASSERT_IS_NOT_LINEMARKER_FOR_FILE ("# 23 \"test.h\"\n", "test.hpp",
				     "test.h");

  /* Not a linemarker.  */
  ASSERT_IS_NOT_LINEMARKER_FOR_FILE ("int main () \n", "test.cpp", nullptr);

  /* Linemarker with flags.  */
  ASSERT_IS_LINEMARKER_FOR_FILE ("# 23 \"test.h\" 1\n", "test.h", 23);

  /* Malformed linemarkers.  */
  ASSERT_IS_NOT_LINEMARKER_FOR_FILE ("# 23 \"test.h   \n", "test.h", nullptr);
  ASSERT_IS_NOT_LINEMARKER_FOR_FILE ("# 2 test.h\n", "test.h", nullptr);
  ASSERT_IS_NOT_LINEMARKER_FOR_FILE ("#  23 \"test.h\"\n", "test.h", nullptr);

  /* Linemarker not starting at beginning of line, spaces and tabs.  */
  ASSERT_IS_LINEMARKER_FOR_FILE ("      # 23 \"test.hpp\"\n", "test.hpp", 23);

#undef ASSERT_IS_LINEMARKER_FOR_FILE
#undef ASSERT_IS_NOT_LINEMARKER_FOR_FILE
}

static void
test_linemarker_cache ()
{
  linemarker_cache cache;

  // Represents a file like
  // # 1 "test.cpp" 1
  // # 1 "test.cpp"
  // content
  // # 1 "test.h" 1
  // # 2 "test.h"
  // ...
  // # 35 "test.h"
  cache.add_linemarker_unique (char_span ("test.cpp", 8), 1, 1);
  cache.add_linemarker_unique (char_span ("test.cpp", 8), 2, 1);

  int line_num = 0;
  int source_line_num = 0;

  /* Matching linemarkers.  */
  bool best
    = cache.get_closest_linemarker ("test.cpp", 4, &line_num,
				    &source_line_num);
  // not surely the best but a match
  // because there are no further linemarkers known yet
  ASSERT_FALSE (best);
  ASSERT_EQ (2, line_num);
  ASSERT_EQ (1, source_line_num);

  // add more linemarkers
  cache.add_linemarker_unique (char_span ("test.h", 6), 5, 2);
  cache.add_linemarker_unique (char_span ("test.h", 6), 15, 35);

  // repeat previous test but with more cache entries
  best
    = cache.get_closest_linemarker ("test.cpp", 1, &line_num,
				    &source_line_num);
  // best because there is room for one line before the next linemarker
  ASSERT_TRUE (best);
  // left-nearest neighbor, i.e. the last linemarker before the source line
  ASSERT_EQ (2, line_num);
  ASSERT_EQ (1, source_line_num);

  best
    = cache.get_closest_linemarker ("test.cpp", 4, &line_num,
				    &source_line_num);
  // not the best because there are linemarkers after and the
  // space between is not enough for the source line offset
  ASSERT_FALSE (best);
  ASSERT_EQ (0, line_num);
  ASSERT_EQ (0, source_line_num);

  best = cache.get_closest_linemarker ("test.h", 10, &line_num,
				       &source_line_num);
  // best because there are 9 lines between the linemarker and the next
  // We can target source line offsets between 0 and 8
  // and the offset is 8
  ASSERT_TRUE (best);
  ASSERT_EQ (5, line_num);
  ASSERT_EQ (2, source_line_num);
  best = cache.get_closest_linemarker ("test.h", 11, &line_num,
				       &source_line_num);
  // one source line further already falls on the next linemarker
  ASSERT_FALSE (best);
  ASSERT_EQ (0, line_num);
  ASSERT_EQ (0, source_line_num);

  best = cache.get_closest_linemarker ("test.h", 40, &line_num,
				       &source_line_num);
  // no linemarker in the cache after this, so we would need to scan further
  ASSERT_FALSE (best);
  ASSERT_EQ (15, line_num);
  ASSERT_EQ (35, source_line_num);

  /* No match.  */
  best = cache.get_closest_linemarker ("test.h", 1, &line_num,
				       &source_line_num);
  // no left-nearest neighbor
  ASSERT_FALSE (best);
  ASSERT_EQ (0, line_num);
  ASSERT_EQ (0, source_line_num);

  best = cache.get_closest_linemarker ("no_match.cpp", 3, &line_num,
				       &source_line_num);
  ASSERT_FALSE (best);
  ASSERT_EQ (0, line_num);
  ASSERT_EQ (0, source_line_num);
}

static void
test_reading_source_line_preprocessed ()
{
  /* Create a tempfile and write some valid preprocessor output.  */
  temp_source_file tmp (SELFTEST_LOCATION, ".cpp.ii",
			"# 1 \"test.cpp\"\n"
			"# 1 \"test.cpp\"\n"
			"# 1 \"test.h\" 1\n"
			"void test_func () \n"
			"# 35 \"test.h\"\n"
			"    do_something_else ();\n"
			"}\n"
			"# 35 \"test.hpp\"\n"
			"    do_nothing ();\n"
			"}\n"
			"# 2 \"test.cpp\" 2\n"
			"\n"
			"int main () \n"
			"    do_something ();\n"
			"\n"
			"    int i = 5;\n"
			"    unsigned j = 3;\n"
			"    if (i > j)\n"
			"    return 0;\n"
			"\n"
			"# 38 \"test.h\"\n"
			"    random_func ();\n"
			"    test_func ();\n"
			"}\n");
  file_cache fc;

  // Perform all tests twice to verify memoized calls behave the same
  for (int i = 0; i < 2; i++)
    {
      /* Read back a specific line from the tempfile.  */
      char_span source_line
	= fc.get_source_line_preprocessed ("test.cpp", tmp.get_filename (), 4);
      ASSERT_TRUE (source_line);
      ASSERT_TRUE (source_line.get_buffer () != NULL);
      ASSERT_EQ (20, source_line.length ());
      ASSERT_TRUE (!strncmp ("    do_something ();", source_line.get_buffer (),
			     source_line.length ()));

      source_line
	= fc.get_source_line_preprocessed ("test.h", tmp.get_filename (), 35);
      ASSERT_TRUE (source_line);
      ASSERT_TRUE (source_line.get_buffer () != NULL);
      ASSERT_EQ (25, source_line.length ());
      ASSERT_TRUE (!strncmp ("    do_something_else ();",
			     source_line.get_buffer (), source_line.length ()));

      source_line
	= fc.get_source_line_preprocessed ("test.h", tmp.get_filename (), 39);
      ASSERT_TRUE (source_line);
      ASSERT_TRUE (source_line.get_buffer () != NULL);
      ASSERT_EQ (17, source_line.length ());
      ASSERT_TRUE (!strncmp ("    test_func ();", source_line.get_buffer (),
			     source_line.length ()));

      source_line
	= fc.get_source_line_preprocessed ("test.hpp", tmp.get_filename (), 35);
      ASSERT_TRUE (source_line);
      ASSERT_TRUE (source_line.get_buffer () != NULL);
      ASSERT_EQ (18, source_line.length ());
      ASSERT_TRUE (!strncmp ("    do_nothing ();", source_line.get_buffer (),
			     source_line.length ()));

      // file not present in preprocessor output
      source_line
	= fc.get_source_line_preprocessed ("other.h", tmp.get_filename (), 4);
      ASSERT_FALSE (source_line);
      ASSERT_TRUE (source_line.get_buffer () == NULL);

      // empty lines omitted by preprocessor
      source_line
	= fc.get_source_line_preprocessed ("test.h", tmp.get_filename (), 2);
      ASSERT_FALSE (source_line);
      ASSERT_TRUE (source_line.get_buffer () == NULL);
    }

  // Verify that the cache is working as expected
  // line not previously read but all linemarkers are in the cache
  char_span source_line
    = fc.get_source_line_preprocessed ("test.cpp", tmp.get_filename (), 6);
  ASSERT_TRUE (source_line);
  ASSERT_TRUE (source_line.get_buffer () != NULL);
  ASSERT_TRUE (!strncmp ("    int i = 5;", source_line.get_buffer (),
			 source_line.length ()));
}

/* Run all of the selftests within this file.  */

void
file_cache_cc_tests ()
{
  test_reading_source_line ();
  test_reading_source_buffer ();
  test_replacement ();
  test_parsing_linemarker ();
  test_linemarker_cache ();
  test_reading_source_line_preprocessed ();
}

} // namespace selftest

#endif /* CHECKING_P */

} // namespace diagnostics
