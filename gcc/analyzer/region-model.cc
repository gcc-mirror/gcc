/* Classes for modeling the state of memory.
   Copyright (C) 2019-2026 Free Software Foundation, Inc.
   Contributed by David Malcolm <dmalcolm@redhat.com>.

This file is part of GCC.

GCC is free software; you can redistribute it and/or modify it
under the terms of the GNU General Public License as published by
the Free Software Foundation; either version 3, or (at your option)
any later version.

GCC is distributed in the hope that it will be useful, but
WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
General Public License for more details.

You should have received a copy of the GNU General Public License
along with GCC; see the file COPYING3.  If not see
<http://www.gnu.org/licenses/>.  */

#define INCLUDE_ALGORITHM
#include "analyzer/common.h"

#include "ordered-hash-map.h"
#include "options.h"
#include "cgraph.h"
#include "cfg.h"
#include "sbitmap.h"
#include "diagnostics/event-id.h"
#include "stringpool.h"
#include "attribs.h"
#include "tree-object-size.h"
#include "gimple-ssa.h"
#include "tree-phinodes.h"
#include "tree-ssa-operands.h"
#include "ssa-iterators.h"
#include "target.h"
#include "calls.h"
#include "is-a.h"
#include "gcc-rich-location.h"
#include "gcc-urlifier.h"
#include "diagnostics/sarif-sink.h"
#include "tree-pretty-print.h"
#include "fold-const.h"
#include "selftest-tree.h"
#include "context.h"
#include "channels.h"
#include "value-relation.h"
#include "range-op.h"
#include "ipa-utils.h"
#include "gimple-iterator.h"
#include "gimple-fold.h"
#include "attr-fnspec.h"

#include "diagnostics/markup.h"
#include "text-art/tree-widget.h"

#include "analyzer/analyzer-logging.h"
#include "analyzer/supergraph.h"
#include "analyzer/call-string.h"
#include "analyzer/program-point.h"
#include "analyzer/store.h"
#include "analyzer/region-model.h"
#include "analyzer/constraint-manager.h"
#include "analyzer/sm.h"
#include "analyzer/pending-diagnostic.h"
#include "analyzer/region-model-reachability.h"
#include "analyzer/analyzer-selftests.h"
#include "analyzer/program-state.h"
#include "analyzer/call-summary.h"
#include "analyzer/checker-event.h"
#include "analyzer/checker-path.h"
#include "analyzer/feasible-graph.h"
#include "analyzer/record-layout.h"
#include "analyzer/function-set.h"
#include "analyzer/state-transition.h"

#if ENABLE_ANALYZER

namespace ana {

static bool
unusable_in_infinite_loop_constraint_p (const svalue *sval);

/* Dump T to PP in language-independent form, for debugging/logging/dumping
   purposes.  */

void
dump_tree (pretty_printer *pp, tree t)
{
  dump_generic_node (pp, t, 0, TDF_SLIM, 0);
}

/* Dump T to PP in language-independent form in quotes, for
   debugging/logging/dumping purposes.  */

void
dump_quoted_tree (pretty_printer *pp, tree t)
{
  pp_begin_quote (pp, pp_show_color (pp));
  dump_tree (pp, t);
  pp_end_quote (pp, pp_show_color (pp));
}

/* Equivalent to pp_printf (pp, "%qT", t), to avoid nesting pp_printf
   calls within other pp_printf calls.

   default_tree_printer handles 'T' and some other codes by calling
     dump_generic_node (pp, t, 0, TDF_SLIM, 0);
   dump_generic_node calls pp_printf in various places, leading to
   garbled output.

   Ideally pp_printf could be made to be reentrant, but in the meantime
   this function provides a workaround.  */

void
print_quoted_type (pretty_printer *pp, tree t)
{
  if (!t)
    return;
  pp_begin_quote (pp, pp_show_color (pp));
  dump_generic_node (pp, t, 0, TDF_SLIM, 0);
  pp_end_quote (pp, pp_show_color (pp));
}

/* Print EXPR to PP, without quotes.
   For use within svalue::maybe_print_for_user
   and region::maybe_print_for_user. */

void
print_expr_for_user (pretty_printer *pp, tree expr)
{
  /* Workaround for C++'s lang_hooks.decl_printable_name,
     which unhelpfully (for us) prefixes the decl with its
     type.  */
  if (DECL_P (expr))
    dump_generic_node (pp, expr, 0, TDF_SLIM, 0);
  else
    pp_printf (pp, "%E", expr);
}

/* class region_to_value_map.  */

/* Assignment operator for region_to_value_map.  */

region_to_value_map &
region_to_value_map::operator= (const region_to_value_map &other)
{
  m_hash_map.empty ();
  for (auto iter : other.m_hash_map)
    {
      const region *reg = iter.first;
      const svalue *sval = iter.second;
      m_hash_map.put (reg, sval);
    }
  return *this;
}

/* Equality operator for region_to_value_map.  */

bool
region_to_value_map::operator== (const region_to_value_map &other) const
{
  if (m_hash_map.elements () != other.m_hash_map.elements ())
    return false;

  for (auto iter : *this)
    {
      const region *reg = iter.first;
      const svalue *sval = iter.second;
      const svalue * const *other_slot = other.get (reg);
      if (other_slot == nullptr)
	return false;
      if (sval != *other_slot)
	return false;
    }

  return true;
}

/* Generate a JSON value for this region_to_value_map.
   This is intended for debugging the analyzer rather than
   serialization.  */

std::unique_ptr<json::object>
region_to_value_map::to_json () const
{
  auto map_obj = std::make_unique<json::object> ();

  auto_vec<const region *> regs;
  for (iterator iter = begin (); iter != end (); ++iter)
    regs.safe_push ((*iter).first);
  regs.qsort (region::cmp_ptr_ptr);

  unsigned i;
  const region *reg;
  FOR_EACH_VEC_ELT (regs, i, reg)
    {
      label_text reg_desc = reg->get_desc ();
      const svalue *sval = *get (reg);
      map_obj->set (reg_desc.get (), sval->to_json ());
    }

  return map_obj;
}

std::unique_ptr<text_art::tree_widget>
region_to_value_map::
make_dump_widget (symbolic::node_dump_state &nds) const
{
  if (is_empty ())
    return nullptr;

  std::unique_ptr<text_art::tree_widget> w
    (text_art::tree_widget::make (nds, "Dynamic Extents"));

  auto_vec<const region *> regs;
  for (iterator iter = begin (); iter != end (); ++iter)
    regs.safe_push ((*iter).first);
  regs.qsort (region::cmp_ptr_ptr);

  unsigned i;
  const region *reg;
  FOR_EACH_VEC_ELT (regs, i, reg)
    {
      pretty_printer the_pp;
      pretty_printer * const pp = &the_pp;
      pp_format_decoder (pp) = default_tree_printer;
      const bool simple = true;

      reg->dump_to_pp (pp, simple);
      pp_string (pp, ": ");
      const svalue *sval = *get (reg);
      sval->dump_to_pp (pp, true);
      w->add_child (text_art::tree_widget::make (nds, pp));
    }
  return w;
}

/* Attempt to merge THIS with OTHER, writing the result
   to OUT.

   For now, write (region, value) mappings that are in common between THIS
   and OTHER to OUT, effectively taking the intersection.

   Reject merger of different values.  */

bool
region_to_value_map::can_merge_with_p (const region_to_value_map &other,
				       region_to_value_map *out) const
{
  for (auto iter : *this)
    {
      const region *iter_reg = iter.first;
      const svalue *iter_sval = iter.second;
      const svalue * const * other_slot = other.get (iter_reg);
      if (other_slot)
	{
	  if (iter_sval == *other_slot)
	    out->put (iter_reg, iter_sval);
	  else
	    return false;
	}
    }
  return true;
}

/* Purge any state involving SVAL.  */

void
region_to_value_map::purge_state_involving (const symbolic::node &node)
{
  auto_vec<const region *> to_purge;
  for (auto iter : *this)
    {
      const region *iter_reg = iter.first;
      const svalue *iter_sval = iter.second;
      if (iter_reg->involves_p (node) || iter_sval->involves_p (node))
	to_purge.safe_push (iter_reg);
    }
  for (auto iter : to_purge)
    m_hash_map.remove (iter);
}

// struct exception_node

bool
exception_node::operator== (const exception_node &other) const
{
  return (m_exception_sval == other.m_exception_sval
	  && m_typeinfo_sval == other.m_typeinfo_sval
	  && m_destructor_sval == other.m_destructor_sval);
}

DEBUG_FUNCTION void
exception_node::dump () const
{
  symbolic::dump_node_tree_to_stderr<exception_node> (*this);
}

void
exception_node::dump_to_logger (logger &log) const
{
  symbolic::dump_node_tree_to_logger<exception_node> (*this, log);
}

std::unique_ptr<json::object>
exception_node::to_json () const
{
  auto obj = std::make_unique<json::object> ();
  obj->set ("exception", m_exception_sval->to_json ());
  obj->set ("typeinfo", m_typeinfo_sval->to_json ());
  obj->set ("destructor", m_destructor_sval->to_json ());
  return obj;
}

std::unique_ptr<text_art::tree_widget>
exception_node::make_dump_widget (symbolic::node_dump_state &nds) const
{
  using text_art::tree_widget;
  std::unique_ptr<tree_widget> w
    (tree_widget::from_fmt (nds, nullptr, "Exception Node"));

  w->add_child (m_exception_sval->make_dump_widget (nds, "exception"));
  w->add_child (m_typeinfo_sval->make_dump_widget (nds, "typeinfo"));
  w->add_child (m_destructor_sval->make_dump_widget (nds, "destructor"));

  return w;
}

tree
exception_node::maybe_get_type () const
{
  return m_typeinfo_sval->maybe_get_type_from_typeinfo ();
}

void
exception_node::add_to_reachable_regions (reachable_regions &regs) const
{
  regs.handle_value (*m_exception_sval);
  regs.handle_value (*m_typeinfo_sval);
  regs.handle_value (*m_destructor_sval);
}

/* class region_model.  */

/* Ctor for region_model: construct an "empty" model.  */

region_model::region_model (symbolic::node_manager &node_mgr)
: m_node_mgr (node_mgr),
  m_mgr (&node_mgr.get_region_model_manager ()),
  m_store (node_mgr),
  m_current_frame (nullptr),
  m_thrown_exceptions_stack (),
  m_caught_exceptions_stack (),
  m_dynamic_extents ()
{
  m_constraints = new constraint_manager (m_mgr);
}

/* region_model's copy ctor.  */

region_model::region_model (const region_model &other)
: m_node_mgr (other.m_node_mgr),
  m_mgr (other.m_mgr),
  m_store (other.m_store),
  m_constraints (new constraint_manager (*other.m_constraints)),
  m_current_frame (other.m_current_frame),
  m_thrown_exceptions_stack (other.m_thrown_exceptions_stack),
  m_caught_exceptions_stack (other.m_caught_exceptions_stack),
  m_dynamic_extents (other.m_dynamic_extents)
{
}

/* region_model's dtor.  */

region_model::~region_model ()
{
  delete m_constraints;
}

/* region_model's assignment operator.  */

region_model &
region_model::operator= (const region_model &other)
{
  /* m_mgr is const.  */
  gcc_assert (m_mgr == other.m_mgr);

  m_store = other.m_store;

  delete m_constraints;
  m_constraints = new constraint_manager (*other.m_constraints);

  m_current_frame = other.m_current_frame;

  m_thrown_exceptions_stack = other.m_thrown_exceptions_stack;
  m_caught_exceptions_stack = other.m_caught_exceptions_stack;

  m_dynamic_extents = other.m_dynamic_extents;

  return *this;
}

/* Equality operator for region_model.

   Amongst other things this directly compares the stores and the constraint
   managers, so for this to be meaningful both this and OTHER should
   have been canonicalized.  */

bool
region_model::operator== (const region_model &other) const
{
  /* We can only compare instances that use the same manager.  */
  gcc_assert (m_mgr == other.m_mgr);

  if (m_store != other.m_store)
    return false;

  if (*m_constraints != *other.m_constraints)
    return false;

  if (m_current_frame != other.m_current_frame)
    return false;

  if (m_thrown_exceptions_stack != other.m_thrown_exceptions_stack)
    return false;
  if (m_caught_exceptions_stack != other.m_caught_exceptions_stack)
    return false;

  if (m_dynamic_extents != other.m_dynamic_extents)
    return false;

  gcc_checking_assert (hash () == other.hash ());

  return true;
}

/* Generate a hash value for this region_model.  */

hashval_t
region_model::hash () const
{
  hashval_t result = m_store.hash ();
  result ^= m_constraints->hash ();
  return result;
}

/* Dump a tree-like representation of this region_model to stderr.  */

DEBUG_FUNCTION void
region_model::dump () const
{
  symbolic::dump_node_tree_to_stderr<region_model> (*this);
}

/* Dump a tree-like representation of this region_model to PP.  */

void
region_model::dump_to_pp (pretty_printer *pp) const
{
  text_art::theme *theme = global_dc->get_diagram_theme ();
  symbolic::dump_node_tree_to_pp<region_model> (*this, theme, pp, true, true);
}

/* Dump a tree-like representation of this region_model to LOG.  */

void
region_model::dump_to_logger (logger &log) const
{
  symbolic::dump_node_tree_to_logger<region_model> (*this, log);
}

/* Generate a JSON value for this region_model.
   This is intended for debugging the analyzer rather than
   serialization.  */

std::unique_ptr<json::object>
region_model::to_json () const
{
  auto model_obj = std::make_unique<json::object> ();
  model_obj->set ("store", m_store.to_json ());
  model_obj->set ("constraints", m_constraints->to_json ());
  if (m_current_frame)
    model_obj->set ("current_frame", m_current_frame->to_json ());

  auto thrown_exceptions_arr = std::make_unique<json::array> ();
  for (auto &node : m_thrown_exceptions_stack)
    thrown_exceptions_arr->append (node.to_json ());
  model_obj->set ("thrown_exception_stack", std::move (thrown_exceptions_arr));

  auto caught_exceptions_arr = std::make_unique<json::array> ();
  for (auto &node : m_caught_exceptions_stack)
    caught_exceptions_arr->append (node.to_json ());
  model_obj->set ("caught_exception_stack", std::move (caught_exceptions_arr));

  model_obj->set ("dynamic_extents", m_dynamic_extents.to_json ());
  return model_obj;
}

std::unique_ptr<text_art::tree_widget>
region_model::make_dump_widget (symbolic::node_dump_state &nds) const
{
  using text_art::tree_widget;
  std::unique_ptr<tree_widget> model_widget
    (tree_widget::from_fmt (nds, nullptr, "Region Model"));

  if (m_current_frame)
    {
      pretty_printer the_pp;
      pretty_printer * const pp = &the_pp;
      pp_format_decoder (pp) = default_tree_printer;
      pp_show_color (pp) = true;
      const bool simple = true;

      pp_string (pp, "Current Frame: ");
      m_current_frame->dump_to_pp (pp, simple);
      model_widget->add_child (tree_widget::make (nds, pp));
    }

  if (m_thrown_exceptions_stack.size () > 0)
    {
      auto thrown_exceptions_widget
	= tree_widget::make (nds, "Thrown Exceptions");
      for (auto &thrown_exception : m_thrown_exceptions_stack)
	thrown_exceptions_widget->add_child
	  (thrown_exception.make_dump_widget (nds));
      model_widget->add_child (std::move (thrown_exceptions_widget));
    }
  if (m_caught_exceptions_stack.size () > 0)
    {
      auto caught_exceptions_widget
	= tree_widget::make (nds, "Caught Exceptions");
      for (auto &caught_exception : m_caught_exceptions_stack)
	caught_exceptions_widget->add_child
	  (caught_exception.make_dump_widget (nds));
      model_widget->add_child (std::move (caught_exceptions_widget));
    }

  model_widget->add_child (m_store.make_dump_widget (nds));
  model_widget->add_child (m_constraints->make_dump_widget (nds));
  model_widget->add_child (m_dynamic_extents.make_dump_widget (nds));
  return model_widget;
}

/* Assert that this object is valid.  */

void
region_model::validate () const
{
  m_store.validate ();
}

/* Canonicalize the store and constraints, to maximize the chance of
   equality between region_model instances.  */

void
region_model::canonicalize ()
{
  m_store.canonicalize ();
  m_constraints->canonicalize ();
}

/* Return true if this region_model is in canonical form.  */

bool
region_model::canonicalized_p () const
{
  region_model copy (*this);
  copy.canonicalize ();
  return *this == copy;
}

/* See the comment for store::loop_replay_fixup.  */

void
region_model::loop_replay_fixup (const region_model *dst_state)
{
  m_store.loop_replay_fixup (dst_state->get_store (),
			     get_baseline_state (),
			     m_mgr);
}

/* A subclass of pending_diagnostic for complaining about pointer
   subtractions involving unrelated buffers.  */

class undefined_ptrdiff_diagnostic
: public pending_diagnostic_subclass<undefined_ptrdiff_diagnostic>
{
public:
  /* Region_creation_event subclass to give a custom wording when
     talking about creation of buffers for LHS and RHS of the
     subtraction.  */
  class ptrdiff_region_creation_event : public region_creation_event
  {
  public:
    ptrdiff_region_creation_event (const event_loc_info &loc_info,
				   bool is_lhs)
    : region_creation_event (loc_info),
      m_is_lhs (is_lhs)
    {
    }

    void print_desc (pretty_printer &pp) const final override
    {
      if (m_is_lhs)
	pp_string (&pp,
		   "underlying object for left-hand side"
		   " of subtraction created here");
      else
	pp_string (&pp,
		   "underlying object for right-hand side"
		   " of subtraction created here");
    }

  private:
    bool m_is_lhs;
  };

  undefined_ptrdiff_diagnostic (const gassign *assign,
				const svalue *sval_a,
				const svalue *sval_b,
				const cluster_region &cluster_reg_a,
				const cluster_region &cluster_reg_b)
  : m_assign (assign),
    m_sval_a (sval_a),
    m_sval_b (sval_b),
    m_cluster_reg_a (cluster_reg_a),
    m_cluster_reg_b (cluster_reg_b)
  {
    gcc_assert (&m_cluster_reg_a != &m_cluster_reg_b);
  }

  const char *get_kind () const final override
  {
    return "undefined_ptrdiff_diagnostic";
  }

  bool operator== (const undefined_ptrdiff_diagnostic &other) const
  {
    return (m_assign == other.m_assign
	    && m_sval_a == other.m_sval_a
	    && m_sval_b == other.m_sval_b
	    && &m_cluster_reg_a == &other.m_cluster_reg_a
	    && &m_cluster_reg_b == &other.m_cluster_reg_b);
  }

  int get_controlling_option () const final override
  {
    return OPT_Wanalyzer_undefined_behavior_ptrdiff;
  }

  bool emit (diagnostic_emission_context &ctxt) final override
  {
    /* CWE-469: Use of Pointer Subtraction to Determine Size.  */
    ctxt.add_cwe (469);
    return ctxt.warn ("undefined behavior when subtracting pointers");
  }

  void add_region_creation_events (const region *reg,
				   tree /*capacity*/,
				   const event_loc_info &loc_info,
				   checker_path &emission_path) final override
  {
    if (reg == &m_cluster_reg_a)
      emission_path.add_event
	(std::make_unique<ptrdiff_region_creation_event> (loc_info, true));
    else if (reg == &m_cluster_reg_b)
      emission_path.add_event
	(std::make_unique<ptrdiff_region_creation_event> (loc_info, false));
  }

  bool
  describe_final_event (pretty_printer &pp,
			const evdesc::final_event &) final override
  {
    pp_string (&pp,
	       "subtraction of pointers has undefined behavior if"
	       " they do not point into the same array object");
    return true;
  }

  void mark_interesting_stuff (interesting_t *interesting) final override
  {
    interesting->add_region_creation (&m_cluster_reg_a);
    interesting->add_region_creation (&m_cluster_reg_b);
  }

private:
  const gassign *m_assign;
  const svalue *m_sval_a;
  const svalue *m_sval_b;
  const cluster_region &m_cluster_reg_a;
  const cluster_region &m_cluster_reg_b;
};

/* Locate the parameter with the given index within FNDECL.
   ARGNUM is zero based, -1 indicates the `this' argument of a method.
   Return the location of the FNDECL itself if there are problems.  */

bool
callsite_expr::maybe_get_param_location (tree fndecl,
					 location_t *out_loc) const
{
  gcc_assert (fndecl);

  if (DECL_ARTIFICIAL (fndecl))
    return false;

  tree param = get_param_tree (fndecl);
  if (!param)
    return false;

  *out_loc = DECL_SOURCE_LOCATION (param);
  return true;
}

/* If this callsite_expr refers to a parameter, get the PARM_DECL from
   FNDECL.
   Return NULL_TREE on any problems.  */

tree
callsite_expr::get_param_tree (tree fndecl) const
{
  if (!param_p ())
    return NULL_TREE;

  int i;
  tree param;

  /* Locate param by index within DECL_ARGUMENTS (fndecl).  */
  for (i = 1, param = DECL_ARGUMENTS (fndecl);
       i < param_num () && param;
       i++, param = TREE_CHAIN (param))
    ;

  return param;
}

class div_by_zero_diagnostic
: public pending_diagnostic_subclass<div_by_zero_diagnostic>
{
public:
  div_by_zero_diagnostic (const gassign *assign,
			  const region *divisor_reg)
  : m_assign (assign),
    m_divisor_reg (divisor_reg)
  {}

  const char *get_kind () const final override
  {
    return "div_by_zero_diagnostic";
  }

  bool operator== (const div_by_zero_diagnostic &other) const
  {
    return m_assign == other.m_assign;
  }

  int get_controlling_option () const final override
  {
    return OPT_Wanalyzer_div_by_zero;
  }

  bool emit (diagnostic_emission_context &ctxt) final override
  {
    return ctxt.warn ("division by zero");
  }

  bool
  describe_final_event (pretty_printer &pp,
			const evdesc::final_event &) final override
  {
    pp_printf (&pp, "division by zero");
    return true;
  }

  void
  mark_interesting_stuff (interesting_t *interest) override
  {
    interest->add_read_region (m_divisor_reg, "divisor zero value");
  }

  void
  add_function_entry_event (const exploded_edge &eedge,
			    checker_path *emission_path,
			    const state_transition_at_call *state_trans)
			    override
  {
    class custom_function_entry_event : public function_entry_event
    {
    public:
      custom_function_entry_event (const event_loc_info &loc_info,
				   const program_state &state,
				   const state_transition_at_call *state_trans)
      : function_entry_event (loc_info,
			      state,
			      state_trans)
      {
      }

      void print_desc (pretty_printer &pp) const override
      {
	if (auto state_trans = get_state_transition_at_call ())
	  {
	    auto expr = state_trans->get_callsite_expr ();
	    if (tree parm = expr.get_param_tree (m_effective_fndecl))
	      {
		auto src_event_id = state_trans->get_src_event_id ();
		if (src_event_id.known_p ())
		  pp_printf (&pp, "entry to %qE with zero from %@ for %qE",
			     m_effective_fndecl,
			     &src_event_id,
			     parm);
		else
		  pp_printf (&pp, "entry to %qE with zero for %qE",
			     m_effective_fndecl, parm);
		return;
	      }
	  }
	return function_entry_event::print_desc (pp);
      }
    };

    const exploded_node *dst_node = eedge.m_dest;
    const program_point &dst_point = dst_node->get_point ();
    const program_state &dst_state = dst_node->get_state ();
    auto loc_info {event_loc_info_for_function_entry (dst_point, state_trans)};
    emission_path->add_event
      (std::make_unique<custom_function_entry_event> (loc_info,
						      dst_state,
						      state_trans));
  }

  bool
  describe_origin_of_state (pretty_printer &pp,
			    const evdesc::origin_of_state &) final override
  {
    pp_printf (&pp, "zero value originates here");
    return true;
  }

  bool
  describe_call_with_state (pretty_printer &pp,
			    const evdesc::call_with_state &evd) final override
  {
    if (evd.m_state_trans)
      {
	callsite_expr expr = evd.m_state_trans->get_callsite_expr ();
	if (expr.param_p ())
	  {
	    if (evd.m_src_event_id.known_p ())
	      pp_printf (&pp, "passing zero from %@ from %qE to %qE via parameter %i",
			 &evd.m_src_event_id,
			 evd.m_caller_fndecl,
			 evd.m_callee_fndecl,
			 expr.param_num ());
	    else
	      pp_printf (&pp, "passing zero from %qE to %qE via parameter %i",
			 evd.m_caller_fndecl,
			 evd.m_callee_fndecl,
			 expr.param_num ());
	    return true;
	  }
      }

    return false;
  }

  bool
  describe_return_of_state (pretty_printer &pp,
			    const evdesc::return_of_state &evd) final override
  {
    if (evd.m_src_event_id.known_p ())
      pp_printf (&pp, "returning zero from %@ from %qE here",
		 &evd.m_src_event_id,
		 evd.m_callee_fndecl);
    else
      pp_printf (&pp, "returning zero from %qE here",
	       evd.m_callee_fndecl);
    return true;
  }

  bool
  describe_copy_of_state (pretty_printer &pp,
			  const evdesc::copy_of_state &evd) final override
  {
    if (evd.m_src_event_id.known_p ())
      pp_printf (&pp, "copying zero value from %@ from %qE to %qE",
		 &evd.m_src_event_id,
		 evd.m_src_reg_expr, evd.m_dst_reg_expr);
    else
      pp_printf (&pp, "copying zero value from %qE to %qE",
		 evd.m_src_reg_expr, evd.m_dst_reg_expr);
    return true;
  }

  bool
  describe_use_of_state (pretty_printer &pp,
			 const evdesc::use_of_state &evd) final override
  {
    if (evd.m_src_event_id.known_p ())
      pp_printf (&pp, "using zero value from %@ from %qE",
		 &evd.m_src_event_id,
		 evd.m_src_reg_expr);
    else
      pp_printf (&pp, "using zero value from %qE",
		 evd.m_src_reg_expr);
    return true;
  }

private:
  const gassign *m_assign;
  const region *m_divisor_reg;
};

/* Check the pointer subtraction SVAL_A - SVAL_B at ASSIGN and add
   a warning to CTXT if they're not within the same base region.  */

static void
check_for_invalid_ptrdiff (const gassign *assign,
			   region_model_context &ctxt,
			   const svalue *sval_a, const svalue *sval_b)
{
  const cluster_region *cluster_reg_a
    = sval_a->maybe_get_deref_cluster_region ();
  if (!cluster_reg_a)
    return;
  const cluster_region *cluster_reg_b
    = sval_b->maybe_get_deref_cluster_region ();
  if (!cluster_reg_b)
    return;

  if (cluster_reg_a == cluster_reg_b)
    return;

  if (cluster_reg_a->get_kind () == RK_SYMBOLIC)
    return;
  if (cluster_reg_b->get_kind () == RK_SYMBOLIC)
    return;

  ctxt.warn
    (std::make_unique<undefined_ptrdiff_diagnostic> (assign,
						     sval_a,
						     sval_b,
						     *cluster_reg_a,
						     *cluster_reg_b));
}

/* If ASSIGN is a stmt that can be modelled via
     set_value (lhs_reg, SVALUE, CTXT)
   for some SVALUE, get the SVALUE.
   Otherwise return nullptr.  */

const svalue *
region_model::get_gassign_result (const gassign *assign,
				   region_model_context *ctxt)
{
  tree lhs = gimple_assign_lhs (assign);

  if (gimple_has_volatile_ops (assign)
      && !gimple_clobber_p (assign))
    {
      conjured_purge p (this, ctxt);
      return m_mgr->get_or_create_conjured_svalue (TREE_TYPE (lhs),
						   assign,
						   get_lvalue (lhs, ctxt),
						   p);
    }

  tree rhs1 = gimple_assign_rhs1 (assign);
  enum tree_code op = gimple_assign_rhs_code (assign);
  switch (op)
    {
    default:
      return nullptr;

    case POINTER_PLUS_EXPR:
      {
	/* e.g. "_1 = a_10(D) + 12;" */
	tree ptr = rhs1;
	tree offset = gimple_assign_rhs2 (assign);

	const svalue *ptr_sval = get_rvalue (ptr, ctxt);
	const svalue *offset_sval = get_rvalue (offset, ctxt);
	/* Quoting tree.def, "the second operand [of a POINTER_PLUS_EXPR]
	   is an integer of type sizetype".  */
	offset_sval = m_mgr->get_or_create_cast (size_type_node, offset_sval);

	const svalue *sval_binop
	  = m_mgr->get_or_create_binop (TREE_TYPE (lhs), op,
					ptr_sval, offset_sval);
	return sval_binop;
      }
      break;

    case POINTER_DIFF_EXPR:
      {
	/* e.g. "_1 = p_2(D) - q_3(D);".  */
	tree rhs2 = gimple_assign_rhs2 (assign);
	const svalue *rhs1_sval = get_rvalue (rhs1, ctxt);
	const svalue *rhs2_sval = get_rvalue (rhs2, ctxt);

	// TODO: perhaps fold to zero if they're known to be equal?

	if (ctxt)
	  check_for_invalid_ptrdiff (assign, *ctxt, rhs1_sval, rhs2_sval);

	const svalue *sval_binop
	  = m_mgr->get_or_create_binop (TREE_TYPE (lhs), op,
					rhs1_sval, rhs2_sval);
	return sval_binop;
      }
      break;

    /* Assignments of the form
	set_value (lvalue (LHS), rvalue (EXPR))
       for various EXPR.
       We already have the lvalue for the LHS above, as "lhs_reg".  */
    case ADDR_EXPR: /* LHS = &RHS;  */
    case BIT_FIELD_REF:
    case COMPONENT_REF: /* LHS = op0.op1;  */
    case MEM_REF:
    case REAL_CST:
    case COMPLEX_CST:
    case VECTOR_CST:
    case INTEGER_CST:
    case ARRAY_REF:
    case SSA_NAME: /* LHS = VAR; */
    case VAR_DECL: /* LHS = VAR; */
    case PARM_DECL:/* LHS = VAR; */
    case REALPART_EXPR:
    case IMAGPART_EXPR:
      return get_rvalue (rhs1, ctxt);

    case ABS_EXPR:
    case ABSU_EXPR:
    case CONJ_EXPR:
    case BIT_NOT_EXPR:
    case FIX_TRUNC_EXPR:
    case FLOAT_EXPR:
    case NEGATE_EXPR:
    case NOP_EXPR:
    case VIEW_CONVERT_EXPR:
      {
	/* Unary ops.  */
	const svalue *rhs_sval = get_rvalue (rhs1, ctxt);
	const svalue *sval_unaryop
	  = m_mgr->get_or_create_unaryop (TREE_TYPE (lhs), op, rhs_sval);
	return sval_unaryop;
      }

    case EQ_EXPR:
    case GE_EXPR:
    case LE_EXPR:
    case NE_EXPR:
    case GT_EXPR:
    case LT_EXPR:
    case UNORDERED_EXPR:
    case ORDERED_EXPR:
      {
	tree rhs2 = gimple_assign_rhs2 (assign);

	const svalue *rhs1_sval = get_rvalue (rhs1, ctxt);
	const svalue *rhs2_sval = get_rvalue (rhs2, ctxt);

	if (TREE_TYPE (lhs) == boolean_type_node)
	  {
	    /* Consider constraints between svalues.  */

	    /* Update infinite loop detection before eval_condition
	       does any folding.  */
	    if (ctxt && ctxt->checking_for_infinite_loop_p ())
	      if (unusable_in_infinite_loop_constraint_p (rhs1_sval)
		  || unusable_in_infinite_loop_constraint_p (rhs2_sval))
		ctxt->on_unusable_in_infinite_loop ();

	    tristate t = eval_condition (rhs1_sval, op, rhs2_sval);
	    if (t.is_known ())
	      return m_mgr->get_or_create_constant_svalue
		(t.is_true () ? boolean_true_node : boolean_false_node);
	  }

	/* Otherwise, generate a symbolic binary op.  */
	const svalue *sval_binop
	  = m_mgr->get_or_create_binop (TREE_TYPE (lhs), op,
					rhs1_sval, rhs2_sval);
	return sval_binop;
      }
      break;

    case PLUS_EXPR:
    case MINUS_EXPR:
    case MULT_EXPR:
    case MULT_HIGHPART_EXPR:
    case TRUNC_DIV_EXPR:
    case CEIL_DIV_EXPR:
    case FLOOR_DIV_EXPR:
    case ROUND_DIV_EXPR:
    case TRUNC_MOD_EXPR:
    case CEIL_MOD_EXPR:
    case FLOOR_MOD_EXPR:
    case ROUND_MOD_EXPR:
    case RDIV_EXPR:
    case EXACT_DIV_EXPR:
    case LSHIFT_EXPR:
    case RSHIFT_EXPR:
    case LROTATE_EXPR:
    case RROTATE_EXPR:
    case BIT_IOR_EXPR:
    case BIT_XOR_EXPR:
    case BIT_AND_EXPR:
    case MIN_EXPR:
    case MAX_EXPR:
    case COMPLEX_EXPR:
      {
	/* Binary ops.  */
	tree rhs2 = gimple_assign_rhs2 (assign);

	const svalue *rhs1_sval = get_rvalue (rhs1, ctxt);
	const svalue *rhs2_sval = get_rvalue (rhs2, ctxt);

	if (ctxt && (op == LSHIFT_EXPR || op == RSHIFT_EXPR))
	  {
	    /* "INT34-C. Do not shift an expression by a negative number of bits
	       or by greater than or equal to the number of bits that exist in
	       the operand."  */
	    if (const tree rhs2_cst = rhs2_sval->maybe_get_constant ())
	      if (TREE_CODE (rhs2_cst) == INTEGER_CST
		  && INTEGRAL_TYPE_P (TREE_TYPE (rhs1)))
		{
		  if (tree_int_cst_sgn (rhs2_cst) < 0)
		    {
		      const region *rhs2_reg
			= get_lvalue (gimple_assign_rhs2 (assign), nullptr);
		      ctxt->warn
			(make_shift_count_negative_diagnostic (assign,
							       rhs2_cst,
							       rhs2_reg));
		    }
		  else if (compare_tree_int (rhs2_cst,
					     TYPE_PRECISION (TREE_TYPE (rhs1)))
			   >= 0)
		    {
		      const region *rhs2_reg
			= get_lvalue (gimple_assign_rhs2 (assign), nullptr);
		      ctxt->warn (make_shift_count_overflow_diagnostic
				  (assign,
				   int (TYPE_PRECISION (TREE_TYPE (rhs1))),
				   rhs2_cst,
				   rhs2_reg));
		    }
		}
	  }

	if (op == TRUNC_DIV_EXPR
	    || op == CEIL_DIV_EXPR
	    || op == FLOOR_DIV_EXPR
	    || op == ROUND_DIV_EXPR
	    || op == TRUNC_MOD_EXPR
	    || op == CEIL_MOD_EXPR
	    || op == FLOOR_MOD_EXPR
	    || op == ROUND_MOD_EXPR
	    || op == RDIV_EXPR
	    || op == EXACT_DIV_EXPR)
	  {
	    value_range rhs_vr;
	    if (rhs2_sval->maybe_get_value_range (rhs_vr))
	      if (rhs_vr.zero_p ())
		{
		  if (ctxt)
		    {
		      const region *rhs2_reg
			= get_lvalue (gimple_assign_rhs2 (assign), nullptr);
		      ctxt->warn
			(std::make_unique<div_by_zero_diagnostic> (assign,
								   rhs2_reg));
		      ctxt->terminate_path ();
		    }
		  return nullptr;
		}
	  }

	const svalue *sval_binop
	  = m_mgr->get_or_create_binop (TREE_TYPE (lhs), op,
					rhs1_sval, rhs2_sval);
	return sval_binop;
      }

    /* Vector expressions.  In theory we could implement these elementwise,
       but for now, simply return unknown values.  */
    case VEC_DUPLICATE_EXPR:
    case VEC_SERIES_EXPR:
    case VEC_COND_EXPR:
    case VEC_PERM_EXPR:
    case VEC_WIDEN_MULT_HI_EXPR:
    case VEC_WIDEN_MULT_LO_EXPR:
    case VEC_WIDEN_MULT_EVEN_EXPR:
    case VEC_WIDEN_MULT_ODD_EXPR:
    case VEC_UNPACK_HI_EXPR:
    case VEC_UNPACK_LO_EXPR:
    case VEC_UNPACK_FLOAT_HI_EXPR:
    case VEC_UNPACK_FLOAT_LO_EXPR:
    case VEC_UNPACK_FIX_TRUNC_HI_EXPR:
    case VEC_UNPACK_FIX_TRUNC_LO_EXPR:
    case VEC_PACK_TRUNC_EXPR:
    case VEC_PACK_SAT_EXPR:
    case VEC_PACK_FIX_TRUNC_EXPR:
    case VEC_PACK_FLOAT_EXPR:
    case VEC_WIDEN_LSHIFT_HI_EXPR:
    case VEC_WIDEN_LSHIFT_LO_EXPR:
      return m_mgr->get_or_create_unknown_svalue (TREE_TYPE (lhs));
    }
}

/* Workaround for discarding certain false positives from
   -Wanalyzer-use-of-uninitialized-value
   of the form:
     ((A OR-IF B) OR-IF C)
   and:
     ((A AND-IF B) AND-IF C)
   where evaluating B is redundant, but could involve simple accesses of
   uninitialized locals.

   When optimization is turned on the FE can immediately fold compound
   conditionals.  Specifically, c_parser_condition parses this condition:
     ((A OR-IF B) OR-IF C)
   and calls c_fully_fold on the condition.
   Within c_fully_fold, fold_truth_andor is called, which bails when
   optimization is off, but if any optimization is turned on can convert the
     ((A OR-IF B) OR-IF C)
   into:
     ((A OR B) OR_IF C)
   for sufficiently simple B
   i.e. the inner OR-IF becomes an OR.
   At gimplification time the inner OR becomes BIT_IOR_EXPR (in gimplify_expr),
   giving this for the inner condition:
      tmp = A | B;
      if (tmp)
   thus effectively synthesizing a redundant access of B when optimization
   is turned on, when compared to:
      if (A) goto L1; else goto L4;
  L1: if (B) goto L2; else goto L4;
  L2: if (C) goto L3; else goto L4;
   for the unoptimized case.

   Return true if CTXT appears to be  handling such a short-circuitable stmt,
   such as the def-stmt for B for the:
      tmp = A | B;
   case above, for the case where A is true and thus B would have been
   short-circuited without optimization, using MODEL for the value of A.  */

static bool
within_short_circuited_stmt_p (const region_model *model,
			       const gassign *assign_stmt)
{
  /* We must have an assignment to a temporary of _Bool type.  */
  tree lhs = gimple_assign_lhs (assign_stmt);
  if (TREE_TYPE (lhs) != boolean_type_node)
    return false;
  if (TREE_CODE (lhs) != SSA_NAME)
    return false;
  if (SSA_NAME_VAR (lhs) != NULL_TREE)
    return false;

  /* The temporary bool must be used exactly once: as the second arg of
     a BIT_IOR_EXPR or BIT_AND_EXPR.  */
  use_operand_p use_op;
  gimple *use_stmt;
  if (!single_imm_use (lhs, &use_op, &use_stmt))
    return false;
  const gassign *use_assign = dyn_cast <const gassign *> (use_stmt);
  if (!use_assign)
    return false;
  enum tree_code op = gimple_assign_rhs_code (use_assign);
  if (!(op == BIT_IOR_EXPR ||op == BIT_AND_EXPR))
    return false;
  if (!(gimple_assign_rhs1 (use_assign) != lhs
	&& gimple_assign_rhs2 (use_assign) == lhs))
    return false;

  /* The first arg of the bitwise stmt must have a known value in MODEL
     that implies that the value of the second arg doesn't matter, i.e.
     1 for bitwise or, 0 for bitwise and.  */
  tree other_arg = gimple_assign_rhs1 (use_assign);
  /* Use a nullptr ctxt here to avoid generating warnings.  */
  const svalue *other_arg_sval = model->get_rvalue (other_arg, nullptr);
  tree other_arg_cst = other_arg_sval->maybe_get_constant ();
  if (!other_arg_cst)
    return false;
  switch (op)
    {
    default:
      gcc_unreachable ();
    case BIT_IOR_EXPR:
      if (zerop (other_arg_cst))
	return false;
      break;
    case BIT_AND_EXPR:
      if (!zerop (other_arg_cst))
	return false;
      break;
    }

  /* All tests passed.  We appear to be in a stmt that generates a boolean
     temporary with a value that won't matter.  */
  return true;
}

/* Workaround for discarding certain false positives from
   -Wanalyzer-use-of-uninitialized-value
   seen with -ftrivial-auto-var-init=.

   -ftrivial-auto-var-init= will generate calls to IFN_DEFERRED_INIT.

   If the address of the var is taken, gimplification will give us
   something like:

     _1 = .DEFERRED_INIT (4, 2, &"len"[0]);
     len = _1;

   The result of DEFERRED_INIT will be an uninit value; we don't
   want to emit a false positive for "len = _1;"

   Return true if ASSIGN_STMT is such a stmt.  */

static bool
due_to_ifn_deferred_init_p (const gassign *assign_stmt)

{
  /* We must have an assignment to a decl from an SSA name that's the
     result of a IFN_DEFERRED_INIT call.  */
  if (gimple_assign_rhs_code (assign_stmt) != SSA_NAME)
    return false;
  tree lhs = gimple_assign_lhs (assign_stmt);
  if (TREE_CODE (lhs) != VAR_DECL)
    return false;
  tree rhs = gimple_assign_rhs1 (assign_stmt);
  if (TREE_CODE (rhs) != SSA_NAME)
    return false;
  const gimple *def_stmt = SSA_NAME_DEF_STMT (rhs);
  const gcall *call = dyn_cast <const gcall *> (def_stmt);
  if (!call)
    return false;
  if (gimple_call_internal_p (call)
      && gimple_call_internal_fn (call) == IFN_DEFERRED_INIT)
    return true;
  return false;
}

const svalue *
region_model::complain_about_poison (const svalue *sval,
				     tree expr,
				     const region *src_region,
				     region_model_context *ctxt,
				     enum poison_kind pkind) const
{
  /* Ignore uninitialized uses of empty types; there's nothing
     to initialize.  */
  if (pkind == poison_kind::uninit
      && sval->get_type ()
      && is_empty_type (sval->get_type ()))
    return sval;

  if (pkind == poison_kind::uninit)
    if (const gimple *curr_stmt = ctxt->get_stmt ())
      if (const gassign *assign_stmt
	  = dyn_cast <const gassign *> (curr_stmt))
	{
	  /* Special case to avoid certain false positives.  */
	  if (within_short_circuited_stmt_p (this, assign_stmt))
	    return sval;

	  /* Special case to avoid false positive on
	     -ftrivial-auto-var-init=.  */
	  if (due_to_ifn_deferred_init_p (assign_stmt))
	    return sval;
	}

  /* If we have an SSA name for a temporary, we don't want to print
     '<unknown>'.
     Poisoned values are shared by type, and so we can't reconstruct
     the tree other than via the def stmts, using
     fixup_tree_for_diagnostic.  */
  tree diag_arg = fixup_tree_for_diagnostic (expr);
  if (src_region == nullptr && pkind == poison_kind::uninit)
    src_region = get_region_for_poisoned_expr (expr);

  /* Can we reliably get the poisoned value from "expr"?
     This is for use by poisoned_value_diagnostic::check_valid_fpath_p.
     Unfortunately, we might not have a reliable value for EXPR.
     Hence we only query its value now, and only use it if we get the
     poisoned value back again.  */
  tree check_expr = expr;
  const svalue *foo_sval = get_rvalue (expr, nullptr);
  if (foo_sval == sval)
    check_expr = expr;
  else
    check_expr = nullptr;
  if (ctxt->warn (make_poisoned_value_diagnostic (diag_arg,
						  pkind,
						  src_region,
						  check_expr)))
    {
      /* We only want to report use of a poisoned value at the first
	 place it gets used; return an unknown value to avoid generating
	 a chain of followup warnings.  */
      sval = m_mgr->get_or_create_unknown_svalue (sval->get_type ());
    }

  return sval;
}

/* Check for SVAL being poisoned, adding a warning to CTXT.
   Return SVAL, or, if a warning is added, another value, to avoid
   repeatedly complaining about the same poisoned value in followup code.
   SRC_REGION is a hint about where SVAL came from, and can be nullptr.  */

const svalue *
region_model::check_for_poison (const svalue *sval,
				tree expr,
				const region *src_region,
				region_model_context *ctxt) const
{
  if (!ctxt)
    return sval;

  // Complain about SVAL being fully poisoned:
  if (auto *sval_from_bv = sval->dyn_cast_svalue_from_bit_vector ())
    {
      auto &bv = sval_from_bv->get_bit_vector ();
      if (auto *poison = bv.dyn_cast_poisoned_bit_vector ())
	return complain_about_poison (sval, expr, src_region, ctxt,
				      poison->get_poison_kind ());
    }

  return sval;
}

void
region_model::
check_bytes_for_poison (const symbolic::bit_vector &bv,
			symbolic::pointer sym_ptr,
			tree sym_ptr_expr,
			region_model_context *ctxt) const
{
  if (!ctxt)
    return;

  // Complain about any poison being found in BV:
  auto *sval = m_mgr->get_svalue_from_bit_vector (NULL_TREE, bv);
  poison_finder v;
  sval->accept_node_visitor (v);
  if (v.m_found_poison)
    {
      auto &cluster_reg = sym_ptr.get_cluster_region ();
      auto *byte_offset_sval
	= m_mgr->get_svalue_from_scalar (size_type_node,
					 sym_ptr.get_byte_offset ());
      auto *byte_size_sval
	= m_mgr->get_svalue_from_scalar (size_type_node,
					 *bv.maybe_get_size_in_bytes ());
      
      auto *src_region = m_mgr->get_sized_region
	(m_mgr->get_offset_region (&cluster_reg, NULL_TREE,
				   byte_offset_sval),
	 NULL_TREE,
	 byte_size_sval);
      complain_about_poison (sval, sym_ptr_expr, src_region, ctxt, v.m_pkind);
    }
}

/* Attempt to get a region for describing EXPR, the source of region of
   a poisoned_svalue for use in a poisoned_value_diagnostic.
   Return nullptr if there is no good region to use.  */

const region *
region_model::get_region_for_poisoned_expr (tree expr) const
{
  if (TREE_CODE (expr) == SSA_NAME)
    {
      tree decl = SSA_NAME_VAR (expr);
      if (decl && DECL_P (decl))
	expr = decl;
      else
	return nullptr;
    }
  return get_lvalue (expr, nullptr);
}

/* Update this model for the ASSIGN stmt, using CTXT to report any
   diagnostics.  */

void
region_model::on_assignment (const gassign *assign, region_model_context *ctxt)
{
  tree lhs = gimple_assign_lhs (assign);
  tree rhs1 = gimple_assign_rhs1 (assign);

  const region *lhs_reg = get_lvalue (lhs, ctxt);

  /* Any writes other than to the stack are treated
     as externally visible.  */
  if (ctxt)
    {
      memory_space memspace = lhs_reg->get_memory_space ();
      if (memspace != memory_space::stack)
	ctxt->maybe_did_work ();
    }

  /* Most assignments are handled by:
       set_value (lhs_reg, SVALUE, CTXT)
     for some SVALUE.  */
  if (const svalue *sval = get_gassign_result (assign, ctxt))
    {
      tree expr = get_diagnostic_tree_for_gassign (assign);
      check_for_poison (sval, expr, nullptr, ctxt);
      set_value (lhs_reg, sval, ctxt);
      return;
    }

  enum tree_code op = gimple_assign_rhs_code (assign);
  switch (op)
    {
    default:
      {
	if (0)
	  sorry_at (assign->location, "unhandled assignment op: %qs",
		    get_tree_code_name (op));
	const svalue *unknown_sval
	  = m_mgr->get_or_create_unknown_svalue (TREE_TYPE (lhs));
	set_value (lhs_reg, unknown_sval, ctxt);
      }
      break;

    case CONSTRUCTOR:
      {
	if (TREE_CLOBBER_P (rhs1))
	  {
	    /* e.g. "x ={v} {CLOBBER};"  */
	    clobber_region (lhs_reg);
	  }
	else
	  {
	    /* Any CONSTRUCTOR that survives to this point is either
	       just a zero-init of everything, or a vector.  */
	    if (!CONSTRUCTOR_NO_CLEARING (rhs1))
	      zero_fill_region (lhs_reg, ctxt);
	    unsigned ix;
	    tree index;
	    tree val;
	    FOR_EACH_CONSTRUCTOR_ELT (CONSTRUCTOR_ELTS (rhs1), ix, index, val)
	      {
		gcc_assert (TREE_CODE (TREE_TYPE (rhs1)) == VECTOR_TYPE);
		if (!index)
		  index = build_int_cst (integer_type_node, ix);
		gcc_assert (TREE_CODE (index) == INTEGER_CST);
		const svalue *index_sval
		  = m_mgr->get_or_create_constant_svalue (index);
		gcc_assert (index_sval);
		const region *sub_reg
		  = m_mgr->get_element_region (lhs_reg,
					       TREE_TYPE (val),
					       index_sval);
		const svalue *val_sval = get_rvalue (val, ctxt);
		set_value (sub_reg, val_sval, ctxt);
	      }
	  }
      }
      break;

    case STRING_CST:
      {
	/* e.g. "struct s2 x = {{'A', 'B', 'C', 'D'}};".  */
	const svalue *rhs_sval = get_rvalue (rhs1, ctxt);
	set_value (lhs_reg, rhs_sval, ctxt);
      }
      break;
    }
}

/* Handle the pre-sm-state part of STMT, modifying this object in-place.
   Write true to *OUT_UNKNOWN_SIDE_EFFECTS if the stmt has unknown
   side effects.  */

void
region_model::on_stmt_pre (const gimple *stmt,
			   bool *out_unknown_side_effects,
			   region_model_context *ctxt)
{
  switch (gimple_code (stmt))
    {
    case GIMPLE_COND:
    case GIMPLE_EH_DISPATCH:
    case GIMPLE_GOTO:
    case GIMPLE_LABEL:
    case GIMPLE_NOP:
    case GIMPLE_PREDICT:
    case GIMPLE_RESX:
    case GIMPLE_SWITCH:
      /* No-ops here.  */
      break;

    case GIMPLE_ASSIGN:
      {
	const gassign *assign = as_a <const gassign *> (stmt);
	on_assignment (assign, ctxt);
      }
      break;

    case GIMPLE_ASM:
      {
	const gasm *asm_stmt = as_a <const gasm *> (stmt);
	on_asm_stmt (asm_stmt, ctxt);
	if (ctxt)
	  ctxt->maybe_did_work ();
      }
      break;

    case GIMPLE_CALL:
      {
	/* Track whether we have a gcall to a function that's not recognized by
	   anything, for which we don't have a function body, or for which we
	   don't know the fndecl.  */
	const gcall *call = as_a <const gcall *> (stmt);
	*out_unknown_side_effects = on_call_pre (*call, ctxt);
      }
      break;

    case GIMPLE_RETURN:
      {
	const greturn *return_ = as_a <const greturn *> (stmt);
	on_return (return_, ctxt);
      }
      break;

    /* We don't expect to see any other statement kinds in the analyzer.  */
    case GIMPLE_DEBUG: // should have stripped these out when building the supergraph
    default:
      internal_error ("unexpected gimple stmt code: %qs",
		      gimple_code_name[gimple_code (stmt)]);
      break;
    }
}

/* Given a call CD with function attribute FORMAT_ATTR, check that the
   format arg to the call is a valid null-terminated string.  */

void
region_model::check_call_format_attr (const call_details &cd,
				      tree format_attr) const
{
  /* We assume that FORMAT_ATTR has already been validated.  */

  /* arg0 of the attribute should be kind of format strings
     that this function expects (e.g. "printf").  */
  const tree arg0_tree_list = TREE_VALUE (format_attr);
  if (!arg0_tree_list)
    return;

  /* arg1 of the attribute should be the 1-based parameter index
     to treat as the format string.  */
  const tree arg1_tree_list = TREE_CHAIN (arg0_tree_list);
  if (!arg1_tree_list)
    return;
  const tree arg1_value = TREE_VALUE (arg1_tree_list);
  if (!arg1_value)
    return;

  unsigned format_arg_idx = TREE_INT_CST_LOW (arg1_value) - 1;
  if (cd.num_args () <= format_arg_idx)
    return;

  /* Subclass of annotating_context that
     adds a note about the format attr to any saved diagnostics.  */
  class annotating_ctxt : public annotating_context
  {
  public:
    annotating_ctxt (const call_details &cd,
		     unsigned fmt_param_idx)
    : annotating_context (cd.get_ctxt ()),
      m_cd (cd),
      m_fmt_param_idx (fmt_param_idx)
    {
    }
    void add_annotations () final override
    {
      class reason_format_attr
	: public pending_note_subclass<reason_format_attr>
      {
      public:
	reason_format_attr (const call_arg_details &arg_details)
	  : m_arg_details (arg_details)
	{
	}

	const char *get_kind () const final override
	{
	  return "reason_format_attr";
	}

	void emit () const final override
	{
	  inform (DECL_SOURCE_LOCATION (m_arg_details.m_called_fndecl),
		  "parameter %i of %qD marked as a format string"
		  " via %qs attribute",
		  m_arg_details.m_arg_idx + 1, m_arg_details.m_called_fndecl,
		  "format");
	}

	bool operator== (const reason_format_attr &other) const
	{
	  return m_arg_details == other.m_arg_details;
	}

      private:
	call_arg_details m_arg_details;
      };

      call_arg_details arg_details (m_cd, m_fmt_param_idx);
      add_note (std::make_unique<reason_format_attr> (arg_details));
    }
  private:
    const call_details &m_cd;
    unsigned m_fmt_param_idx;
  };

  annotating_ctxt my_ctxt (cd, format_arg_idx);
  call_details my_cd (cd, &my_ctxt);
  my_cd.check_for_null_terminated_string_arg (format_arg_idx);
}

/* Ensure that all arguments at the call described by CD are checked
   for poisoned values, by calling get_rvalue on each argument.

   Check that calls to functions with "format" attribute have valid
   null-terminated strings for their format argument.  */

void
region_model::check_call_args (const call_details &cd) const
{
  for (unsigned arg_idx = 0; arg_idx < cd.num_args (); arg_idx++)
    cd.get_arg_svalue (arg_idx);

  /* Handle attribute "format".  */
  if (tree format_attr = cd.lookup_function_attribute ("format"))
    check_call_format_attr (cd, format_attr);
}

/* Update this model for an outcome of a call that returns a specific
   integer constant.
   If UNMERGEABLE, then make the result unmergeable, e.g. to prevent
   the state-merger code from merging success and failure outcomes.  */

void
region_model::update_for_int_cst_return (const call_details &cd,
					 int retval,
					 bool unmergeable)
{
  if (!cd.get_lhs_type ())
    return;
  if (TREE_CODE (cd.get_lhs_type ()) != INTEGER_TYPE)
    return;
  const svalue *result
    = m_mgr->get_or_create_int_cst (cd.get_lhs_type (), retval);
  if (unmergeable)
    result = m_mgr->get_or_create_unmergeable (result);
  set_value (cd.get_lhs_region (), result, cd.get_ctxt ());
}

/* Update this model for an outcome of a call that returns zero.
   If UNMERGEABLE, then make the result unmergeable, e.g. to prevent
   the state-merger code from merging success and failure outcomes.  */

void
region_model::update_for_zero_return (const call_details &cd,
				      bool unmergeable)
{
  update_for_int_cst_return (cd, 0, unmergeable);
}

/* Update this model for an outcome of a call that returns a NULL
   pointer.
   If UNMERGEABLE, then make the result unmergeable, e.g. to prevent
   the state-merger code from merging success and failure outcomes.  */

void
region_model::update_for_null_return (const call_details &cd, bool unmergeable)
{
  if (!cd.get_lhs_type ())
    return;
  if (!POINTER_TYPE_P (cd.get_lhs_type ()))
    return;
  const svalue *result = m_mgr->get_or_create_null_ptr (cd.get_lhs_type ());
  if (unmergeable)
    result = m_mgr->get_or_create_unmergeable (result);
  set_value (cd.get_lhs_region (), result, cd.get_ctxt ());
}

/* Update this model for an outcome of a call that returns non-zero.
   Specifically, assign an svalue to the LHS, and add a constraint that
   that svalue is non-zero.  */

void
region_model::update_for_nonzero_return (const call_details &cd)
{
  if (!cd.get_lhs_type ())
    return;
  if (TREE_CODE (cd.get_lhs_type ()) != INTEGER_TYPE)
    return;
  cd.set_any_lhs_with_defaults ();
  const svalue *zero
    = m_mgr->get_or_create_int_cst (cd.get_lhs_type (), 0);
  const svalue *result
    = get_store_value (cd.get_lhs_region (), cd.get_ctxt ());
  add_constraint (result, NE_EXPR, zero, cd.get_ctxt ());
}

/* Subroutine of region_model::maybe_get_copy_bounds.
   The Linux kernel commonly uses
     min_t([unsigned] long, VAR, sizeof(T));
   to set an upper bound on the size of a copy_to_user.
   Attempt to simplify such sizes by trying to get the upper bound as a
   constant.
   Return the simplified svalue if possible, or nullptr otherwise.  */

static const svalue *
maybe_simplify_upper_bound (const svalue *num_bytes_sval,
			    region_model_manager *mgr)
{
  tree type = num_bytes_sval->get_type ();
  while (const svalue *raw = num_bytes_sval->maybe_undo_cast ())
    num_bytes_sval = raw;
  if (const binop_svalue *binop_sval = num_bytes_sval->dyn_cast_binop_svalue ())
    if (binop_sval->get_op () == MIN_EXPR)
      if (binop_sval->get_arg1 ()->get_kind () == SK_CONSTANT)
	{
	  return mgr->get_or_create_cast (type, binop_sval->get_arg1 ());
	  /* TODO: we might want to also capture the constraint
	     when recording the diagnostic, or note that we're using
	     the upper bound.  */
	}
  return nullptr;
}

/* Attempt to get an upper bound for the size of a copy when simulating a
   copy function.

   NUM_BYTES_SVAL is the symbolic value for the size of the copy.
   Use it if it's constant, otherwise try to simplify it.  Failing
   that, use the size of SRC_REG if constant.

   Return a symbolic value for an upper limit on the number of bytes
   copied, or nullptr if no such value could be determined.  */

const svalue *
region_model::maybe_get_copy_bounds (const region *src_reg,
				     const svalue *num_bytes_sval)
{
  if (num_bytes_sval->maybe_get_constant ())
    return num_bytes_sval;

  if (const svalue *simplified
      = maybe_simplify_upper_bound (num_bytes_sval, m_mgr))
    num_bytes_sval = simplified;

  if (num_bytes_sval->maybe_get_constant ())
    return num_bytes_sval;

  /* For now, try just guessing the size as the capacity of the
     base region of the src.
     This is a hack; we might get too large a value.  */
  const cluster_region *src_cluster_reg = src_reg->get_cluster_region ();
  num_bytes_sval = get_capacity (src_cluster_reg);

  if (num_bytes_sval->maybe_get_constant ())
    return num_bytes_sval;

  /* Non-constant: give up. */
  return nullptr;
}

/* Get any known_function for FNDECL for call CD.

   The call must match all assumptions made by the known_function (such as
   e.g. "argument 1's type must be a pointer type").

   Return nullptr if no known_function is found, or it does not match the
   assumption(s).  */

const known_function *
region_model::get_known_function (tree fndecl, const call_details &cd) const
{
  known_function_manager *known_fn_mgr = m_mgr->get_known_function_manager ();
  return known_fn_mgr->get_match (fndecl, cd);
}

/* Get any known_function for IFN, or nullptr.  */

const known_function *
region_model::get_known_function (enum internal_fn ifn) const
{
  known_function_manager *known_fn_mgr = m_mgr->get_known_function_manager ();
  return known_fn_mgr->get_internal_fn (ifn);
}

/* Get any builtin_known_function for CALL and emit any warning to CTXT
   if not nullptr.

   The call must match all assumptions made by the known_function (such as
   e.g. "argument 1's type must be a pointer type").

   Return nullptr if no builtin_known_function is found, or it does
   not match the assumption(s).

   Internally calls get_known_function to find a known_function and cast it
   to a builtin_known_function.

   For instance, calloc is a C builtin, defined in gcc/builtins.def
   by the DEF_LIB_BUILTIN macro. Such builtins are recognized by the
   analyzer by their name, so that even in C++ or if the user redeclares
   them but mismatch their signature, they are still recognized as builtins.

   Cases when a supposed builtin is not flagged as one by the FE:

    The C++ FE does not recognize calloc as a builtin if it has not been
    included from a standard header, but the C FE does. Hence in C++ if
    CALL comes from a calloc and stdlib is not included,
    gcc/tree.h:fndecl_built_in_p (CALL) would be false.

    In C code, a __SIZE_TYPE__ calloc (__SIZE_TYPE__, __SIZE_TYPE__) user
    declaration has obviously a mismatching signature from the standard, and
    its function_decl tree won't be unified by
    gcc/c-decl.cc:match_builtin_function_types.

   Yet in both cases the analyzer should treat the calls as a builtin calloc
   so that extra attributes unspecified by the standard but added by GCC
   (e.g. sprintf attributes in gcc/builtins.def), useful for the detection of
   dangerous behavior, are indeed processed.

   Therefore for those cases when a "builtin flag" is not added by the FE,
   builtins' kf are derived from builtin_known_function, whose method
   builtin_known_function::builtin_decl returns the builtin's
   function_decl tree as defined in gcc/builtins.def, with all the extra
   attributes.  */

const builtin_known_function *
region_model::get_builtin_kf (const gcall &call,
			       region_model_context *ctxt /* = nullptr */) const
{
  region_model *mut_this = const_cast <region_model *> (this);
  tree callee_fndecl = mut_this->get_fndecl_for_call (call, ctxt);
  if (! callee_fndecl)
    return nullptr;

  call_details cd (call, mut_this, ctxt);
  if (const known_function *kf = get_known_function (callee_fndecl, cd))
    return kf->dyn_cast_builtin_kf ();

  return nullptr;
}

/* Subclass of custom_edge_info for use by exploded_edges that represent
   an exception being thrown from a call we don't have the code for.  */

class exception_thrown_from_unrecognized_call : public custom_edge_info
{
public:
  exception_thrown_from_unrecognized_call (const gcall &call,
					   tree fndecl)
  : m_call (call),
    m_fndecl (fndecl)
  {
  }

  void print (pretty_printer *pp) const final override
  {
    if (m_fndecl)
      pp_printf (pp, "if %qD throws an exception...", m_fndecl);
    else
      pp_printf (pp, "if the called function throws an exception...");
  };

  bool
  update_model (region_model *model,
		const exploded_edge *,
		region_model_context *ctxt) const final override
  {
    /* Allocate an exception and set it as the current exception.  */
    const cluster_region *exception_reg
      = model->get_or_create_region_for_heap_alloc
	  (nullptr, /* We don't know the size of the region.  */
	   ctxt);

    region_model_manager *mgr = model->get_manager ();
    conjured_purge p (model, ctxt);

    /* Conjure a bit_contents for the exception region.  */
    auto &bc_mgr = mgr->get_node_manager ().get_bit_contents_manager ();
    auto &exception_bc = bc_mgr.get_conjured_bit_contents (*exception_reg,
							   &m_call,
							   p, 0);
    model->set_bit_contents_raw (*exception_reg, exception_bc);

    const svalue *exception_ptr_sval
      = mgr->get_ptr_svalue (ptr_type_node, exception_reg);
    const svalue *tinfo_sval
      = mgr->get_or_create_conjured_svalue (ptr_type_node,
					    &m_call,
					    exception_reg, p, 1);
    const svalue *destructor_sval
      = mgr->get_or_create_conjured_svalue (ptr_type_node,
					    &m_call,
					    exception_reg, p, 2);

    /* Push a new exception_node on the model's thrown exception stack.  */
    exception_node eh_node (exception_ptr_sval, tinfo_sval, destructor_sval);
    model->push_thrown_exception (eh_node);

    return true;
  }

  void
  add_events_to_path (checker_path *emission_path,
		      const exploded_edge &eedge,
		      pending_diagnostic &,
		      const state_transition *) const final override
  {
    const exploded_node *dst_node = eedge.m_dest;
    const program_point &dst_point = dst_node->get_point ();
    const int dst_stack_depth = dst_point.get_stack_depth ();

    emission_path->add_event
      (std::make_unique<throw_from_call_to_external_fn_event>
	 (event_loc_info (m_call.location,
			  dst_point.get_fndecl (),
			  dst_stack_depth),
	  dst_node,
	  m_call,
	  m_fndecl));
  }

  exploded_node *
  create_enode (exploded_graph &eg,
		const program_point &point,
		program_state &&state,
		exploded_node *enode_for_diag,
		region_model_context *ctxt) const final override
  {
    exploded_node *thrown_enode
      = eg.get_or_create_node (point, state, enode_for_diag,
			       /* Don't add to worklist.  */
			       false);
    if (!thrown_enode)
      return nullptr;

    /* Add successor edges for thrown_enode "by hand" for the exception.  */
    eg.unwind_from_exception (*thrown_enode,
			      &m_call,
			      ctxt);
    return thrown_enode;
  }

private:
  const gcall &m_call;
  tree m_fndecl; // could be null
};

/* Get a set of functions that are assumed to not throw exceptions.  */

static function_set
get_fns_assumed_not_to_throw ()
{
  // TODO: populate this list more fully
  static const char * const fn_names[] = {
    /* This array must be kept sorted.  */

    "fclose"
  };
  const size_t count = ARRAY_SIZE (fn_names);
  function_set fs (fn_names, count);
  return fs;
}

/* Return true if CALL could throw an exception.
   FNDECL could be NULL_TREE.  */

static bool
can_throw_p (const gcall &call, tree fndecl)
{
  if (!flag_exceptions)
    return false;

  /* Compatibility flag to allow the user to assume external functions
     never throw exceptions.  This may be useful when using the analyzer
     on C code that is compiled with -fexceptions, but for which the headers
     haven't yet had "nothrow" attributes systematically added.  */
  if (flag_analyzer_assume_nothrow)
    return false;

  if (gimple_call_nothrow_p (&call))
    return false;

  if (fndecl)
    {
      /* If we are checking a thunk, we want to verify whether or not the
	 underlying function is nothrow.  */
      if (cgraph_node *n = cgraph_node::get (fndecl))
	fndecl = n->function_symbol ()->decl;

      if (TREE_NOTHROW (fndecl))
	return false;

      const function_set fs = get_fns_assumed_not_to_throw ();
      if (fs.contains_decl_p (fndecl))
	return false;
    }

  return true;
}

/* Given CALL where we don't know what code is being called
   (by not having the body of FNDECL, or having NULL_TREE for FNDECL),
  potentially bifurcate control flow to simulate the call throwing
  an exception.  */

void
region_model::check_for_throw_inside_call (const gcall &call,
					   tree fndecl,
					   region_model_context *ctxt)
{
  if (!ctxt)
    return;

  /* Could this function throw an exception?
     If so, add an extra e-edge for that.  */
  if (!can_throw_p (call, fndecl))
    return;

  auto throws_exception
    = std::make_unique<exception_thrown_from_unrecognized_call> (call, fndecl);
  ctxt->bifurcate (std::move (throws_exception));
}

/* A subclass of pending_diagnostic for complaining about jumps through NULL
   function pointers.  */

class jump_through_null : public pending_diagnostic_subclass<jump_through_null>
{
public:
  jump_through_null (const gcall &call)
  : m_call (call)
  {}

  const char *get_kind () const final override
  {
    return "jump_through_null";
  }

  bool operator== (const jump_through_null &other) const
  {
    return &m_call == &other.m_call;
  }

  int get_controlling_option () const final override
  {
    return OPT_Wanalyzer_jump_through_null;
  }

  bool emit (diagnostic_emission_context &ctxt) final override
  {
    return ctxt.warn ("jump through null pointer");
  }

  bool describe_final_event (pretty_printer &pp,
			     const evdesc::final_event &) final override
  {
    pp_string (&pp, "jump through null pointer here");
    return true;
  }

private:
  const gcall &m_call;
};
/* Update this model for the CALL stmt, using CTXT to report any
   diagnostics - the first half.

   Updates to the region_model that should be made *before* sm-states
   are updated are done here; other updates to the region_model are done
   in region_model::on_call_post.

   Return true if the function call has unknown side effects (it wasn't
   recognized and we don't have a body for it, or are unable to tell which
   fndecl it is).  */

bool
region_model::on_call_pre (const gcall &call, region_model_context *ctxt)
{
  call_details cd (call, this, ctxt);

  /* Special-case for IFN_DEFERRED_INIT.
     We want to report uninitialized variables with -fanalyzer (treating
     -ftrivial-auto-var-init= as purely a mitigation feature).
     Handle IFN_DEFERRED_INIT by treating it as no-op: don't touch the
     lhs of the call, so that it is still uninitialized from the point of
     view of the analyzer.  */
  if (gimple_call_internal_p (&call)
      && gimple_call_internal_fn (&call) == IFN_DEFERRED_INIT)
    return false; /* No side effects.  */

  /* Get svalues for all of the arguments at the callsite, to ensure that we
     complain about any uninitialized arguments.  This might lead to
     duplicates if any of the handling below also looks up the svalues,
     but the deduplication code should deal with that.  */
  if (ctxt)
    check_call_args (cd);

  tree callee_fndecl = get_fndecl_for_call (call, ctxt);

  if (gimple_call_internal_p (&call))
    if (const known_function *kf
	  = get_known_function (gimple_call_internal_fn (&call)))
      {
	kf->impl_call_pre (cd);
	return false; /* No further side effects.  */
      }

  if (!callee_fndecl)
    {
      /* Check for jump through nullptr.  */
      if (ctxt)
	if (tree fn_ptr = gimple_call_fn (&call))
	  {
	    const svalue *fn_ptr_sval = get_rvalue (fn_ptr, ctxt);
	    if (fn_ptr_sval->all_zeroes_p ())
	      {
		ctxt->warn
		  (std::make_unique<jump_through_null> (call));
		ctxt->terminate_path ();
		return true;
	      }
	  }

      check_for_throw_inside_call (call, NULL_TREE, ctxt);
      cd.set_any_lhs_with_defaults ();
      return true; /* Unknown side effects.  */
    }

  if (const known_function *kf = get_known_function (callee_fndecl, cd))
    {
      kf->impl_call_pre (cd);
      return false; /* No further side effects.  */
    }

  cd.set_any_lhs_with_defaults ();

  const int callee_fndecl_flags = flags_from_decl_or_type (callee_fndecl);
  if (callee_fndecl_flags & (ECF_CONST | ECF_PURE))
    return false; /* No side effects.  */

  attr_fnspec fnspec = gimple_call_fnspec (&call);
  if (fnspec.known_p () && fnspec.errno_maybe_written_p ())
    {
      bool args_written = false;
      for (unsigned i = 0; i < gimple_call_num_args (&call); i++)
	if (POINTER_TYPE_P (TREE_TYPE (gimple_call_arg (&call, i)))
	    && (!fnspec.arg_specified_p (i) || fnspec.arg_maybe_written_p (i)))
	  args_written = true;
      if (!args_written)
	{
	  mark_region_as_conjured (*m_mgr->get_errno_region (), call, ctxt);
	  return false; /* No side effects other than on errno.  */
	}
    }

  if (fndecl_built_in_p (callee_fndecl))
    return true; /* Unknown side effects.  */

  if (!fndecl_has_gimple_body_p (callee_fndecl))
    {
      check_for_throw_inside_call (call, callee_fndecl, ctxt);
      return true; /* Unknown side effects.  */
    }

  return false; /* No side effects.  */
}

/* Update this model for the CALL stmt, using CTXT to report any
   diagnostics - the second half.

   Updates to the region_model that should be made *after* sm-states
   are updated are done here; other updates to the region_model are done
   in region_model::on_call_pre.

   If UNKNOWN_SIDE_EFFECTS is true, also call handle_unrecognized_call
   to purge state.  */

void
region_model::on_call_post (const gcall &call,
			    bool unknown_side_effects,
			    region_model_context *ctxt)
{
  if (tree callee_fndecl = get_fndecl_for_call (call, ctxt))
    {
      call_details cd (call, this, ctxt);
      if (const known_function *kf = get_known_function (callee_fndecl, cd))
	{
	  kf->impl_call_post (cd);
	  return;
	}
      /* Was this fndecl referenced by
	 __attribute__((malloc(FOO)))?  */
      if (lookup_attribute ("*dealloc", DECL_ATTRIBUTES (callee_fndecl)))
	{
	  impl_deallocation_call (cd);
	  return;
	}
    }

  if (unknown_side_effects)
    {
      handle_unrecognized_call (call, ctxt);
      if (ctxt)
	ctxt->maybe_did_work ();
    }
}

/* Purge state involving NODE from this region_model, using CTXT
   (if non-NULL) to purge other state in a program_state.

   For example, if we're at the def-stmt of an SSA name, then we need to
   purge any state for svalues that involve that SSA name.  This avoids
   false positives in loops, since a symbolic value referring to the
   SSA name will be referring to the previous value of that SSA name.

   For example, in:
     while ((e = hashmap_iter_next(&iter))) {
       struct oid2strbuf *e_strbuf = (struct oid2strbuf *)e;
       free (e_strbuf->value);
     }
   at the def-stmt of e_8:
     e_8 = hashmap_iter_next (&iter);
   we should purge the "freed" state of:
     INIT_VAL(CAST_REG(‘struct oid2strbuf’, (*INIT_VAL(e_8))).value)
   which is the "e_strbuf->value" value from the previous iteration,
   or we will erroneously report a double-free - the "e_8" within it
   refers to the previous value.  */

void
region_model::purge_state_involving (const symbolic::node &node,
				     region_model_context *ctxt)
{
  m_store.purge_state_involving (node);
  m_constraints->purge_state_involving (node);
  m_dynamic_extents.purge_state_involving (node);
  if (ctxt)
    ctxt->purge_state_involving (node);
}

/* A pending_note subclass for adding a note about an
   __attribute__((access, ...)) to a diagnostic.  */

class reason_attr_access : public pending_note_subclass<reason_attr_access>
{
public:
  reason_attr_access (tree callee_fndecl, const attr_access &access)
  : m_callee_fndecl (callee_fndecl),
    m_ptr_argno (access.ptrarg),
    m_access_str (TREE_STRING_POINTER (access.to_external_string ()))
  {
  }

  const char *get_kind () const final override { return "reason_attr_access"; }

  void emit () const final override
  {
    auto_urlify_attributes sentinel;
    inform (DECL_SOURCE_LOCATION (m_callee_fndecl),
	    "parameter %i of %qD marked with attribute %qs",
	    m_ptr_argno + 1, m_callee_fndecl, m_access_str);
  }

  bool operator== (const reason_attr_access &other) const
  {
    return (m_callee_fndecl == other.m_callee_fndecl
	    && m_ptr_argno == other.m_ptr_argno
	    && !strcmp (m_access_str, other.m_access_str));
  }

private:
  tree m_callee_fndecl;
  unsigned m_ptr_argno;
  const char *m_access_str;
};

/* Check CALL a call to external function CALLEE_FNDECL based on
   any __attribute__ ((access, ....) on the latter, complaining to
   CTXT about any issues.

   Currently we merely call check_region_for_write on any regions
   pointed to by arguments marked with a "write_only" or "read_write"
   attribute.  */

void
region_model::check_function_attr_access (const gcall &call,
					  tree callee_fndecl,
					  region_model_context *ctxt,
					  rdwr_map &rdwr_idx) const
{
  gcc_assert (callee_fndecl);
  gcc_assert (ctxt);

  tree fntype = TREE_TYPE (callee_fndecl);
  gcc_assert (fntype);

  unsigned argno = 0;

  for (tree iter = TYPE_ARG_TYPES (fntype); iter;
       iter = TREE_CHAIN (iter), ++argno)
    {
      const attr_access* access = rdwr_idx.get (argno);
      if (!access)
	continue;

      /* Ignore any duplicate entry in the map for the size argument.  */
      if (access->ptrarg != argno)
	continue;

      if (access->mode == access_write_only
	  || access->mode == access_read_write)
	{
	  /* Subclass of annotating_context that
	     adds a note about the attr access to any saved diagnostics.  */
	  class annotating_ctxt : public annotating_context
	  {
	  public:
	    annotating_ctxt (tree callee_fndecl,
			     const attr_access &access,
			     region_model_context *ctxt)
	    : annotating_context (ctxt),
	      m_callee_fndecl (callee_fndecl),
	      m_access (access)
	    {
	    }
	    void add_annotations () final override
	    {
	      add_note (std::make_unique<reason_attr_access>
			  (m_callee_fndecl, m_access));
	    }
	  private:
	    tree m_callee_fndecl;
	    const attr_access &m_access;
	  };

	  /* Use this ctxt below so that any diagnostics get the
	     note added to them.  */
	  annotating_ctxt my_ctxt (callee_fndecl, *access, ctxt);

	  tree ptr_tree = gimple_call_arg (&call, access->ptrarg);
	  const svalue *ptr_sval = get_rvalue (ptr_tree, &my_ctxt);
	  const region *reg = deref_rvalue (ptr_sval, ptr_tree, &my_ctxt);
	  check_region_for_write (reg, nullptr, &my_ctxt);
	  /* We don't use the size arg for now.  */
	}
    }
}

/* Subroutine of region_model::check_function_attr_null_terminated_string_arg,
   checking one instance of __attribute__((null_terminated_string_arg)).  */

void
region_model::
check_one_function_attr_null_terminated_string_arg (const gcall &call,
						    tree callee_fndecl,
						    region_model_context *ctxt,
						    rdwr_map &rdwr_idx,
						    tree attr)
{
  gcc_assert (callee_fndecl);
  gcc_assert (ctxt);
  gcc_assert (attr);

  tree arg = TREE_VALUE (attr);
  if (!arg)
    return;

  /* Convert from 1-based to 0-based index.  */
  unsigned int arg_idx = TREE_INT_CST_LOW (TREE_VALUE (arg)) - 1;

  /* If there's also an "access" attribute on the ptr param
     for reading with a size param specified, then that size
     limits the size of the possible read from the pointer.  */
  if (const attr_access* access = rdwr_idx.get (arg_idx))
    if ((access->mode == access_read_only
	 || access->mode == access_read_write)
	&& access->sizarg != UINT_MAX)
      {
	call_details cd_checked (call, this, ctxt);
	auto &limit_num_bytes = cd_checked.get_arg_as_num_bytes (access->sizarg);
	auto sym_ptr = cd_checked.get_arg_as_sym_ptr (arg_idx);
	/* Try reading all of the bytes expressed by the size param,
	   but without emitting warnings (via a null context).  */
	auto &bv = read_bytes (sym_ptr,
			       NULL_TREE,
			       limit_num_bytes,
			       nullptr);

	poison_finder v;
	bv.accept_node_visitor (v);
	if (v.m_found_poison)
	  {
	    /* Reading up to the truncation limit caused issues.
	       Assume that the string is meant to be terminated
	       before then, so perform a *checked* check for the
	       terminator.  */
	    check_for_null_terminated_string_arg (cd_checked,
						  arg_idx);
	  }
	else
	  {
	    /* Reading up to the truncation limit seems OK; repeat
	       the read, but with checking enabled.  */
	    read_bytes (sym_ptr,
			NULL_TREE,
			limit_num_bytes,
			ctxt);
	  }
	return;
      }

  /* Otherwise, we don't have an access-attribute limiting the read.
     Simulate a read up to the null terminator (if any).  */

  call_details cd (call, this, ctxt);
  check_for_null_terminated_string_arg (cd, arg_idx);
}

/* Check CALL a call to external function CALLEE_FNDECL for any uses
   of __attribute__ ((null_terminated_string_arg)), complaining
   to CTXT about any issues.

   Use RDWR_IDX for tracking uses of __attribute__ ((access, ....).  */

void
region_model::
check_function_attr_null_terminated_string_arg (const gcall &call,
						tree callee_fndecl,
						region_model_context *ctxt,
						rdwr_map &rdwr_idx)
{
  gcc_assert (callee_fndecl);
  gcc_assert (ctxt);

  tree fntype = TREE_TYPE (callee_fndecl);
  gcc_assert (fntype);

  /* A function declaration can specify multiple attribute
     null_terminated_string_arg, each with one argument.  */
  for (tree attr = TYPE_ATTRIBUTES (fntype); attr; attr = TREE_CHAIN (attr))
    {
      attr = lookup_attribute ("null_terminated_string_arg", attr);
      if (!attr)
	return;

      check_one_function_attr_null_terminated_string_arg (call, callee_fndecl,
							  ctxt, rdwr_idx,
							  attr);
    }
}

/* Check CALL a call to external function CALLEE_FNDECL for any
   function attributes, complaining to CTXT about any issues.  */

void
region_model::check_function_attrs (const gcall &call,
				    tree callee_fndecl,
				    region_model_context *ctxt)
{
  gcc_assert (callee_fndecl);
  gcc_assert (ctxt);

  tree fntype = TREE_TYPE (callee_fndecl);
  if (!fntype)
    return;

  if (!TYPE_ATTRIBUTES (fntype))
    return;

  /* Initialize a map of attribute access specifications for arguments
     to the function call.  */
  rdwr_map rdwr_idx;
  init_attr_rdwr_indices (&rdwr_idx, TYPE_ATTRIBUTES (fntype));

  check_function_attr_access (call, callee_fndecl, ctxt, rdwr_idx);
  check_function_attr_null_terminated_string_arg (call, callee_fndecl,
						  ctxt, rdwr_idx);
}

/* Handle a call CALL to a function with unknown behavior.

   Traverse the regions in this model, determining what regions are
   reachable from pointer arguments to CALL and from global variables,
   recursively.

   Set all reachable regions to new unknown values and purge sm-state
   from their values, and from values that point to them.  */

void
region_model::handle_unrecognized_call (const gcall &call,
					region_model_context *ctxt)
{
  tree fndecl = get_fndecl_for_call (call, ctxt);

  if (fndecl && ctxt)
    check_function_attrs (call, fndecl, ctxt);

  reachable_regions reachable_regs (this);

  /* Determine the reachable regions and their mutability.  */
  {
    /* Add globals and regions that already escaped in previous
       unknown calls.  */
    m_store.for_each_cluster (reachable_regions::init_cluster_cb,
			      &reachable_regs);

    /* Params that are pointers.  */
    tree iter_param_types = NULL_TREE;
    if (fndecl)
      iter_param_types = TYPE_ARG_TYPES (TREE_TYPE (fndecl));
    for (unsigned arg_idx = 0; arg_idx < gimple_call_num_args (&call);
	 arg_idx++)
      {
	/* Track expected param type, where available.  */
	tree param_type = NULL_TREE;
	if (iter_param_types)
	  {
	    param_type = TREE_VALUE (iter_param_types);
	    gcc_assert (param_type);
	    iter_param_types = TREE_CHAIN (iter_param_types);
	  }

	tree parm = gimple_call_arg (&call, arg_idx);
	const svalue *parm_sval = get_rvalue (parm, ctxt);
	reachable_regs.handle_parm (parm_sval, param_type);
      }
  }

  uncertainty_t *uncertainty = ctxt ? ctxt->get_uncertainty () : nullptr;

  /* Purge sm-state for the svalues that were reachable,
     both in non-mutable and mutable form.  */
  for (value_set::iterator iter
	 = reachable_regs.begin_reachable_svals ();
       iter != reachable_regs.end_reachable_svals (); ++iter)
    {
      if (ctxt)
	ctxt->on_unknown_change (**iter, false);
    }
  for (value_set::iterator iter
	 = reachable_regs.begin_mutable_svals ();
       iter != reachable_regs.end_mutable_svals (); ++iter)
    {
      if (ctxt)
	ctxt->on_unknown_change (**iter, true);
      if (uncertainty)
	uncertainty->on_mutable_value_at_unknown_call (**iter);
    }

  /* Mark any clusters that have escaped.  */
  reachable_regs.mark_escaped_clusters (ctxt);

  /* Update bindings for all clusters that have escaped, whether above,
     or previously.  */
  m_store.on_unknown_fncall (call,
			     conjured_purge (this, ctxt));

  /* Purge dynamic extents from any regions that have escaped mutably:
     realloc could have been called on them.  */
  for (hash_set<const cluster_region *>::iterator
	 iter = reachable_regs.begin_mutable_cluster_regs ();
       iter != reachable_regs.end_mutable_cluster_regs ();
       ++iter)
    {
      const cluster_region *cluster_reg = (*iter);
      unset_dynamic_extents (cluster_reg);
    }
}

/* Traverse the regions in this model, determining what regions are
   reachable from the store and populating *OUT.

   If EXTRA_SVAL is non-NULL, treat it as an additional "root"
   for reachability (for handling return values from functions when
   analyzing return of the only function on the stack).

   If UNCERTAINTY is non-NULL, treat any svalues that were recorded
   within it as being maybe-bound as additional "roots" for reachability.

   Find svalues that haven't leaked.    */

void
region_model::get_reachable_svalues (value_set *out,
				     const svalue *extra_sval,
				     const uncertainty_t *uncertainty)
{
  reachable_regions reachable_regs (this);

  /* Add globals and regions that already escaped in previous
     unknown calls.  */
  m_store.for_each_cluster (reachable_regions::init_cluster_cb,
			    &reachable_regs);

  if (extra_sval)
    reachable_regs.handle_value (*extra_sval);

  if (uncertainty)
    for (uncertainty_t::iterator iter
	   = uncertainty->begin_maybe_bound_svals ();
	 iter != uncertainty->end_maybe_bound_svals (); ++iter)
      reachable_regs.handle_value (**iter);

  /* Get regions for locals that have explicitly bound values.  */
  for (store::cluster_map_t::iterator iter = m_store.begin ();
       iter != m_store.end (); ++iter)
    {
      const region *base_reg = (*iter).first;
      if (const region *parent = base_reg->get_parent_region ())
	if (parent->get_kind () == RK_FRAME)
	  reachable_regs.add (base_reg, false);
    }

  /* Populate *OUT based on the values that were reachable.  */
  for (value_set::iterator iter
	 = reachable_regs.begin_reachable_svals ();
       iter != reachable_regs.end_reachable_svals (); ++iter)
    out->add (*iter);
}

/* Update this model for the RETURN_STMT, using CTXT to report any
   diagnostics.  */

void
region_model::on_return (const greturn *return_stmt, region_model_context *ctxt)
{
  tree callee = get_current_function ()->decl;
  tree lhs = DECL_RESULT (callee);
  tree rhs = gimple_return_retval (return_stmt);

  if (lhs && rhs)
    {
      const svalue *sval = get_rvalue (rhs, ctxt);
      const region *ret_reg = get_lvalue (lhs, ctxt);
      set_value (ret_reg, sval, ctxt);
    }
}

/* Implementation of region_model::get_lvalue; the latter adds type-checking.

   Get the id of the region for PV within this region_model,
   emitting any diagnostics to CTXT.  */

const region *
region_model::get_lvalue_1 (path_var pv, region_model_context *ctxt) const
{
  tree expr = pv.m_tree;

  gcc_assert (expr);

  switch (TREE_CODE (expr))
    {
    default:
      return m_mgr->get_region_for_unexpected_tree_code (ctxt, expr,
							 dump_location_t ());

    case ARRAY_REF:
      {
	tree array = TREE_OPERAND (expr, 0);
	tree index = TREE_OPERAND (expr, 1);

	const region *array_reg = get_lvalue (array, ctxt);
	const svalue *index_sval = get_rvalue (index, ctxt);
	return m_mgr->get_element_region (array_reg,
					  TREE_TYPE (TREE_TYPE (array)),
					  index_sval);
      }
      break;

    case BIT_FIELD_REF:
      {
	tree inner_expr = TREE_OPERAND (expr, 0);
	const region *inner_reg = get_lvalue (inner_expr, ctxt);
	tree num_bits = TREE_OPERAND (expr, 1);
	tree first_bit_offset = TREE_OPERAND (expr, 2);
	gcc_assert (TREE_CODE (num_bits) == INTEGER_CST);
	gcc_assert (TREE_CODE (first_bit_offset) == INTEGER_CST);
	concrete_bit_range bits
	  (concrete_bit_offset (convert_from_integer_cst (first_bit_offset)),
	   concrete_bit_size (convert_from_integer_cst (num_bits)));
	return m_mgr->get_bit_range (inner_reg, TREE_TYPE (expr), bits);
      }
      break;

    case MEM_REF:
      {
	tree ptr = TREE_OPERAND (expr, 0);
	tree offset = TREE_OPERAND (expr, 1);
	const svalue *ptr_sval = get_rvalue (ptr, ctxt);
	const svalue *offset_sval = get_rvalue (offset, ctxt);
	const region *star_ptr = deref_rvalue (ptr_sval, ptr, ctxt);
	return m_mgr->get_offset_region (star_ptr,
					 TREE_TYPE (expr),
					 offset_sval);
      }
      break;

    case FUNCTION_DECL:
      return m_mgr->get_region_for_fndecl (expr);

    case LABEL_DECL:
      return m_mgr->get_region_for_label (expr);

    case VAR_DECL:
      /* Handle globals.  */
      if (is_global_var (expr))
	return m_mgr->get_region_for_global (expr);

      /* Fall through.  */

    case SSA_NAME:
    case PARM_DECL:
    case RESULT_DECL:
      {
	gcc_assert (TREE_CODE (expr) == SSA_NAME
		    || TREE_CODE (expr) == PARM_DECL
		    || VAR_P (expr)
		    || TREE_CODE (expr) == RESULT_DECL);

	int stack_index = pv.m_stack_depth;
	const frame_region *frame = get_frame_at_index (stack_index);
	gcc_assert (frame);
	return frame->get_region_for_local (m_mgr, expr, ctxt);
      }

    case COMPONENT_REF:
      {
	/* obj.field  */
	tree obj = TREE_OPERAND (expr, 0);
	tree field = TREE_OPERAND (expr, 1);
	const region *obj_reg = get_lvalue (obj, ctxt);
	return m_mgr->get_field_region (obj_reg, field);
      }
      break;

    case STRING_CST:
      return m_mgr->get_region_for_string (expr);
    }
}

/* Assert that SRC_TYPE can be converted to DST_TYPE as a no-op.  */

static void
assert_compat_types (tree src_type, tree dst_type)
{
  if (src_type && dst_type && !VOID_TYPE_P (dst_type))
    {
#if CHECKING_P
      if (!(useless_type_conversion_p (src_type, dst_type)))
	internal_error ("incompatible types: %qT and %qT", src_type, dst_type);
#endif
    }
}

/* Return true if SRC_TYPE can be converted to DST_TYPE as a no-op.  */

bool
compat_types_p (tree src_type, tree dst_type)
{
  if (src_type && dst_type && !VOID_TYPE_P (dst_type))
    if (!(useless_type_conversion_p (src_type, dst_type)))
      return false;
  return true;
}

/* Get the region for PV within this region_model,
   emitting any diagnostics to CTXT.  */

const region *
region_model::get_lvalue (path_var pv, region_model_context *ctxt) const
{
  if (pv.m_tree == NULL_TREE)
    return nullptr;

  const region *result_reg = get_lvalue_1 (pv, ctxt);
  assert_compat_types (result_reg->get_type (), TREE_TYPE (pv.m_tree));
  return result_reg;
}

/* Get the region for EXPR within this region_model (assuming the most
   recent stack frame if it's a local).  */

const region *
region_model::get_lvalue (tree expr, region_model_context *ctxt) const
{
  return get_lvalue (path_var (expr, get_stack_depth () - 1), ctxt);
}

/* Implementation of region_model::get_rvalue; the latter adds type-checking.

   Get the value of PV within this region_model,
   emitting any diagnostics to CTXT.  */

const svalue *
region_model::get_rvalue_1 (path_var pv, region_model_context *ctxt) const
{
  gcc_assert (pv.m_tree);

  switch (TREE_CODE (pv.m_tree))
    {
    default:
      return m_mgr->get_or_create_unknown_svalue (TREE_TYPE (pv.m_tree));

    case ADDR_EXPR:
      {
	/* "&EXPR".  */
	tree expr = pv.m_tree;
	tree op0 = TREE_OPERAND (expr, 0);
	const region *expr_reg = get_lvalue (op0, ctxt);
	return m_mgr->get_ptr_svalue (TREE_TYPE (expr), expr_reg);
      }
      break;

    case BIT_FIELD_REF:
      {
	tree expr = pv.m_tree;
	tree op0 = TREE_OPERAND (expr, 0);
	const region *reg = get_lvalue (op0, ctxt);
	tree num_bits = TREE_OPERAND (expr, 1);
	tree first_bit_offset = TREE_OPERAND (expr, 2);
	gcc_assert (TREE_CODE (num_bits) == INTEGER_CST);
	gcc_assert (TREE_CODE (first_bit_offset) == INTEGER_CST);
	bit_range bits (TREE_INT_CST_LOW (first_bit_offset),
			TREE_INT_CST_LOW (num_bits));
	return get_rvalue_for_bits (TREE_TYPE (expr), reg, bits, ctxt);
      }

    case VAR_DECL:
      if (DECL_HARD_REGISTER (pv.m_tree))
	{
	  /* If it has a hard register, it doesn't have a memory region
	     and can't be referred to as an lvalue.  */
	  return m_mgr->get_or_create_unknown_svalue (TREE_TYPE (pv.m_tree));
	}
      /* Fall through. */
    case PARM_DECL:
    case SSA_NAME:
    case RESULT_DECL:
    case ARRAY_REF:
      {
	const region *reg = get_lvalue (pv, ctxt);
	return get_store_value (reg, ctxt);
      }

    case REALPART_EXPR:
    case IMAGPART_EXPR:
    case VIEW_CONVERT_EXPR:
      {
	tree expr = pv.m_tree;
	tree arg = TREE_OPERAND (expr, 0);
	const svalue *arg_sval = get_rvalue (arg, ctxt);
	const svalue *sval_unaryop
	  = m_mgr->get_or_create_unaryop (TREE_TYPE (expr), TREE_CODE (expr),
					  arg_sval);
	return sval_unaryop;
      };

    case INTEGER_CST:
    case REAL_CST:
    case COMPLEX_CST:
    case VECTOR_CST:
    case STRING_CST:
    case RAW_DATA_CST:
      return m_mgr->get_or_create_constant_svalue (pv.m_tree);

    case POINTER_PLUS_EXPR:
	{
	  tree expr = pv.m_tree;
	  tree ptr = TREE_OPERAND (expr, 0);
	  tree offset = TREE_OPERAND (expr, 1);
	  const svalue *ptr_sval = get_rvalue (ptr, ctxt);
	  const svalue *offset_sval = get_rvalue (offset, ctxt);
	  const svalue *sval_binop
	    = m_mgr->get_or_create_binop (TREE_TYPE (expr), POINTER_PLUS_EXPR,
					  ptr_sval, offset_sval);
	  return sval_binop;
	}

    /* Binary ops.  */
    case PLUS_EXPR:
    case MULT_EXPR:
    case BIT_AND_EXPR:
    case BIT_IOR_EXPR:
    case BIT_XOR_EXPR:
	{
	  tree expr = pv.m_tree;
	  tree arg0 = TREE_OPERAND (expr, 0);
	  tree arg1 = TREE_OPERAND (expr, 1);
	  const svalue *arg0_sval = get_rvalue (arg0, ctxt);
	  const svalue *arg1_sval = get_rvalue (arg1, ctxt);
	  const svalue *sval_binop
	    = m_mgr->get_or_create_binop (TREE_TYPE (expr), TREE_CODE (expr),
					  arg0_sval, arg1_sval);
	  return sval_binop;
	}

    case COMPONENT_REF:
    case MEM_REF:
      {
	const region *ref_reg = get_lvalue (pv, ctxt);
	return get_store_value (ref_reg, ctxt);
      }
    case OBJ_TYPE_REF:
      {
        tree expr = OBJ_TYPE_REF_EXPR (pv.m_tree);
        return get_rvalue (expr, ctxt);
      }
    }
}

/* Get the value of PV within this region_model,
   emitting any diagnostics to CTXT.  */

const svalue *
region_model::get_rvalue (path_var pv, region_model_context *ctxt) const
{
  if (pv.m_tree == NULL_TREE)
    return nullptr;

  const svalue *result_sval = get_rvalue_1 (pv, ctxt);

  assert_compat_types (result_sval->get_type (), TREE_TYPE (pv.m_tree));

  result_sval = check_for_poison (result_sval, pv.m_tree, nullptr, ctxt);

  return result_sval;
}

/* Get the value of EXPR within this region_model (assuming the most
   recent stack frame if it's a local).  */

const svalue *
region_model::get_rvalue (tree expr, region_model_context *ctxt) const
{
  return get_rvalue (path_var (expr, get_stack_depth () - 1), ctxt);
}

/* Return true if this model is on a path with "main" as the entrypoint
   (as opposed to one in which we're merely analyzing a subset of the
   path through the code).  */

bool
region_model::called_from_main_p () const
{
  if (!m_current_frame)
    return false;
  /* Determine if the oldest stack frame in this model is for "main".  */
  const frame_region *frame0 = get_frame_at_index (0);
  gcc_assert (frame0);
  return id_equal (DECL_NAME (frame0->get_function ().decl), "main");
}

baseline_state
region_model::get_baseline_state () const
{
  if (called_from_main_p ())
    return baseline_state::main;
  else
    return baseline_state::after_main;
}

/* Subroutine of region_model::get_store_value for when REG is (or is within)
   a global variable that hasn't been touched since the start of this path
   (or was implicitly touched due to a call to an unknown function).  */

const svalue *
region_model::get_initial_value_for_global (const region *reg) const
{
  /* Get the decl that REG is for (or is within).  */
  const decl_region *cluster_reg
    = reg->get_cluster_region ()->dyn_cast_decl_region ();
  gcc_assert (cluster_reg);
  tree decl = cluster_reg->get_decl ();

  /* Special-case: to avoid having to explicitly update all previously
     untracked globals when calling an unknown fn, they implicitly have
     an unknown value if an unknown call has occurred, unless this is
     static to-this-TU and hasn't escaped.  Globals that have escaped
     are explicitly tracked, so we shouldn't hit this case for them.  */
  if (m_store.called_unknown_fn_p ()
      && TREE_PUBLIC (decl)
      && !TREE_READONLY (decl))
    return m_mgr->get_or_create_unknown_svalue (reg->get_type ());

  /* If we are on a path from the entrypoint from "main" and we have a
     global decl defined in this TU that hasn't been touched yet, then
     the initial value of REG can be taken from the initialization value
     of the decl.  */
  if (called_from_main_p () || TREE_READONLY (decl))
    return reg->get_initial_value_at_main (m_mgr);

  /* Otherwise, return INIT_VAL(REG).  */
  return m_mgr->get_or_create_initial_value (reg);
}

/* Get a value for REG, looking it up in the store, or otherwise falling
   back to "initial" or "unknown" values.
   Use CTXT to report any warnings associated with reading from REG. */

const svalue *
region_model::get_store_value (const region *reg,
			       region_model_context *ctxt) const
{
  /* Getting the value of an empty region gives an unknown_svalue.  */
  if (reg->empty_p (*m_mgr))
    return m_mgr->get_or_create_unknown_svalue (reg->get_type ());

  /* Special-case: handle var_decls in the constant pool.  */
  if (const decl_region *decl_reg = reg->dyn_cast_decl_region ())
    if (const svalue *sval = decl_reg->maybe_get_constant_value (m_mgr))
      return sval;

  auto &bv = get_store_bits (reg->get_memory_range (*m_mgr), ctxt);
  return m_mgr->get_svalue_from_bit_vector (reg->get_type (), bv);
}

/* Simulate reading the bits for MEM_RANGE.
   If CTXT is non-null, complain to CTXT about any problems associated
   with the read.  */

const symbolic::bit_vector &
region_model::get_store_bits (const symbolic::memory_range &mem_range,
			      region_model_context *ctxt) const
{
  if (check_memory_range_access (mem_range,
				 access_direction::read,
				 nullptr,
				 ctxt))
    {
      /* Return a dummy bit_vector if any part of the access is invalid.  */
      auto &bv_mgr = m_mgr->get_node_manager ().get_bit_vector_manager ();
      return bv_mgr.get_unknown_bits (mem_range.get_size ());
    }
  return m_store.get_bits (mem_range, get_baseline_state ());
}

/* Get the bit_contents of CLUSTER_REG.
   No access checking is performed.  */

const symbolic::bit_contents &
region_model::get_bit_contents (const cluster_region &cluster_reg) const
{
  return get_store ()->get_bit_contents (cluster_reg, get_baseline_state ());
}

/* Set the bit_contents of CLUSTER_REG.
   No access checking or alias-handling is performed.  */

void
region_model::set_bit_contents_raw (const cluster_region &cluster_reg,
				    const symbolic::bit_contents &new_bc)
{
  return get_store ()->set_bit_contents_raw (cluster_reg, new_bc, *this);
}

/* Return false if REG does not exist, true if it may do.
   This is for detecting regions within the stack that don't exist anymore
   after frames are popped.  */

bool
region_model::region_exists_p (const region *reg) const
{
  /* If within a stack frame, check that the stack frame is live.  */
  if (const frame_region *enclosing_frame = reg->maybe_get_frame_region ())
    {
      /* Check that the current frame is the enclosing frame, or is called
	 by it.  */
      for (const frame_region *iter_frame = get_current_frame (); iter_frame;
	   iter_frame = iter_frame->get_calling_frame ())
	if (iter_frame == enclosing_frame)
	  return true;
      return false;
    }

  return true;
}

/* Get a region for referencing PTR_SVAL, creating a region if need be, and
   potentially generating warnings via CTXT.
   PTR_SVAL must be of pointer type.
   PTR_TREE if non-NULL can be used when emitting diagnostics.  */

const region *
region_model::deref_rvalue (const svalue *ptr_sval, tree ptr_tree,
			    region_model_context *ctxt,
			    bool add_nonnull_constraint) const
{
  gcc_assert (ptr_sval);
  gcc_assert (ptr_sval->get_type ());
  gcc_assert (POINTER_TYPE_P (ptr_sval->get_type ()));

  /* If we're dereferencing PTR_SVAL, assume that it is non-NULL; add this
     as a constraint.  This suppresses false positives from
     -Wanalyzer-null-dereference for the case where we later have an
     if (PTR_SVAL) that would occur if we considered the false branch
     and transitioned the malloc state machine from start->null.  */
  if (add_nonnull_constraint)
    {
      tree null_ptr_cst = build_int_cst (ptr_sval->get_type (), 0);
      const svalue *null_ptr
	= m_mgr->get_or_create_constant_svalue (null_ptr_cst);
      m_constraints->add_constraint (ptr_sval, NE_EXPR, null_ptr);
    }

  switch (ptr_sval->get_kind ())
    {
    default:
      break;

    case SK_BINOP:
      {
	const binop_svalue *binop_sval
	  = as_a <const binop_svalue *> (ptr_sval);
	switch (binop_sval->get_op ())
	  {
	  case POINTER_PLUS_EXPR:
	    {
	      /* If we have a symbolic value expressing pointer arithmetic,
		 try to convert it to a suitable region.  */
	      const region *parent_region
		= deref_rvalue (binop_sval->get_arg0 (), NULL_TREE, ctxt);
	      const svalue *offset = binop_sval->get_arg1 ();
	      tree type= TREE_TYPE (ptr_sval->get_type ());
	      return m_mgr->get_offset_region (parent_region, type, offset);
	    }
	  default:
	    break;
	  }
      }
      break;

    case SK_POISONED:
      {
	if (ctxt)
	  {
	    tree ptr = get_representative_tree (ptr_sval);
	    /* If we can't get a representative tree for PTR_SVAL
	       (e.g. if it hasn't been bound into the store), then
	       fall back on PTR_TREE, if non-NULL.  */
	    if (!ptr)
	      ptr = ptr_tree;
	    if (ptr)
	      {
		const poisoned_svalue *poisoned_sval
		  = as_a <const poisoned_svalue *> (ptr_sval);
		enum poison_kind pkind = poisoned_sval->get_poison_kind ();
		ctxt->warn (make_poisoned_value_diagnostic
			      (ptr, pkind, nullptr, nullptr));
	      }
	  }
      }
      break;
    }

  return m_mgr->get_symbolic_region (ptr_sval);
}

/* Attempt to get BITS within any value of REG, as TYPE.
   In particular, extract values from compound_svalues for the case
   where there's a concrete binding at BITS.
   Return an unknown svalue if we can't handle the given case.
   Use CTXT to report any warnings associated with reading from REG.  */

const svalue *
region_model::get_rvalue_for_bits (tree type,
				   const region *reg,
				   const bit_range &bits,
				   region_model_context *ctxt) const
{
  auto &bv = get_store_bits (reg->get_memory_range (*m_mgr), ctxt);
  auto &cropped = bv.get_cropped_bits (convert_from_bit_range (bits));
  return get_manager ()->get_svalue_from_bit_vector (type, cropped);
}

/* Use CTXT to warn If BASE_REG is a region that shouldn't be written to.  */

void
region_model::check_for_writable_region (const region *base_reg,
					 region_model_context *ctxt) const
{
  /* Fail gracefully if CTXT is nullptr.  */
  if (!ctxt)
    return;

  switch (base_reg->get_kind ())
    {
    default:
      break;
    case RK_FUNCTION:
      {
	const function_region *func_reg = as_a <const function_region *> (base_reg);
	tree fndecl = func_reg->get_fndecl ();
	ctxt->warn (make_write_to_const_diagnostic (func_reg, fndecl));
      }
      break;
    case RK_LABEL:
      {
	const label_region *label_reg = as_a <const label_region *> (base_reg);
	tree label = label_reg->get_label ();
	ctxt->warn (make_write_to_const_diagnostic (label_reg, label));
      }
      break;
    case RK_DECL:
      {
	const decl_region *decl_reg = as_a <const decl_region *> (base_reg);
	tree decl = decl_reg->get_decl ();
	/* Warn about writes to const globals.
	   Don't warn for writes to const locals, and params in particular,
	   since we would warn in push_frame when setting them up (e.g the
	   "this" param is "T* const").  */
	if (TREE_READONLY (decl)
	    && is_global_var (decl))
	  ctxt->warn (make_write_to_const_diagnostic (base_reg, decl));
      }
      break;
    case RK_STRING:
      ctxt->warn (make_write_to_string_literal_diagnostic (base_reg));
      break;
    }
}

/* Get the capacity of REG in bytes.  */

const svalue *
region_model::get_capacity (const region *reg) const
{
  switch (reg->get_kind ())
    {
    default:
      break;
    case RK_DECL:
      {
	const decl_region *decl_reg = as_a <const decl_region *> (reg);
	tree decl = decl_reg->get_decl ();
	if (TREE_CODE (decl) == SSA_NAME)
	  {
	    tree type = TREE_TYPE (decl);
	    tree size = TYPE_SIZE (type);
	    return get_rvalue (size, nullptr);
	  }
	else
	  {
	    tree size = decl_init_size (decl, false);
	    if (size)
	      return get_rvalue (size, nullptr);
	  }
      }
      break;
    case RK_SIZED:
      /* Look through sized regions to get at the capacity
	 of the underlying regions.  */
      return get_capacity (reg->get_parent_region ());
    case RK_STRING:
      {
	/* "Capacity" here means "size".  */
	const string_region *string_reg = as_a <const string_region *> (reg);
	tree string_cst = string_reg->get_string_cst ();
	return m_mgr->get_or_create_int_cst (size_type_node,
					     TREE_STRING_LENGTH (string_cst));
      }
      break;
    }

  if (const svalue *recorded = get_dynamic_extents (reg))
    return recorded;

  return m_mgr->get_or_create_unknown_svalue (sizetype);
}

const symbolic::scalar<integer_with_unit<units::byte>> &
region_model::get_capacity_as_scalar (const region *reg) const
{
  const svalue *sval = get_capacity (reg);

  auto &byte_mgr = m_mgr->get_node_manager ().get_scalars ().get_bytes ();
  return byte_mgr.get_scalar_from_svalue (*sval);
}

/* If CTXT is non-NULL, use it to warn about any problems accessing MEM_RANGE,
   using DIR to determine if this access is a read or write.
   Return TRUE if an OOB access was detected.
   If SVAL_HINT is non-NULL, use it as a hint in diagnostics
   about the value that would be written to the memory.  */

bool
region_model::
check_memory_range_access (const symbolic::memory_range &mem_range,
			   enum access_direction dir,
			   const svalue *sval_hint,
			   region_model_context *ctxt) const
{
  /* Fail gracefully if CTXT is NULL.  */
  if (!ctxt)
    return false;

  bool oob_access_detected = false;
  check_memory_range_for_taint (mem_range, ctxt);
  if (!check_memory_range_bounds (mem_range, dir, sval_hint, ctxt))
    oob_access_detected = true;

  switch (dir)
    {
    default:
      gcc_unreachable ();
    case access_direction::read:
      /* Currently a no-op.  */
      break;
    case access_direction::write:
      check_for_writable_region (&mem_range.get_cluster_region (), ctxt);
      break;
    }
  return oob_access_detected;
}

/* If CTXT is non-NULL, use it to warn about any problems accessing REG,
   using DIR to determine if this access is a read or write.
   Return TRUE if an OOB access was detected.
   If SVAL_HINT is non-NULL, use it as a hint in diagnostics
   about the value that would be written to REG.  */

bool
region_model::check_region_access (const region *reg,
				   enum access_direction dir,
				   const svalue *sval_hint,
				   region_model_context *ctxt) const
{
  return check_memory_range_access (reg->get_memory_range (*get_manager ()),
				    dir,
				    sval_hint,
				    ctxt);
}

/* If CTXT is non-NULL, use it to warn about any problems writing to REG.  */

void
region_model::check_region_for_write (const region *dest_reg,
				      const svalue *sval_hint,
				      region_model_context *ctxt) const
{
  check_region_access (dest_reg, access_direction::write, sval_hint, ctxt);
}

/* Concrete subclass for casts of pointers that lead to trailing bytes.  */

class dubious_allocation_size
: public pending_diagnostic_subclass<dubious_allocation_size>
{
public:
  dubious_allocation_size (const region *lhs, const region *rhs,
			   const svalue *capacity_sval, tree expr,
			   const gimple *stmt)
  : m_lhs (lhs), m_rhs (rhs),
    m_capacity_sval (capacity_sval), m_expr (expr),
    m_stmt (stmt),
    m_has_allocation_event (false)
  {
    gcc_assert (m_capacity_sval);
  }

  const char *get_kind () const final override
  {
    return "dubious_allocation_size";
  }

  bool operator== (const dubious_allocation_size &other) const
  {
    return (m_stmt == other.m_stmt
	    && pending_diagnostic::same_tree_p (m_expr, other.m_expr));
  }

  int get_controlling_option () const final override
  {
    return OPT_Wanalyzer_allocation_size;
  }

  bool emit (diagnostic_emission_context &ctxt) final override
  {
    ctxt.add_cwe (131);

    return ctxt.warn ("allocated buffer size is not a multiple"
		      " of the pointee's size");
  }

  bool
  describe_final_event (pretty_printer &pp,
			const evdesc::final_event &) final override
  {
    tree pointee_type = TREE_TYPE (m_lhs->get_type ());
    if (m_has_allocation_event)
      {
	pp_printf (&pp,
		   "assigned to %qT here;"
		   " %<sizeof (%T)%> is %qE",
		   m_lhs->get_type (), pointee_type,
		   size_in_bytes (pointee_type));
	return true;
      }
    /* Fallback: Typically, we should always see an allocation_event
       before.  */
    if (m_expr)
      {
	if (TREE_CODE (m_expr) == INTEGER_CST)
	  {
	    pp_printf (&pp,
		       "allocated %E bytes and assigned to"
		       " %qT here; %<sizeof (%T)%> is %qE",
		       m_expr, m_lhs->get_type (), pointee_type,
		       size_in_bytes (pointee_type));
	    return true;
	  }
	else
	  {
	    pp_printf (&pp,
		       "allocated %qE bytes and assigned to"
		       " %qT here; %<sizeof (%T)%> is %qE",
		       m_expr, m_lhs->get_type (), pointee_type,
		       size_in_bytes (pointee_type));
	    return true;
	  }
      }

    pp_printf (&pp,
	       "allocated and assigned to %qT here;"
	       " %<sizeof (%T)%> is %qE",
	       m_lhs->get_type (), pointee_type,
	       size_in_bytes (pointee_type));
    return true;
  }

  void
  add_region_creation_events (const region *,
			      tree capacity,
			      const event_loc_info &loc_info,
			      checker_path &emission_path) final override
  {
    emission_path.add_event
      (std::make_unique<region_creation_event_allocation_size>
	 (capacity, loc_info));

    m_has_allocation_event = true;
  }

  void mark_interesting_stuff (interesting_t *interest) final override
  {
    interest->add_region_creation (m_rhs);
  }

  void
  maybe_add_sarif_properties (diagnostics::sarif_object &result_obj)
    const final override
  {
    auto &props = result_obj.get_or_create_properties ();
#define PROPERTY_PREFIX "gcc/analyzer/dubious_allocation_size/"
    props.set (PROPERTY_PREFIX "lhs", m_lhs->to_json ());
    props.set (PROPERTY_PREFIX "rhs", m_rhs->to_json ());
    props.set (PROPERTY_PREFIX "capacity_sval", m_capacity_sval->to_json ());
#undef PROPERTY_PREFIX
  }

private:
  const region *m_lhs;
  const region *m_rhs;
  const svalue *m_capacity_sval;
  const tree m_expr;
  const gimple *m_stmt;
  bool m_has_allocation_event;
};

/* Return true on dubious allocation sizes for constant sizes.  */

static bool
capacity_compatible_with_type (tree cst, tree pointee_size_tree,
			       bool is_struct)
{
  gcc_assert (TREE_CODE (cst) == INTEGER_CST);
  gcc_assert (TREE_CODE (pointee_size_tree) == INTEGER_CST);

  unsigned HOST_WIDE_INT pointee_size = TREE_INT_CST_LOW (pointee_size_tree);
  unsigned HOST_WIDE_INT alloc_size = TREE_INT_CST_LOW (cst);

  if (is_struct)
    return alloc_size == 0 || alloc_size >= pointee_size;
  return alloc_size % pointee_size == 0;
}

static bool
capacity_compatible_with_type (tree cst, tree pointee_size_tree)
{
  return capacity_compatible_with_type (cst, pointee_size_tree, false);
}

/* Checks whether SVAL could be a multiple of SIZE_CST.

   It works by visiting all svalues inside SVAL until it reaches
   atomic nodes.  From those, it goes back up again and adds each
   node that is not a multiple of SIZE_CST to the RESULT_SET.  */

class size_visitor : public visitor
{
public:
  size_visitor (tree size_cst, const svalue *root_sval, constraint_manager *cm)
  : m_size_cst (size_cst), m_root_sval (root_sval), m_cm (cm)
  {
    m_root_sval->accept (this);
  }

  bool is_dubious_capacity ()
  {
    return result_set.contains (m_root_sval);
  }

  void visit_constant_svalue (const constant_svalue *sval) final override
  {
    check_constant (sval->get_constant (), sval);
  }

  void visit_unaryop_svalue (const unaryop_svalue *sval) final override
  {
    if (CONVERT_EXPR_CODE_P (sval->get_op ())
	  && result_set.contains (sval->get_arg ()))
      result_set.add (sval);
  }

  void visit_binop_svalue (const binop_svalue *sval) final override
  {
    const svalue *arg0 = sval->get_arg0 ();
    const svalue *arg1 = sval->get_arg1 ();

    switch (sval->get_op ())
      {
	case MULT_EXPR:
	  if (result_set.contains (arg0) && result_set.contains (arg1))
	    result_set.add (sval);
	  break;
	case PLUS_EXPR:
	case MINUS_EXPR:
	  if (result_set.contains (arg0) || result_set.contains (arg1))
	    result_set.add (sval);
	  break;
	default:
	  break;
      }
  }

  void visit_unmergeable_svalue (const unmergeable_svalue *sval) final override
  {
    if (result_set.contains (sval->get_arg ()))
      result_set.add (sval);
  }

  void visit_widening_svalue (const widening_svalue *sval) final override
  {
    const svalue *base = sval->get_base_svalue ();
    const svalue *iter = sval->get_iter_svalue ();

    if (result_set.contains (base) || result_set.contains (iter))
      result_set.add (sval);
  }

  void visit_initial_svalue (const initial_svalue *sval) final override
  {
    equiv_class_id id = equiv_class_id::null ();
    if (m_cm->get_equiv_class_by_svalue (sval, &id))
      {
	if (tree cst = id.get_obj (*m_cm).get_any_constant ())
	  check_constant (cst, sval);
      }
    else if (!m_cm->sval_constrained_p (sval))
      {
	result_set.add (sval);
      }
  }

  void
  visit_svalue_from_bit_vector (const svalue_from_bit_vector *sval)
    final override
  {
    equiv_class_id id = equiv_class_id::null ();
    if (m_cm->get_equiv_class_by_svalue (sval, &id))
      if (tree cst = id.get_obj (*m_cm).get_any_constant ())
	{
	  check_constant (cst, sval);
	  return;
	}

    tree type = sval->get_type ();
    if (type && INTEGRAL_TYPE_P (type))
      if (tree cst = m_cm->get_any_constant_for_bit_vector
		       (sval->get_bit_vector ()))
	check_constant (fold_convert (type, cst), sval);
  }

private:
  void check_constant (tree cst, const svalue *sval)
  {
    switch (TREE_CODE (cst))
      {
      default:
	/* Assume all unhandled operands are compatible.  */
	break;
      case INTEGER_CST:
	if (!capacity_compatible_with_type (cst, m_size_cst))
	  result_set.add (sval);
	break;
      }
  }

  tree m_size_cst;
  const svalue *m_root_sval;
  constraint_manager *m_cm;
  value_set result_set; /* Used as a mapping of svalue*->bool.  */
};

/* Return true if SIZE_CST is a power of 2, and we have
   CAPACITY_SVAL == ((X | (Y - 1) ) + 1), since it is then a multiple
   of SIZE_CST, as used by Linux kernel's round_up macro.  */

static bool
is_round_up (tree size_cst,
	     const svalue *capacity_sval)
{
  if (!integer_pow2p (size_cst))
    return false;
  const binop_svalue *binop_sval = capacity_sval->dyn_cast_binop_svalue ();
  if (!binop_sval)
    return false;
  if (binop_sval->get_op () != PLUS_EXPR)
    return false;
  tree rhs_cst = binop_sval->get_arg1 ()->maybe_get_constant ();
  if (!rhs_cst)
    return false;
  if (!integer_onep (rhs_cst))
    return false;

  /* We have CAPACITY_SVAL == (LHS + 1) for some LHS expression.  */

  const binop_svalue *lhs_binop_sval
    = binop_sval->get_arg0 ()->dyn_cast_binop_svalue ();
  if (!lhs_binop_sval)
    return false;
  if (lhs_binop_sval->get_op () != BIT_IOR_EXPR)
    return false;

  tree inner_rhs_cst = lhs_binop_sval->get_arg1 ()->maybe_get_constant ();
  if (!inner_rhs_cst)
    return false;

  if (wi::to_widest (inner_rhs_cst) + 1 != wi::to_widest (size_cst))
    return false;
  return true;
}

/* Return true if CAPACITY_SVAL is known to be a multiple of SIZE_CST.  */

static bool
is_multiple_p (tree size_cst,
	       const svalue *capacity_sval)
{
  if (const svalue *sval = capacity_sval->maybe_undo_cast ())
    return is_multiple_p (size_cst, sval);

  if (is_round_up (size_cst, capacity_sval))
    return true;

  return false;
}

/* Return true if we should emit a dubious_allocation_size warning
   on assigning a region of capacity CAPACITY_SVAL bytes to a pointer
   of type with size SIZE_CST, where CM expresses known constraints.  */

static bool
is_dubious_capacity (tree size_cst,
		     const svalue *capacity_sval,
		     constraint_manager *cm)
{
  if (is_multiple_p (size_cst, capacity_sval))
    return false;
  size_visitor v (size_cst, capacity_sval, cm);
  return v.is_dubious_capacity ();
}


/* Return true if a struct or union either uses the inheritance pattern,
   where the first field is a base struct, or the flexible array member
   pattern, where the last field is an array without a specified size.  */

static bool
struct_or_union_with_inheritance_p (tree struc)
{
  tree iter = TYPE_FIELDS (struc);
  if (iter == NULL_TREE)
	  return false;
  if (RECORD_OR_UNION_TYPE_P (TREE_TYPE (iter)))
	  return true;

  tree last_field;
  while (iter != NULL_TREE)
    {
      last_field = iter;
      iter = DECL_CHAIN (iter);
    }

  if (last_field != NULL_TREE
      && TREE_CODE (TREE_TYPE (last_field)) == ARRAY_TYPE)
	  return true;

  return false;
}

/* Return true if the lhs and rhs of an assignment have different types,
   ignoring qualifiers and typedefs.  */

static bool
is_any_cast_p (const gimple *stmt)
{
  if (const gassign *assign = dyn_cast <const gassign *> (stmt))
    return gimple_assign_cast_p (assign)
	   || !pending_diagnostic::same_tree_p (
		  TYPE_MAIN_VARIANT (TREE_TYPE (gimple_assign_lhs (assign))),
		  TYPE_MAIN_VARIANT (TREE_TYPE (gimple_assign_rhs1 (assign))));
  else if (const gcall *call = dyn_cast <const gcall *> (stmt))
    {
      tree lhs = gimple_call_lhs (call);
      return lhs != NULL_TREE && !pending_diagnostic::same_tree_p (
		  TYPE_MAIN_VARIANT (TREE_TYPE (lhs)),
		  TYPE_MAIN_VARIANT (gimple_call_return_type (call)));
    }

  return false;
}

/* On pointer assignments, check whether the buffer size of
   RHS_SVAL is compatible with the type of the LHS_REG.
   Use a non-null CTXT to report allocation size warnings.  */

void
region_model::check_region_size (const region *lhs_reg, const svalue *rhs_sval,
				 region_model_context *ctxt) const
{
  if (!ctxt || ctxt->get_stmt () == nullptr)
    return;
  /* Only report warnings on assignments that actually change the type.  */
  if (!is_any_cast_p (ctxt->get_stmt ()))
    return;

  tree pointer_type = lhs_reg->get_type ();
  if (pointer_type == NULL_TREE || !POINTER_TYPE_P (pointer_type))
    return;

  tree pointee_type = TREE_TYPE (pointer_type);
  /* Make sure that the type on the left-hand size actually has a size.  */
  if (pointee_type == NULL_TREE || VOID_TYPE_P (pointee_type)
      || TYPE_SIZE_UNIT (pointee_type) == NULL_TREE)
    return;

  /* Bail out early on function pointers.  */
  if (TREE_CODE (pointee_type) == FUNCTION_TYPE)
    return;

  /* Bail out early on pointers to structs where we can
     not deduce whether the buffer size is compatible.  */
  bool is_struct = RECORD_OR_UNION_TYPE_P (pointee_type);
  if (is_struct && struct_or_union_with_inheritance_p (pointee_type))
    return;

  tree pointee_size_tree = size_in_bytes (pointee_type);
  /* We give up if the type size is not known at compile-time or the
     type size is always compatible regardless of the buffer size.  */
  if (TREE_CODE (pointee_size_tree) != INTEGER_CST
      || integer_zerop (pointee_size_tree)
      || integer_onep (pointee_size_tree))
    return;

  const region *rhs_reg = deref_rvalue (rhs_sval, NULL_TREE, ctxt, false);
  const svalue *capacity = get_capacity (rhs_reg);
  switch (capacity->get_kind ())
    {
    case svalue_kind::SK_CONSTANT:
      {
	const constant_svalue *cst_cap_sval
	  = as_a <const constant_svalue *> (capacity);
	tree cst_cap = cst_cap_sval->get_constant ();
	if (TREE_CODE (cst_cap) == INTEGER_CST
	    && !capacity_compatible_with_type (cst_cap, pointee_size_tree,
					       is_struct))
	  ctxt->warn
	    (std::make_unique <dubious_allocation_size> (lhs_reg, rhs_reg,
							 capacity, cst_cap,
							 ctxt->get_stmt ()));
      }
      break;
    default:
      {
	if (!is_struct)
	  {
	    if (is_dubious_capacity (pointee_size_tree,
				     capacity,
				     m_constraints))
	      {
		tree expr = get_representative_tree (capacity);
		ctxt->warn
		  (std::make_unique <dubious_allocation_size> (lhs_reg,
							       rhs_reg,
							       capacity, expr,
							       ctxt->get_stmt ()));
	      }
	  }
      break;
      }
    }
}

/* Write BIT_VEC to the memory starting at MEM_OFFSET.
   If non-null, complain to CTXT about any problems that occur.  */

void
region_model::
write_to_memory_offset (const symbolic::memory_offset &mem_offset,
			const symbolic::bit_vector &bv,
			region_model_context *ctxt)
{
  symbolic::memory_range mem_range
    (mem_offset.get_cluster_region (),
     symbolic_bit_range (mem_offset.get_bit_offset (),
			 bv.get_size ()));
  const svalue *sval_hint = nullptr;
  if (auto *bv_sval = bv.dyn_cast_bit_vector_from_svalue ())
    sval_hint = &bv_sval->get_svalue ();
  if (check_memory_range_access (mem_range,
				 access_direction::write,
				 sval_hint,
				 ctxt))
    /* Bail out if any part of the access is invalid.  */
    return;
  m_store.set_bits (mem_range, bv,
		    ctxt ? ctxt->get_uncertainty () : nullptr,
		    *this);
}

/* Set the value of the region given by LHS_REG to the value given
   by RHS_SVAL.
   Use CTXT to report any warnings associated with writing to LHS_REG.  */

void
region_model::set_value (const region *lhs_reg, const svalue *rhs_sval,
			 region_model_context *ctxt)
{
  gcc_assert (lhs_reg);
  gcc_assert (rhs_sval);

  /* Setting the value of an empty region is a no-op.  */
  if (lhs_reg->empty_p (*m_mgr))
    return;

  check_region_size (lhs_reg, rhs_sval, ctxt);

  auto &bv_mgr = m_mgr->get_node_manager ().get_bit_vector_manager ();
  auto &bv = bv_mgr.get_bit_vector_from_svalue (*rhs_sval);

  symbolic::memory_offset mem_offset = lhs_reg->get_memory_offset (*m_mgr);
  write_to_memory_offset (mem_offset, bv, ctxt);
}

/* Set the value of the region given by LHS to the value given by RHS.  */

void
region_model::set_value (tree lhs, tree rhs, region_model_context *ctxt)
{
  const region *lhs_reg = get_lvalue (lhs, ctxt);
  const svalue *rhs_sval = get_rvalue (rhs, ctxt);
  gcc_assert (lhs_reg);
  gcc_assert (rhs_sval);
  set_value (lhs_reg, rhs_sval, ctxt);
}

/* Issue a note specifying that a particular function parameter is expected
   to be a valid null-terminated string.  */

static void
inform_about_expected_null_terminated_string_arg (const call_arg_details &ad)
{
  // TODO: ideally we'd underline the param here
  inform (DECL_SOURCE_LOCATION (ad.m_called_fndecl),
	  "argument %d of %qD must be a pointer to a null-terminated string",
	  ad.m_arg_idx + 1, ad.m_called_fndecl);
}

static tree
get_tree_for_byte_offset (tree ptr_expr, concrete_byte_offset byte_offset)
{
  gcc_assert (ptr_expr);
  tree ptype = build_pointer_type_for_mode (char_type_node, ptr_mode, true);
  return fold_build2
    (MEM_REF,
     char_type_node,
     ptr_expr,
     make_integer_cst_from_integer (ptype, byte_offset.get_integer (), true));
}

/* Simulate a series of reads of REG until we find a 0 byte
   (equivalent to calling strlen).

   Complain to CTXT and return NULL if:
   - the buffer pointed to isn't null-terminated
   - the buffer pointed to has any uninitialized bytes before any 0-terminator
   - any of the reads aren't within the bounds of the underlying base region

   Otherwise, return a svalue for the number of bytes read (strlen + 1),
   and, if OUT_BV is non-NULL, write to *OUT_BV with a bit_vector
   representing the content of REG up to and including the terminator.  */

const svalue *
region_model::
scan_for_null_terminator_1 (const region *reg,
			    tree expr,
			    const symbolic::bit_vector **out_bv,
			    region_model_context *ctxt) const
{
  logger *logger = ctxt ? ctxt->get_logger () : nullptr;

  auto sym_ptr = reg->get_pointer (*m_mgr);
  auto &bc = m_store.get_bit_contents (sym_ptr.get_cluster_region (),
				       get_baseline_state ());

  auto &bv_mgr = m_mgr->get_node_manager ().get_bit_vector_manager ();

  integer_with_unit<units::byte> conc_offset;
  if (!concrete_from_symbolic (sym_ptr.get_byte_offset (), &conc_offset))
    {
      if (out_bv)
	*out_bv = &bv_mgr.get_unknown_bits ();
      if (logger)
	logger->log ("offset is symbolic");
      return m_mgr->get_or_create_unknown_svalue (size_type_node);
    }
  string_scan scan = bc.scan_for_first_zero_byte (conc_offset);

  if (scan.m_state == string_scan::state::cannot_scan)
    {
      if (out_bv)
	*out_bv = &bv_mgr.get_unknown_bits ();
      return m_mgr->get_or_create_unknown_svalue (size_type_node);
    }

  auto &byte_mgr = m_mgr->get_node_manager ().get_scalars ().get_bytes ();

  /* If we ran into a problem, then don't trust the bit_vector or the
     bytes read: provide "unknown" for both.  */
  if (scan.m_state == string_scan::state::found_poison)
    {
      /* Simulate reading from the bad byte to trigger a warning,
	 then give up.  */
      symbolic::pointer bad_byte_ptr (sym_ptr.get_cluster_region (),
				      symbolic_from_concrete (scan.m_byte_offset,
							      byte_mgr));
      tree bad_byte_expr
	= (expr
	   ? get_tree_for_byte_offset (expr, scan.m_byte_offset)
	   : NULL_TREE);
      read_bytes (bad_byte_ptr,
		  bad_byte_expr,
		  byte_mgr.get_concrete (1_byte),
		  ctxt);
      if (out_bv)
	*out_bv = &bv_mgr.get_unknown_bits ();
      return m_mgr->get_or_create_unknown_svalue (size_type_node);
    }

  /* Simulate accessing the bytes read, which ought to trigger
     any warnings (out-of-bounds, uninit, etc).  */
  // number of bytes read == offset of last byte read + 1:
  concrete_byte_size num_bytes_read = scan.m_byte_offset + 1_byte - conc_offset;
  auto &bv = read_bytes (sym_ptr, expr,
			 byte_mgr.get_concrete (num_bytes_read),
			 ctxt);
  if (out_bv)
    *out_bv = &bv;

  return m_mgr->get_or_create_int_cst (size_type_node,
				       num_bytes_read.as_unsigned_long ());
}

/* Like region_model::scan_for_null_terminator_1, but add logging.  */

const svalue *
region_model::
scan_for_null_terminator (const region *reg,
			  tree expr,
			  const symbolic::bit_vector **out_bv,
			  region_model_context *ctxt) const
{
  logger *logger = ctxt ? ctxt->get_logger () : nullptr;
  LOG_SCOPE (logger);
  if (logger)
    {
      pretty_printer *pp = logger->get_printer ();
      logger->start_log_line ();
      logger->log_partial ("region: ");
      reg->dump_to_pp (pp, true);
      logger->end_log_line ();
    }
  if (out_bv)
    *out_bv = nullptr;
  const svalue *sval
    = scan_for_null_terminator_1 (reg, expr, out_bv, ctxt);
  if (sval && out_bv)
    gcc_assert (*out_bv);
  if (logger)
    {
      pretty_printer *pp = logger->get_printer ();
      logger->start_log_line ();
      logger->log_partial ("length result: ");
      if (sval)
	sval->dump_to_pp (pp, true);
      else
	pp_printf (pp, "NULL");
      logger->end_log_line ();
      if (out_bv)
	{
	  logger->start_log_line ();
	  logger->log_partial ("content result: ");
	  if (*out_bv)
	    (*out_bv)->dump_to_pp (pp);
	  else
	    pp_printf (pp, "NULL");
	  logger->end_log_line ();
	}
    }
  return sval;
}

/* Check that argument ARG_IDX (0-based) to the call described by CD
   is a pointer to a valid null-terminated string.

   Simulate scanning through the buffer, reading until we find a 0 byte
   (equivalent to calling strlen).

   Complain and return nullptr if:
   - the buffer pointed to isn't null-terminated
   - the buffer pointed to has any uninitialized bytes before any 0-terminator
   - any of the reads aren't within the bounds of the underlying base region

   Otherwise, return a svalue for strlen of the buffer (*not* including
   the null terminator).

   TODO: we should also complain if:
   - the pointer is NULL (or could be).  */

const svalue *
region_model::check_for_null_terminated_string_arg (const call_details &cd,
						    unsigned arg_idx) const
{
  return check_for_null_terminated_string_arg (cd,
					       arg_idx,
					       false, /* include_terminator */
					       nullptr); // out_sval
}


/* Check that argument ARG_IDX (0-based) to the call described by CD
   is a pointer to a valid null-terminated string.

   Simulate scanning through the buffer, reading until we find a 0 byte
   (equivalent to calling strlen).

   Complain and return nullptr if:
   - the buffer pointed to isn't null-terminated
   - the buffer pointed to has any uninitialized bytes before any 0-terminator
   - any of the reads aren't within the bounds of the underlying base region

   Otherwise, return a svalue.  This will be the number of bytes read
   (including the null terminator) if INCLUDE_TERMINATOR is true, or strlen
   of the buffer (not including the null terminator) if it is false.

   Also, when returning an svalue, if OUT_BV is non-nullptr, write to
   *OUT_BV with a bit_vector representing the content of the buffer up to
   and including the terminator.

   TODO: we should also complain if:
   - the pointer is NULL (or could be).  */

const svalue *
region_model::
check_for_null_terminated_string_arg (const call_details &cd,
				      unsigned arg_idx,
				      bool include_terminator,
				      const symbolic::bit_vector **out_bv)
  const
{
  class null_terminator_check_event : public custom_event
  {
  public:
    null_terminator_check_event (const event_loc_info &loc_info,
				 const call_arg_details &arg_details)
    : custom_event (loc_info),
      m_arg_details (arg_details)
    {
    }

    void print_desc (pretty_printer &pp) const final override
    {
      if (m_arg_details.m_arg_expr)
	pp_printf (&pp,
		   "while looking for null terminator"
		   " for argument %i (%qE) of %qD...",
		   m_arg_details.m_arg_idx + 1,
		   m_arg_details.m_arg_expr,
		   m_arg_details.m_called_fndecl);
      else
	pp_printf (&pp,
		   "while looking for null terminator"
		   " for argument %i of %qD...",
		   m_arg_details.m_arg_idx + 1,
		   m_arg_details.m_called_fndecl);
    }

  private:
    const call_arg_details m_arg_details;
  };

  class null_terminator_check_decl_note
    : public pending_note_subclass<null_terminator_check_decl_note>
  {
  public:
    null_terminator_check_decl_note (const call_arg_details &arg_details)
    : m_arg_details (arg_details)
    {
    }

    const char *get_kind () const final override
    {
      return "null_terminator_check_decl_note";
    }

    void emit () const final override
    {
      inform_about_expected_null_terminated_string_arg (m_arg_details);
    }

    bool operator== (const null_terminator_check_decl_note &other) const
    {
      return m_arg_details == other.m_arg_details;
    }

  private:
    const call_arg_details m_arg_details;
  };

  /* Subclass of decorated_region_model_context that
     adds the above event and note to any saved diagnostics.  */
  class annotating_ctxt : public annotating_context
  {
  public:
    annotating_ctxt (const call_details &cd,
		     unsigned arg_idx)
    : annotating_context (cd.get_ctxt ()),
      m_cd (cd),
      m_arg_idx (arg_idx)
    {
    }
    void add_annotations () final override
    {
      call_arg_details arg_details (m_cd, m_arg_idx);
      event_loc_info loc_info (m_cd.get_location (),
			       m_cd.get_model ()->get_current_function ()->decl,
			       m_cd.get_model ()->get_stack_depth ());

      add_event
	(std::make_unique<null_terminator_check_event> (loc_info,
							arg_details));
      add_note
	(std::make_unique <null_terminator_check_decl_note> (arg_details));
    }
  private:
    const call_details &m_cd;
    unsigned m_arg_idx;
  };

  /* Use this ctxt below so that any diagnostics that get added
     get annotated.  */
  annotating_ctxt my_ctxt (cd, arg_idx);

  const svalue *arg_sval = cd.get_arg_svalue (arg_idx);
  const region *buf_reg
    = deref_rvalue (arg_sval, cd.get_arg_tree (arg_idx), &my_ctxt);

  if (const svalue *num_bytes_read_sval
      = scan_for_null_terminator (buf_reg,
				  cd.get_arg_tree (arg_idx),
				  out_bv,
				  &my_ctxt))
    {
      if (out_bv)
	gcc_assert (*out_bv);
      if (include_terminator)
	return num_bytes_read_sval;
      else
	{
	  /* strlen is (bytes_read - 1).  */
	  const svalue *one = m_mgr->get_or_create_int_cst (size_type_node, 1);
	  return m_mgr->get_or_create_binop (size_type_node,
					     MINUS_EXPR,
					     num_bytes_read_sval,
					     one);
	}
    }
  else
    return nullptr;
}

/* Remove all bindings overlapping REG within the store.  */

void
region_model::clobber_region (const region *reg)
{
  m_store.clobber_region (reg, get_baseline_state (), *m_mgr);
}

/* Remove any bindings for CLUSTER_REG within the store.  */

void
region_model::purge_cluster_region (const cluster_region &cluster_reg)
{
  m_store.purge_cluster_region (cluster_reg);
}

/* Zero-fill REG.
   Use CTXT to report any warnings associated with the write
   (e.g. out-of-bounds).  */

void
region_model::zero_fill_region (const region *reg,
				region_model_context *ctxt)
{
  auto mem_range = reg->get_memory_range (*m_mgr);
  if (mem_range.get_size ().is_zero_p ())
    return;
  auto &bv_mgr = m_mgr->get_node_manager ().get_bit_vector_manager ();
  auto &all_zeros = bv_mgr.get_all_zeros (mem_range.get_size ());
  write_to_memory_offset
    (symbolic::memory_offset (mem_range.get_cluster_region (),
			      mem_range.get_start_offset ()),
     all_zeros,
     ctxt);
}

/* Copy BYTES to DEST_SYM_PTR.
   Use CTXT to report any warnings associated with the copy
   (e.g. out-of-bounds writes).  */

void
region_model::write_bytes (symbolic::pointer dest_sym_ptr,
			   const symbolic::bit_vector &bytes,
			   region_model_context *ctxt)
{
  symbolic::memory_offset mem_offset (dest_sym_ptr.get_cluster_region (),
				      bits_from_bytes (dest_sym_ptr.get_byte_offset ()));
  write_to_memory_offset (mem_offset, bytes, ctxt);
}

/* Read NUM_BYTES bytes from SRC_SYM_PTR.
   Use CTXT to report any warnings associated with the copy
   (e.g. out-of-bounds reads, copying of uninitialized values, etc).  */

const symbolic::bit_vector &
region_model::read_bytes (symbolic::pointer src_sym_ptr,
			  tree src_ptr_expr,
			  const symbolic_byte_size &num_bytes,
			  region_model_context *ctxt) const
{
  auto &bv_mgr = m_mgr->get_node_manager ().get_bit_vector_manager ();
  if (auto *from_val = num_bytes.dyn_cast_scalar_from_svalue ())
    {
      if (from_val->get_svalue ().get_kind () == SK_UNKNOWN)
	return bv_mgr.get_unknown_bytes (num_bytes);
    }
  symbolic::memory_range src_mem_range (src_sym_ptr, num_bytes);
  auto &bytes = get_store_bits (src_mem_range, ctxt);
  check_bytes_for_poison (bytes, src_sym_ptr, src_ptr_expr, ctxt);
  return bytes;
}

/* Copy NUM_BYTES_SVAL bytes from SRC_REG to DEST_REG.
   Use CTXT to report any warnings associated with the copy
   (e.g. out-of-bounds reads/writes, copying of uninitialized values,
   etc).  */

void
region_model::copy_bytes (symbolic::pointer dest_sym_ptr,
			  symbolic::pointer src_sym_ptr,
			  tree src_ptr_expr,
			  const symbolic_byte_size &num_bytes,
			  region_model_context *ctxt)
{
  if (num_bytes.is_zero_p ())
    return;
  auto &bytes = read_bytes (src_sym_ptr, src_ptr_expr, num_bytes, ctxt);
  write_bytes (dest_sym_ptr, bytes, ctxt);
}

/* Mark REG as having unknown content.  */

void
region_model::mark_region_as_unknown (const region *reg,
				      uncertainty_t *uncertainty)
{
  m_store.mark_region_as_unknown (reg, uncertainty, *this);
}

/* Conjure a new new bit_contents for the effect of STMT on CLUSTER_REG
   and update the region in the store accordingly.  */

void
region_model::mark_region_as_conjured (const cluster_region &cluster_reg,
				       const gimple &stmt,
				       region_model_context *ctxt)
{
  m_store.mark_region_as_conjured (cluster_reg,
				   get_baseline_state (),
				   stmt,
				   conjured_purge (this, ctxt));
}

bool
equal_bit_vectors_p (const svalue &lhs,
		     const svalue &rhs,
		     const region_model_manager &rmm)
{
  auto &bv_mgr = rmm.get_node_manager ().get_bit_vector_manager ();
  auto &lhs_bv = bv_mgr.get_bit_vector_from_svalue (lhs);
  auto &rhs_bv = bv_mgr.get_bit_vector_from_svalue (rhs);

  // TODO: not necessarily true e.g. if contains unknown bits
  return &lhs_bv == &rhs_bv;
}

const svalue *
region_model::canonicalize_svalue_for_constraint (const svalue *sval) const
{
  /* Unwrap any unmergeable values.  */
  sval = sval->unwrap_any_unmergeable ();

  // Canonicalize pointers involved in constraints to use (void *)
  if (sval->get_type () && POINTER_TYPE_P (sval->get_type ()))
    sval = get_manager ()->get_or_create_cast (ptr_type_node, sval);
  if (auto *sym_ptr = sval->maybe_get_symbolic_pointer ())
    sval = get_manager ()->get_ptr_svalue (ptr_type_node, *sym_ptr);

  return sval;
}

/* Predicate for guarding against infinite recursion in eval_condition,
   preventing a case where we cycle between canonicalization that adds
   a cast and folding that tries to remove the cast.  */

bool
region_model::
can_recurse_eval_condition_p (const unaryop_svalue *unary_op) const
{
  return (canonicalize_svalue_for_constraint (unary_op->get_arg ())
	  != unary_op);
}

/* Determine what is known about the condition "LHS_SVAL OP RHS_SVAL" within
   this model.  */

tristate
region_model::eval_condition (const svalue *lhs,
			       enum tree_code op,
			       const svalue *rhs) const
{
  gcc_assert (lhs);
  gcc_assert (rhs);

  /* For now, make no attempt to capture constraints on floating-point
     values.  */
  if ((lhs->get_type () && FLOAT_TYPE_P (lhs->get_type ()))
      || (rhs->get_type () && FLOAT_TYPE_P (rhs->get_type ())))
    return tristate::unknown ();

  /* See what we know based on the values.  */

  lhs = canonicalize_svalue_for_constraint (lhs);
  rhs = canonicalize_svalue_for_constraint (rhs);

  if (lhs == rhs
      || equal_bit_vectors_p (*lhs, *rhs, *get_manager ()))
    {
      /* If we have the same svalue, then we have equality
	 (apart from NaN-handling).
	 TODO: should this definitely be the case for poisoned values?  */
      /* Poisoned and unknown values are "unknowable".  */
      if (lhs->get_kind () == SK_POISONED
	  || lhs->get_kind () == SK_UNKNOWN)
	return tristate::TS_UNKNOWN;

      switch (op)
	{
	case EQ_EXPR:
	case GE_EXPR:
	case LE_EXPR:
	  return tristate::TS_TRUE;

	case NE_EXPR:
	case GT_EXPR:
	case LT_EXPR:
	  return tristate::TS_FALSE;

	default:
	  /* For other ops, use the logic below.  */
	  break;
	}
    }

  /* If we have a pair of pointer_svalues, compare them.  */
  if (auto *lhs_sym_ptr = lhs->maybe_get_symbolic_pointer ())
    if (auto *rhs_sym_ptr = rhs->maybe_get_symbolic_pointer ())
      {
	tristate res = symbolic::pointer::eval_condition (*lhs_sym_ptr,
							  op,
							  *rhs_sym_ptr,
							  *this);
	if (res.is_known ())
	  return res;
	/* Otherwise, only known through constraints.  */
      }

  if (const constant_svalue *cst_lhs = lhs->dyn_cast_constant_svalue ())
    {
      /* If we have a pair of constants, compare them.  */
      if (const constant_svalue *cst_rhs = rhs->dyn_cast_constant_svalue ())
	return constant_svalue::eval_condition (cst_lhs, op, cst_rhs);
      else
	{
	  /* When we have one constant, put it on the RHS.  */
	  std::swap (lhs, rhs);
	  op = swap_tree_comparison (op);
	}
    }
  gcc_assert (lhs->get_kind () != SK_CONSTANT);

  /* Handle comparison against zero.  */
  if (const constant_svalue *cst_rhs = rhs->dyn_cast_constant_svalue ())
    if (zerop (cst_rhs->get_constant ()))
      {
	if (const pointer_svalue *ptr = lhs->dyn_cast_pointer_svalue ())
	  {
	    if (ptr->non_null_p ())
	      {
		switch (op)
		  {
		  default:
		    gcc_unreachable ();

		  case EQ_EXPR:
		  case GE_EXPR:
		  case LE_EXPR:
		    return tristate::TS_FALSE;

		  case NE_EXPR:
		  case GT_EXPR:
		  case LT_EXPR:
		    return tristate::TS_TRUE;
		  }
	      }
	  }
	else if (const binop_svalue *binop = lhs->dyn_cast_binop_svalue ())
	  {
	    /* Treat offsets from a non-NULL pointer as being non-NULL.  This
	       isn't strictly true, in that eventually ptr++ will wrap
	       around and be NULL, but it won't occur in practise and thus
	       can be used to suppress effectively false positives that we
	       shouldn't warn for.  */
	    if (binop->get_op () == POINTER_PLUS_EXPR)
	      {
		tristate lhs_ts = eval_condition (binop->get_arg0 (), op, rhs);
		if (lhs_ts.is_known ())
		  return lhs_ts;
	      }
	  }
	else if (const unaryop_svalue *unaryop
		   = lhs->dyn_cast_unaryop_svalue ())
	  {
	    if (unaryop->get_op () == NEGATE_EXPR)
	      {
		/* e.g. "-X <= 0" is equivalent to X >= 0".  */
		tristate lhs_ts = eval_condition (unaryop->get_arg (),
						  swap_tree_comparison (op),
						  rhs);
		if (lhs_ts.is_known ())
		  return lhs_ts;
	      }
	  }
      }

  /* Handle rejection of equality for comparisons of the initial values of
     "external" values (such as params) with the address of locals.  */
  if (const initial_svalue *init_lhs = lhs->dyn_cast_initial_svalue ())
    if (auto *sym_ptr = rhs->maybe_get_symbolic_pointer ())
      {
	tristate res = compare_initial_and_pointer (init_lhs, *sym_ptr);
	if (res.is_known ())
	  return res;
      }
  if (const initial_svalue *init_rhs = rhs->dyn_cast_initial_svalue ())
    if (auto *sym_ptr = lhs->maybe_get_symbolic_pointer ())
      {
	tristate res = compare_initial_and_pointer (init_rhs, *sym_ptr);
	if (res.is_known ())
	  return res;
      }

  if (const widening_svalue *widen_lhs = lhs->dyn_cast_widening_svalue ())
    if (tree rhs_cst = rhs->maybe_get_constant ())
      {
	tristate res = widen_lhs->eval_condition_without_cm (op, rhs_cst);
	if (res.is_known ())
	  return res;
      }

  /* Handle comparisons between two svalues with more than one operand.  */
  if (const binop_svalue *binop = lhs->dyn_cast_binop_svalue ())
    {
      switch (op)
	{
	default:
	  break;
	case EQ_EXPR:
	  {
	    /* TODO: binops can be equal even if they are not structurally
		     equal in case of commutative operators.  */
	    tristate res = structural_equality (lhs, rhs);
	    if (res.is_true ())
	      return res;
	  }
	  break;
	case LE_EXPR:
	  {
	    tristate res = structural_equality (lhs, rhs);
	    if (res.is_true ())
	      return res;
	  }
	  break;
	case GE_EXPR:
	  {
	    tristate res = structural_equality (lhs, rhs);
	    if (res.is_true ())
	      return res;
	    res = symbolic_greater_than (binop, rhs);
	    if (res.is_true ())
	      return res;
	  }
	  break;
	case GT_EXPR:
	  {
	    tristate res = symbolic_greater_than (binop, rhs);
	    if (res.is_true ())
	      return res;
	  }
	  break;
	}
    }

  /* Try range_op, but avoid cases where we have been sloppy about types.  */
  if (lhs->get_type ()
      && rhs->get_type ()
      && range_compatible_p (lhs->get_type (), rhs->get_type ()))
    {
      value_range lhs_vr, rhs_vr;
      if (lhs->maybe_get_value_range (lhs_vr))
	if (rhs->maybe_get_value_range (rhs_vr))
	  {
	    range_op_handler handler (op);
	    if (handler)
	      {
		int_range_max out;
		if (handler.fold_range (out, boolean_type_node, lhs_vr, rhs_vr))
		  {
		    if (out.zero_p ())
		      return tristate::TS_FALSE;
		    if (!out.contains_zero_p ())
		      return tristate::TS_TRUE;
		  }
	      }
	  }
    }

  /* Attempt to unwrap cast if there is one, and the types match.
     Don't do it if the cast is due to the canonicalization above.  */
  tree lhs_type = lhs->get_type ();
  tree rhs_type = rhs->get_type ();
  if (lhs_type && rhs_type)
  {
    const bool types_match_p = types_compatible_p (lhs_type, rhs_type);
    const unaryop_svalue *lhs_un_op = dyn_cast <const unaryop_svalue *> (lhs);
    const unaryop_svalue *rhs_un_op = dyn_cast <const unaryop_svalue *> (rhs);
    if (lhs_un_op && CONVERT_EXPR_CODE_P (lhs_un_op->get_op ())
	&& rhs_un_op && CONVERT_EXPR_CODE_P (rhs_un_op->get_op ())
	&& types_match_p
	&& (can_recurse_eval_condition_p (lhs_un_op)
	    || can_recurse_eval_condition_p (rhs_un_op)))
      {
	tristate res = eval_condition (lhs_un_op->get_arg (),
				       op,
				       rhs_un_op->get_arg ());
	if (res.is_known ())
	  return res;
      }
    else if (lhs_un_op && CONVERT_EXPR_CODE_P (lhs_un_op->get_op ())
	     && types_match_p
	     && can_recurse_eval_condition_p (lhs_un_op))
      {
	tristate res = eval_condition (lhs_un_op->get_arg (), op, rhs);
	if (res.is_known ())
	  return res;
      }
    else if (rhs_un_op && CONVERT_EXPR_CODE_P (rhs_un_op->get_op ())
	     && types_match_p
	     && can_recurse_eval_condition_p (rhs_un_op))
      {
	tristate res = eval_condition (lhs, op, rhs_un_op->get_arg ());
	if (res.is_known ())
	  return res;
      }
  }

  /* Otherwise, try constraints.
     Cast to const to ensure we don't change the constraint_manager as we
     do this (e.g. by creating equivalence classes).  */
  const constraint_manager *constraints = m_constraints;
  return constraints->eval_condition (lhs, op, rhs);
}

/* Subroutine of region_model::eval_condition, for rejecting
   equality of INIT_VAL(PARM) with &LOCAL.  */

tristate
region_model::compare_initial_and_pointer (const initial_svalue *init,
					   const symbolic::pointer &ptr) const
{
  /* If we have a pointer to something within a stack frame, it can't be the
     initial value of a param.  */
  if (ptr.get_cluster_region ().maybe_get_frame_region ())
    if (init->initial_value_of_param_p ())
      return tristate::TS_FALSE;

  return tristate::TS_UNKNOWN;
}

/* Return true if SVAL is definitely positive.  */

static bool
is_positive_svalue (const svalue *sval)
{
  if (tree cst = sval->maybe_get_constant ())
    return !zerop (cst) && get_range_pos_neg (cst) == 1;
  tree type = sval->get_type ();
  if (!type)
    return false;
  /* Consider a binary operation size_t + int.  The analyzer wraps the int in
     an unaryop_svalue, converting it to a size_t, but in the dynamic execution
     the result is smaller than the first operand.  Thus, we have to look if
     the argument of the unaryop_svalue is also positive.  */
  if (const unaryop_svalue *un_op = dyn_cast <const unaryop_svalue *> (sval))
    return CONVERT_EXPR_CODE_P (un_op->get_op ()) && TYPE_UNSIGNED (type)
	   && is_positive_svalue (un_op->get_arg ());

  if (const binop_svalue *bin_op = dyn_cast <const binop_svalue *> (sval))
    if (bin_op->get_op () == MULT_EXPR)
      /* (definitely +ve * definitely +ve) == definitely +ve.  */
      return (is_positive_svalue (bin_op->get_arg0 ())
	      && is_positive_svalue (bin_op->get_arg1 ()));

  return TYPE_UNSIGNED (type);
}

/* Return true if A is definitely larger than B.

   Limitation: does not account for integer overflows and does not try to
	       return false, so it can not be used negated.  */

tristate
region_model::symbolic_greater_than (const binop_svalue *bin_a,
				     const svalue *b) const
{
  if (bin_a->get_op () == PLUS_EXPR || bin_a->get_op () == MULT_EXPR)
    {
      /* Eliminate the right-hand side of both svalues.  */
      if (const binop_svalue *bin_b = dyn_cast <const binop_svalue *> (b))
	if (bin_a->get_op () == bin_b->get_op ()
	    && eval_condition (bin_a->get_arg1 (),
			       GT_EXPR,
			       bin_b->get_arg1 ()).is_true ()
	    && eval_condition (bin_a->get_arg0 (),
			       GE_EXPR,
			       bin_b->get_arg0 ()).is_true ())
	  return tristate (tristate::TS_TRUE);

      /* Otherwise, try to remove a positive offset or factor from BIN_A.  */
      if (is_positive_svalue (bin_a->get_arg1 ())
	  && eval_condition (bin_a->get_arg0 (),
			     GE_EXPR, b).is_true ())
	  return tristate (tristate::TS_TRUE);
    }
  return tristate::unknown ();
}

/* Return true if A and B are equal structurally.

   Structural equality means that A and B are equal if the svalues A and B have
   the same nodes at the same positions in the tree and the leafs are equal.
   Equality for conjured_svalues and initial_svalues is determined by comparing
   the pointers while constants are compared by value.  That behavior is useful
   to check for binaryop_svlaues that evaluate to the same concrete value but
   might use one operand with a different type but the same constant value.

   For example,
     binop_svalue (mult_expr,
       initial_svalue (‘size_t’, decl_region (..., 'some_var')),
       constant_svalue (‘size_t’, 4))
   and
     binop_svalue (mult_expr,
       initial_svalue (‘size_t’, decl_region (..., 'some_var'),
       constant_svalue (‘sizetype’, 4))
   are structurally equal.  A concrete C code example, where this occurs, can
   be found in test7 of out-of-bounds-5.c.  */

tristate
region_model::structural_equality (const svalue *a, const svalue *b) const
{
  /* If A and B are referentially equal, they are also structurally equal.  */
  if (a == b)
    return tristate (tristate::TS_TRUE);

  switch (a->get_kind ())
    {
    default:
      return tristate::unknown ();
    /* SK_CONJURED and SK_INITIAL are already handled
       by the referential equality above.  */
    case SK_CONSTANT:
      {
	tree a_cst = a->maybe_get_constant ();
	tree b_cst = b->maybe_get_constant ();
	if (a_cst && b_cst)
	  return tristate (tree_int_cst_equal (a_cst, b_cst));
      }
      return tristate (tristate::TS_FALSE);
    case SK_UNARYOP:
      {
	const unaryop_svalue *un_a = as_a <const unaryop_svalue *> (a);
	if (const unaryop_svalue *un_b = dyn_cast <const unaryop_svalue *> (b))
	  return tristate (pending_diagnostic::same_tree_p (un_a->get_type (),
							    un_b->get_type ())
			   && un_a->get_op () == un_b->get_op ()
			   && structural_equality (un_a->get_arg (),
						   un_b->get_arg ()));
      }
      return tristate (tristate::TS_FALSE);
    case SK_BINOP:
      {
	const binop_svalue *bin_a = as_a <const binop_svalue *> (a);
	if (const binop_svalue *bin_b = dyn_cast <const binop_svalue *> (b))
	  return tristate (bin_a->get_op () == bin_b->get_op ()
			   && structural_equality (bin_a->get_arg0 (),
						   bin_b->get_arg0 ())
			   && structural_equality (bin_a->get_arg1 (),
						   bin_b->get_arg1 ()));
      }
      return tristate (tristate::TS_FALSE);
    }
}

/* Handle various constraints of the form:
     LHS: ((bool)INNER_LHS INNER_OP INNER_RHS))
     OP : == or !=
     RHS: zero
   and (with a cast):
     LHS: CAST([long]int, ((bool)INNER_LHS INNER_OP INNER_RHS))
     OP : == or !=
     RHS: zero
   by adding constraints for INNER_LHS INNEROP INNER_RHS.

   Return true if this function can fully handle the constraint; if
   so, add the implied constraint(s) and write true to *OUT if they
   are consistent with existing constraints, or write false to *OUT
   if they contradicts existing constraints.

   Return false for cases that this function doeesn't know how to handle.

   For example, if we're checking a stored conditional, we'll have
   something like:
     LHS: CAST(long int, (&HEAP_ALLOCATED_REGION(8)!=(int *)0B))
     OP : NE_EXPR
     RHS: zero
   which this function can turn into an add_constraint of:
     (&HEAP_ALLOCATED_REGION(8) != (int *)0B)

   Similarly, optimized && and || conditionals lead to e.g.
     if (p && q)
   becoming gimple like this:
     _1 = p_6 == 0B;
     _2 = q_8 == 0B
     _3 = _1 | _2
   On the "_3 is false" branch we can have constraints of the form:
     ((&HEAP_ALLOCATED_REGION(8)!=(int *)0B)
      | (&HEAP_ALLOCATED_REGION(10)!=(int *)0B))
     == 0
   which implies that both _1 and _2 are false,
   which this function can turn into a pair of add_constraints of
     (&HEAP_ALLOCATED_REGION(8)!=(int *)0B)
   and:
     (&HEAP_ALLOCATED_REGION(10)!=(int *)0B).  */

bool
region_model::add_constraints_from_binop (const svalue *outer_lhs,
					  enum tree_code outer_op,
					  const svalue *outer_rhs,
					  bool *out,
					  region_model_context *ctxt)
{
  while (const svalue *cast = outer_lhs->maybe_undo_cast ())
    outer_lhs = cast;
  const binop_svalue *binop_sval = outer_lhs->dyn_cast_binop_svalue ();
  if (!binop_sval)
    return false;
  if (!outer_rhs->all_zeroes_p ())
    return false;

  const svalue *inner_lhs = binop_sval->get_arg0 ();
  enum tree_code inner_op = binop_sval->get_op ();
  const svalue *inner_rhs = binop_sval->get_arg1 ();

  if (outer_op != NE_EXPR && outer_op != EQ_EXPR)
    return false;

  /* We have either
     - "OUTER_LHS != false" (i.e. OUTER is true), or
     - "OUTER_LHS == false" (i.e. OUTER is false).  */
  bool is_true = outer_op == NE_EXPR;

  switch (inner_op)
    {
    default:
      return false;

    case EQ_EXPR:
    case NE_EXPR:
    case GE_EXPR:
    case GT_EXPR:
    case LE_EXPR:
    case LT_EXPR:
      {
	/* ...and "(inner_lhs OP inner_rhs) == 0"
	   then (inner_lhs OP inner_rhs) must have the same
	   logical value as LHS.  */
	if (!is_true)
	  inner_op = invert_tree_comparison (inner_op, false /* honor_nans */);
	*out = add_constraint (inner_lhs, inner_op, inner_rhs, ctxt);
	return true;
      }
      break;

    case BIT_AND_EXPR:
      if (is_true)
	{
	  /* ...and "(inner_lhs & inner_rhs) != 0"
	     then both inner_lhs and inner_rhs must be true.  */
	  const svalue *false_sval
	    = m_mgr->get_or_create_constant_svalue (boolean_false_node);
	  bool sat1 = add_constraint (inner_lhs, NE_EXPR, false_sval, ctxt);
	  bool sat2 = add_constraint (inner_rhs, NE_EXPR, false_sval, ctxt);
	  *out = sat1 && sat2;
	  return true;
	}
      return false;

    case BIT_IOR_EXPR:
      if (!is_true)
	{
	  /* ...and "(inner_lhs | inner_rhs) == 0"
	     i.e. "(inner_lhs | inner_rhs)" is false
	     then both inner_lhs and inner_rhs must be false.  */
	  const svalue *false_sval
	    = m_mgr->get_or_create_constant_svalue (boolean_false_node);
	  bool sat1 = add_constraint (inner_lhs, EQ_EXPR, false_sval, ctxt);
	  bool sat2 = add_constraint (inner_rhs, EQ_EXPR, false_sval, ctxt);
	  *out = sat1 && sat2;
	  return true;
	}
      return false;
    }
}

/* Attempt to add the constraint "LHS OP RHS" to this region_model.
   If it is consistent with existing constraints, add it, and return true.
   Return false if it contradicts existing constraints.
   Use CTXT for reporting any diagnostics associated with the accesses.  */

bool
region_model::add_constraint (tree lhs, enum tree_code op, tree rhs,
			      region_model_context *ctxt)
{
  /* For now, make no attempt to capture constraints on floating-point
     values.  */
  if (FLOAT_TYPE_P (TREE_TYPE (lhs)) || FLOAT_TYPE_P (TREE_TYPE (rhs)))
    return true;

  const svalue *lhs_sval = get_rvalue (lhs, ctxt);
  const svalue *rhs_sval = get_rvalue (rhs, ctxt);

  return add_constraint (lhs_sval, op, rhs_sval, ctxt);
}

static bool
unusable_in_infinite_loop_constraint_p (const svalue *sval)
{
  if (sval->get_kind () == SK_WIDENING)
    return true;
  return false;
}

/* Attempt to add the constraint "LHS OP RHS" to this region_model.
   If it is consistent with existing constraints, add it, and return true.
   Return false if it contradicts existing constraints.
   Use CTXT for reporting any diagnostics associated with the accesses.  */

bool
region_model::add_constraint (const svalue *lhs,
			      enum tree_code op,
			      const svalue *rhs,
			      region_model_context *ctxt)
{
  const bool checking_for_infinite_loop
    = ctxt ? ctxt->checking_for_infinite_loop_p () : false;

  if (checking_for_infinite_loop)
    {
      if (unusable_in_infinite_loop_constraint_p (lhs)
	  || unusable_in_infinite_loop_constraint_p (rhs))
	{
	  gcc_assert (ctxt);
	  ctxt->on_unusable_in_infinite_loop ();
	  return false;
	}
    }

  lhs = canonicalize_svalue_for_constraint (lhs);
  rhs = canonicalize_svalue_for_constraint (rhs);

  tristate t_cond = eval_condition (lhs, op, rhs);

  /* If we already have the condition, do nothing.  */
  if (t_cond.is_true ())
    return true;

  /* Reject a constraint that would contradict existing knowledge, as
     unsatisfiable.  */
  if (t_cond.is_false ())
    return false;

  if (checking_for_infinite_loop)
    {
      /* Here, we don't have a definite true/false value, so bail out
	 when checking for infinite loops.  */
      gcc_assert (ctxt);
      ctxt->on_unusable_in_infinite_loop ();
      return false;
    }

  bool out;
  if (add_constraints_from_binop (lhs, op, rhs, &out, ctxt))
    return out;

  /* Attempt to store the constraint.  */
  if (!m_constraints->add_constraint (lhs, op, rhs))
    return false;

  /* Notify the context, if any.  This exists so that the state machines
     in a program_state can be notified about the condition, and so can
     set sm-state for e.g. unchecked->checked, both for cfg-edges, and
     when synthesizing constraints as above.  */
  if (ctxt)
    ctxt->on_condition (lhs, op, rhs);

  /* If we have &REGION == NULL, then drop dynamic extents for REGION (for
     the case where REGION is heap-allocated and thus could be NULL).  */
  if (tree rhs_cst = rhs->maybe_get_constant ())
    if (op == EQ_EXPR && zerop (rhs_cst))
      if (auto *sym_ptr = lhs->maybe_get_symbolic_pointer ())
	unset_dynamic_extents (&sym_ptr->get_cluster_region ());

  return true;
}

/* As above, but when returning false, if OUT is non-NULL, write a
   new rejected_constraint to *OUT.  */

bool
region_model::add_constraint (tree lhs, enum tree_code op, tree rhs,
			      region_model_context *ctxt,
			      std::unique_ptr<rejected_constraint> *out)
{
  bool sat = add_constraint (lhs, op, rhs, ctxt);
  if (!sat && out)
    {
      const svalue *lhs_sval = get_rvalue (lhs, nullptr);
      const svalue *rhs_sval = get_rvalue (rhs, nullptr);
      *out = std::make_unique <rejected_op_constraint> (*this,
							lhs_sval, op, rhs_sval);
    }
  return sat;
}

/* Determine what is known about the condition "LHS OP RHS" within
   this model.
   Use CTXT for reporting any diagnostics associated with the accesses.  */

tristate
region_model::eval_condition (tree lhs,
			      enum tree_code op,
			      tree rhs,
			      region_model_context *ctxt) const
{
  /* For now, make no attempt to model constraints on floating-point
     values.  */
  if (FLOAT_TYPE_P (TREE_TYPE (lhs)) || FLOAT_TYPE_P (TREE_TYPE (rhs)))
    return tristate::unknown ();

  return eval_condition (get_rvalue (lhs, ctxt), op, get_rvalue (rhs, ctxt));
}

/* Convert EXPR to ORIG_TYPE.

   If EXPR is of RECORD_TYPE, then detect the case where the initial field
   is of ORIG_TYPE (or we have a chain of such initial fields ending in
   ORIG_TYPE), and return a COMPONENT_REF accessing the field.

   Otherwise, return a NOP_EXPR for a cast.  */

static tree
convert_to_type (tree orig_type, tree expr)
{
  for (tree iter_expr = expr;
       TREE_CODE (TREE_TYPE (iter_expr)) == RECORD_TYPE;
       )
    {
      tree initial_field = TYPE_FIELDS (TREE_TYPE (iter_expr));
      iter_expr = build3 (COMPONENT_REF,
			  TREE_TYPE (initial_field),
			  iter_expr, initial_field, NULL_TREE);
      if (types_compatible_p (TREE_TYPE (iter_expr), orig_type))
	return iter_expr;
    }
  return build1 (NOP_EXPR, orig_type, expr);
}

/* Implementation of region_model::get_representative_path_var.
   Attempt to return a path_var that represents SVAL, or return NULL_TREE.
   Use VISITED to prevent infinite mutual recursion with the overload for
   regions.  */

path_var
region_model::get_representative_path_var_1 (const svalue *sval,
					     value_set *visited,
					     logger *logger) const
{
  gcc_assert (sval);

  /* Prevent infinite recursion.  */
  if (visited->contains (sval))
    {
      if (sval->get_kind () == SK_CONSTANT)
	return path_var (sval->maybe_get_constant (), 0);
      else
	return path_var (NULL_TREE, 0);
    }
  visited->add (sval);

  /* Gather candidates.  */
  auto_vec<path_var> pvs;

  /* Consider casts.  */
  if (const svalue *cast_sval = sval->maybe_undo_cast ())
    {
      path_var result = get_representative_path_var (cast_sval, visited,
						     logger);
      tree orig_type = sval->get_type ();
      /* If necessary, wrap the result in a cast, or in a field lookup.  */
      if (result.m_tree && orig_type)
	result.m_tree = convert_to_type (orig_type, result.m_tree);
      if (result)
	pvs.safe_push (result);
    }

  m_store.get_representative_path_vars (this, visited, sval, logger, &pvs);

  if (tree cst = sval->maybe_get_constant ())
    pvs.safe_push (path_var (cst, 0));

  /* Handle string literals and various other pointers.  */
  if (auto *sym_ptr = sval->maybe_get_symbolic_pointer ())
    if (sym_ptr->zero_offset_p ())
      {
	auto &reg = sym_ptr->get_cluster_region ();
	if (path_var pv = get_representative_path_var (&reg, visited, logger))
	  pvs.safe_push (path_var (build1 (ADDR_EXPR,
					   sval->get_type (),
					   pv.m_tree),
				   pv.m_stack_depth));
      }


  /* Handle binops.  */
  if (const binop_svalue *binop_sval = sval->dyn_cast_binop_svalue ())
    if (path_var lhs_pv
	= get_representative_path_var (binop_sval->get_arg0 (), visited,
				       logger))
      if (path_var rhs_pv
	  = get_representative_path_var (binop_sval->get_arg1 (), visited,
					 logger))
	pvs.safe_push (path_var (build2 (binop_sval->get_op (),
					 sval->get_type (),
					 lhs_pv.m_tree, rhs_pv.m_tree),
				 lhs_pv.m_stack_depth));

  /* Handle bit vectors.  */
  if (const auto *bv_sval = sval->dyn_cast_svalue_from_bit_vector ())
    {
      const auto &bv = bv_sval->get_bit_vector ();
      if (const auto *sval_bv = bv.dyn_cast_bit_vector_from_svalue ())
	{
	  path_var result
	    = get_representative_path_var (&sval_bv->get_svalue (),
					   visited,
					   logger);
	  tree orig_type = sval->get_type ();
	  /* If necessary, wrap the result in a cast.  */
	  if (result.m_tree && orig_type)
	    result.m_tree = build1 (NOP_EXPR, orig_type, result.m_tree);
	  if (result)
	    pvs.safe_push (result);
	}
      if (const auto *cropped_bv = bv.dyn_cast_cropped_bit_vector ())
	{
	  auto &uncropped_bv = cropped_bv->get_uncropped_bit_vector ();
	  if (auto *from_sval = uncropped_bv.dyn_cast_bit_vector_from_svalue ())
	    if (auto *init_sval = from_sval->get_svalue ().dyn_cast_initial_svalue ())
	      {
		symbolic_bit_range uncropped_bit_range
		  = cropped_bv->get_uncropped_bits_to_use ();
		if (const region *reg
		    = maybe_get_subregion_for_symbolic_bit_range (*init_sval->get_region (),
								  sval->get_type (),
								  uncropped_bit_range))
		  if (path_var result = get_representative_path_var (reg,
								     visited,
								     logger))
		    pvs.safe_push (result);
	      }
	}
      if (const auto *bv_from_ubc = bv.dyn_cast_bit_vector_from_ubc ())
	if (auto *baseline_bc
	      = bv_from_ubc->get_bit_contents ().dyn_cast_baseline_bit_contents ())
	  {
	    /* Are the bits implicitly live due to the region
	       being untouched?  */
	    const cluster_region *cluster_reg
	      = baseline_bc->get_baseline_key ().m_cluster_reg;
	    symbolic::memory_range mem_range (*cluster_reg,
					      bv_from_ubc->get_bit_range ());
	    if (&m_store.get_bits (mem_range, get_baseline_state ())
		== bv_from_ubc)
		if (const region *reg
		      = maybe_get_subregion_for_symbolic_bit_range
			  (*cluster_reg,
			   sval->get_type (),
			   bv_from_ubc->get_bit_range ()))
		  if (path_var result = get_representative_path_var (reg,
								     visited,
								     logger))
		    pvs.safe_push (result);
	  }
    }

  if (pvs.length () < 1)
    return path_var (NULL_TREE, 0);

  pvs.qsort (readability_comparator);
  return pvs[0];
}

/* Attempt to return a path_var that represents SVAL, or return NULL_TREE.
   Use VISITED to prevent infinite mutual recursion with the overload for
   regions

   This function defers to get_representative_path_var_1 to do the work;
   it adds verification that get_representative_path_var_1 returned a tree
   of the correct type.  */

path_var
region_model::get_representative_path_var (const svalue *sval,
					   value_set *visited,
					   logger *logger) const
{
  if (sval == nullptr)
    return path_var (NULL_TREE, 0);

  LOG_SCOPE (logger);
  if (logger)
    {
      logger->start_log_line ();
      logger->log_partial ("sval: ");
      sval->dump_to_pp (logger->get_printer (), true);
      logger->end_log_line ();
    }

  tree orig_type = sval->get_type ();

  path_var result = get_representative_path_var_1 (sval, visited, logger);

  /* Verify that the result has compatible type with SVAL, if any.  */
  if (result.m_tree && orig_type)
    gcc_assert (types_compatible_p (TREE_TYPE (result.m_tree), orig_type));

  if (logger)
    {
      logger->start_log_line ();
      logger->log_partial ("sval: ");
      sval->dump_to_pp (logger->get_printer (), true);
      logger->end_log_line ();

      if (result.m_tree)
	logger->log ("tree: %qE", result.m_tree);
      else
	logger->log ("tree: NULL");
    }

  return result;
}

/* Attempt to return a tree that represents SVAL, or return NULL_TREE.

   Strip off any top-level cast, to avoid messages like
     double-free of '(void *)ptr'
   from analyzer diagnostics.  */

tree
region_model::get_representative_tree (const svalue *sval, logger *logger) const
{
  value_set visited;
  tree expr = get_representative_path_var (sval, &visited, logger).m_tree;

  /* Strip off any top-level casts.  */
  while (expr && TREE_CODE (expr) == NOP_EXPR)
    expr = TREE_OPERAND (expr, 0);

  expr = fixup_tree_for_diagnostic (expr);

  /* The fixup can add a cast; strip it too.  */
  while (expr && TREE_CODE (expr) == NOP_EXPR)
    expr = TREE_OPERAND (expr, 0);

  return expr;
}

tree
region_model::get_representative_tree (const region *reg, logger *logger) const
{
  value_set visited;
  tree expr = get_representative_path_var (reg, &visited, logger).m_tree;

  /* Strip off any top-level cast.  */
  if (expr && TREE_CODE (expr) == NOP_EXPR)
    expr = TREE_OPERAND (expr, 0);

  return fixup_tree_for_diagnostic (expr);
}

const region *
region_model::
maybe_get_region_for_mem_range (const symbolic::memory_range &mem_range,
				tree desired_type,
				logger *) const
{
  return maybe_get_subregion_for_symbolic_bit_range
    (mem_range.get_cluster_region (),
     desired_type,
     mem_range.get_bit_range ());
}

const region *
region_model::
maybe_get_subregion_for_symbolic_bit_range (const region &reg,
					    tree desired_type,
					    symbolic_bit_range bit_range) const
{
  concrete_bit_range conc_bit_range;
  if (concrete_from_symbolic (bit_range, &conc_bit_range))
    return maybe_get_subregion_for_concrete_bit_range (reg,
						       desired_type,
						       conc_bit_range);

  /* Symbolic case.  */
  if (reg.get_type ())
    switch (TREE_CODE (reg.get_type ()))
      {
      default:
	break;

      case ARRAY_TYPE:
	if (auto *result
	      = maybe_get_subregion_for_symbolic_bit_range_in_array (reg,
								     desired_type,
								     bit_range))
	  return result;
	break;

      case RECORD_TYPE:
	if (auto *result
	      = maybe_get_subregion_for_symbolic_bit_range_in_record (reg,
								      desired_type,
								      bit_range))
	  return result;
	break;
      }

  /* Fallback: see if we can express this using offset_region and
     sized_region.  */
  if (auto *byte_size = maybe_bytes_from_bits (bit_range.get_size ()))
    if (auto *byte_offset
	  = maybe_bytes_from_bits (bit_range.get_start_offset ()))
      {
	auto *byte_offset_sval
	  = m_mgr->get_svalue_from_scalar<concrete_byte_offset>
	      (ptrdiff_type_node, *byte_offset);
	auto *offset_reg = m_mgr->get_offset_region (&reg,
						     NULL_TREE,
						     byte_offset_sval);
	auto *byte_size_sval
	  = m_mgr->get_svalue_from_scalar<concrete_byte_size> (size_type_node,
							       *byte_size);
	return m_mgr->get_sized_region (offset_reg, desired_type,
					byte_size_sval);
      }

  return nullptr;
}

/* Subroutine of maybe_get_subregion_for_symbolic_bit_range for the
   purely concrete case; we shouldn't need this region_model.  */

const region *
region_model::
maybe_get_subregion_for_concrete_bit_range (const region &reg,
					    tree desired_type,
					    concrete_bit_range conc_bit_range) const
{
  auto_vec<const region *> regions;
  reg.get_subregions_for_bit_range (m_mgr, conc_bit_range,
				    desired_type,
				    &regions);
  if (regions.length () < 1)
    {
      /* Fallback: see if we can express this using offset_region and
	 sized_region.  */
      concrete_byte_size conc_byte_size;
      if (maybe_bytes_from_bits (conc_bit_range.get_size (),
				 &conc_byte_size))
	{
	  concrete_byte_offset conc_byte_offset;
	  if (maybe_bytes_from_bits (conc_bit_range.get_start_offset (),
				     &conc_byte_offset))
	    {
	      auto &byte_mgr
		= m_mgr->get_node_manager ().get_scalars ().get_bytes ();
	      auto *byte_offset_sval
		= m_mgr->get_svalue_from_scalar<concrete_byte_offset>
		(ptrdiff_type_node,
		 byte_mgr.get_concrete (conc_byte_offset));
	      auto *offset_reg
		= m_mgr->get_offset_region (&reg,
					    NULL_TREE,
					    byte_offset_sval);
	      auto *byte_size_sval
		= m_mgr->get_svalue_from_scalar<concrete_byte_size>
		(size_type_node,
		 byte_mgr.get_concrete (conc_byte_size));
	      return m_mgr->get_sized_region (offset_reg, desired_type,
					      byte_size_sval);
	    }
	}
      return nullptr;
    }
  return regions[0]; // TODO: sort by readability?
}

/* Subroutine for ARRAY_TYPE case of
   region_model::maybe_get_subregion_for_symbolic_bit_range
   for getting a type for the index of an element_region.  */

template <typename ConcreteValueType>
static tree
get_underlying_index_type (const symbolic::scalar<ConcreteValueType> &sym_offset)
{
  /* Try to preserve the type of an underlying integral svalue.  */
  if (auto *from_sval
      = sym_offset.dyn_cast_scalar_from_svalue ())
    {
      auto &sval = from_sval->get_svalue ();
      if (sval.get_type ()
	  && TREE_CODE (sval.get_type ()) == INTEGER_TYPE)
	return sval.get_type ();
    }

  return integer_type_node;
}

namespace {

/* Support code for maybe_get_subregion_for_symbolic_bit_range_in_array
   for reconstructing array indices from bit/byte offsets.  */

/* Result of splitting an expression into (quotient * divisor) + residual.  */

template <typename ConcreteValueType>
struct quotient_and_residual
{
  quotient_and_residual (const symbolic::scalar<integer> *quotient,
			 const symbolic::scalar<ConcreteValueType> *residual)
   : m_quotient (quotient),
     m_residual (residual)
  {
    gcc_assert (quotient);
    gcc_assert (residual);
  }

  quotient_and_residual &
  operator+= (const quotient_and_residual &other)
  {
    m_quotient = &(*m_quotient + *other.m_quotient);
    m_residual = &(*m_residual + *other.m_residual);
    return *this;
  }

  DEBUG_FUNCTION void
  dump () const
  {
    symbolic::dump_node_tree_to_stderr<quotient_and_residual> (*this);
  }

  std::unique_ptr<text_art::tree_widget>
  make_dump_widget (symbolic::node_dump_state &nds) const
  {
    using text_art::tree_widget;
    std::unique_ptr<tree_widget> w
      (tree_widget::from_fmt (nds, nullptr, "quotient_and_residual"));
    w->add_child (m_quotient->make_dump_widget (nds));
    w->add_child (m_residual->make_dump_widget (nds));
    return w;
  }

  const symbolic::scalar<integer> *m_quotient;
  const symbolic::scalar<ConcreteValueType> *m_residual;
};

template <typename ConcreteValueType>
quotient_and_residual<ConcreteValueType>
handle_bits_from_bytes (const symbolic::scalar<ConcreteValueType> &scalar,
			ConcreteValueType divisor);

/* Try to split SCALAR into the form
     (quotient * DIVISOR) + residual
   This is always possible with quotient == 0 and residual == SCALAR,
   but we want it in a form that will help when trying to reconstruct
   an array index from a bit offset.  */

template <typename ConcreteValueType>
quotient_and_residual<ConcreteValueType>
try_split_exact_multiple (const symbolic::scalar<ConcreteValueType> &scalar,
			  ConcreteValueType divisor)
{
  auto &unit_mgr = scalar.get_mgr ();
  auto &unitless_mgr = unit_mgr.get_unitless_manager ();

  auto &zero_quotient = unitless_mgr.get_concrete (0);
  auto &zero_units = unit_mgr.get_concrete (ConcreteValueType (0));

  switch (scalar.get_kind ())
    {
    default:
      gcc_unreachable ();

    case symbolic::scalar<ConcreteValueType>::kind::concrete:
      {
	auto &concrete
	  = static_cast<const symbolic::concrete_scalar<ConcreteValueType> &> (scalar);
	auto &conc_val = concrete.get_concrete ();
	return quotient_and_residual<ConcreteValueType>
	  {&unitless_mgr.get_concrete (conc_val.floor_div (divisor)),
	   &unit_mgr.get_concrete (conc_val.floor_mod (divisor))};
      }
      break;

    case symbolic::scalar<ConcreteValueType>::kind::sum:
      {
	auto &sum
	  = static_cast<const symbolic::sum<ConcreteValueType> &> (scalar);
	quotient_and_residual<ConcreteValueType> result {&zero_quotient, &zero_units};
	for (size_t i = 0; i < sum.get_num_symbolic_addends (); ++i)
	  {
	    auto result_for_term
	      = try_split_exact_multiple (sum.get_symbolic_addend (i),
					  divisor);
	    result += result_for_term;
	  }
	if (auto *conc = sum.get_any_concrete_addend ())
	  result += try_split_exact_multiple (*conc, divisor);
	return result;
      }
      break;

    case symbolic::scalar<ConcreteValueType>::kind::product:
      {
	auto &product
	  = static_cast<const symbolic::product<ConcreteValueType> &> (scalar);
	// Does factor == divisor?
	ConcreteValueType conc_lhs;
	if (concrete_from_symbolic (product.get_lhs (), &conc_lhs)
	    && conc_lhs == divisor)
	  return quotient_and_residual<ConcreteValueType> {&product.get_rhs (),
							   &zero_units};
      }
      break;

    case symbolic::scalar<ConcreteValueType>::kind::from_svalue:
      if (divisor.is_one_p ())
	{
	  auto &from_sval
	    = static_cast<const symbolic::scalar_from_svalue<ConcreteValueType> &> (scalar);
	  return quotient_and_residual<ConcreteValueType>
	    {&unitless_mgr.get_scalar_from_svalue (from_sval.get_svalue ()),
	     &zero_units};
	}
      break;

    case symbolic::scalar<ConcreteValueType>::kind::named_test:
      break;

    case symbolic::scalar<ConcreteValueType>::kind::bits_from_bytes:
      return handle_bits_from_bytes (scalar, divisor);
    }

  // Can't split:
  return quotient_and_residual<ConcreteValueType> {&zero_quotient, &scalar};
}

template <>
quotient_and_residual<concrete_bit_offset>
handle_bits_from_bytes (const symbolic::scalar<concrete_bit_offset> &scalar,
			concrete_bit_offset divisor)
{
  auto &unit_mgr = scalar.get_mgr ();
  auto &unitless_mgr = unit_mgr.get_unitless_manager ();

  auto &zero_quotient = unitless_mgr.get_concrete (0);

  auto *bits_from_bytes
    = scalar.dyn_cast_bits_from_bytes_scalar ();
  gcc_assert (bits_from_bytes);

  if (divisor.get_integer ().floor_mod (BITS_PER_UNIT) == 0)
    {
      concrete_byte_offset divisor_as_bytes
	(divisor.get_integer ().floor_div (BITS_PER_UNIT));
      auto &bytes = bits_from_bytes->get_bytes ();
      auto bytes_result
	= try_split_exact_multiple<concrete_byte_offset> (bytes, divisor_as_bytes);
      return quotient_and_residual<concrete_bit_offset>
	{bytes_result.m_quotient,
	 &unit_mgr.get_bits_from_bytes (*bytes_result.m_residual)};
    }

  // Can't split:
  return quotient_and_residual<concrete_bit_offset> {&zero_quotient, &scalar};
}

template <>
quotient_and_residual<concrete_byte_offset>
handle_bits_from_bytes (const symbolic::scalar<concrete_byte_offset> &,
			concrete_byte_offset)
{
  gcc_unreachable ();
}

} // anonymous namespace

/* Subroutine of maybe_get_subregion_for_symbolic_bit_range for the
   case where ARRAY_REG is of ARRAY_TYPE.  */

const region *
region_model::
maybe_get_subregion_for_symbolic_bit_range_in_array (const region &array_reg,
						     tree desired_type,
						     symbolic_bit_range bit_range) const
{
  gcc_assert (TREE_CODE (array_reg.get_type ()) == ARRAY_TYPE);

  tree element_type = TREE_TYPE (array_reg.get_type ());
  concrete_bit_size element_size;
  if (!get_type_size (element_type, &element_size))
    return nullptr;

  auto split = try_split_exact_multiple<concrete_bit_offset>
    (bit_range.get_start_offset (),
     element_size);

  tree index_type = get_underlying_index_type (*split.m_quotient);
  auto *index_sval = m_mgr->get_svalue_from_scalar<integer>
    (index_type, *split.m_quotient);

  auto *element_reg = m_mgr->get_element_region (&array_reg,
						 element_type,
						 index_sval);
  symbolic_bit_range relative_bit_range (*split.m_residual,
					 bit_range.get_size ());
  return maybe_get_subregion_for_symbolic_bit_range
    (*element_reg, desired_type, relative_bit_range);
}

const region *
region_model::
maybe_get_subregion_for_symbolic_bit_range_in_record (const region &record_reg,
						      tree desired_type,
						      symbolic_bit_range bit_range) const
{
  auto &start_offset = bit_range.get_start_offset ();

  /* Determine if we have sum(X, concrete), possibly of bytes.  */
  concrete_bit_offset conc_bit_offset;
  if (auto *bits_from_bytes_scalar = start_offset.dyn_cast_bits_from_bytes_scalar ())
    {
      if (auto *byte_sum = bits_from_bytes_scalar->get_bytes ().dyn_cast_sum ())
	if (auto *conc_byte_addend = byte_sum->get_any_concrete_addend_value ())
	  conc_bit_offset = bits_from_bytes (*conc_byte_addend);
    }
  else if (auto *bit_sum = start_offset.dyn_cast_sum ())
    if (auto *conc_bit_addend = bit_sum->get_any_concrete_addend_value ())
      conc_bit_offset = *conc_bit_addend;

  /* If we have sum(X, concrete), then offset into the struct
     and do something with that... */
  {
      /* Determine where the concrete addend is within the record.  */
      // TODO: amortize this?
      record_layout layout (record_reg.get_type ());
      if (auto *item = layout.get_item_at (conc_bit_offset))
	{
	  auto *field_reg
	    = m_mgr->get_field_region (&record_reg,
				       const_cast<tree> (item->m_field));
	  symbolic_bit_range relative_bit_range
	    (bit_range.get_start_offset () - item->get_start_offset (),
	     bit_range.get_size ());
	  return maybe_get_subregion_for_symbolic_bit_range
	    (*field_reg, desired_type, relative_bit_range);
	}
    }

  return nullptr;
}

/* Implementation of region_model::get_representative_path_var.

   Attempt to return a path_var that represents REG, or return
   the NULL path_var.
   For example, a region for a field of a local would be a path_var
   wrapping a COMPONENT_REF.
   Use VISITED to prevent infinite mutual recursion with the overload for
   svalues.  */

path_var
region_model::get_representative_path_var_1 (const region *reg,
					     value_set *visited,
					     logger *logger) const
{
  switch (reg->get_kind ())
    {
    default:
      gcc_unreachable ();

    case RK_FRAME:
    case RK_MEMORY_SPACE:
    case RK_ROOT:
       /* Regions that represent memory spaces are not expressible as trees.  */
      return path_var (NULL_TREE, 0);

    case RK_FUNCTION:
      {
	const function_region *function_reg
	  = as_a <const function_region *> (reg);
	return path_var (function_reg->get_fndecl (), 0);
      }
    case RK_LABEL:
      {
	const label_region *label_reg = as_a <const label_region *> (reg);
	return path_var (label_reg->get_label (), 0);
      }

    case RK_SYMBOLIC:
      {
	const symbolic_region *symbolic_reg
	  = as_a <const symbolic_region *> (reg);
	const svalue *pointer = symbolic_reg->get_pointer ();
	path_var pointer_pv = get_representative_path_var (pointer, visited,
							   logger);
	if (!pointer_pv)
	  return path_var (NULL_TREE, 0);
	tree offset = build_int_cst (pointer->get_type (), 0);
	return path_var (build2 (MEM_REF,
				 reg->get_type (),
				 pointer_pv.m_tree,
				 offset),
			 pointer_pv.m_stack_depth);
      }
    case RK_DECL:
      {
	const decl_region *decl_reg = as_a <const decl_region *> (reg);
	return path_var (decl_reg->get_decl (), decl_reg->get_stack_depth ());
      }
    case RK_FIELD:
      {
	const field_region *field_reg = as_a <const field_region *> (reg);
	path_var parent_pv
	  = get_representative_path_var (reg->get_parent_region (), visited,
					 logger);
	if (!parent_pv)
	  return path_var (NULL_TREE, 0);
	return path_var (build3 (COMPONENT_REF,
				 reg->get_type (),
				 parent_pv.m_tree,
				 field_reg->get_field (),
				 NULL_TREE),
			 parent_pv.m_stack_depth);
      }

    case RK_ELEMENT:
      {
	const element_region *element_reg
	  = as_a <const element_region *> (reg);
	path_var parent_pv
	  = get_representative_path_var (reg->get_parent_region (), visited,
					 logger);
	if (!parent_pv)
	  return path_var (NULL_TREE, 0);
	path_var index_pv
	  = get_representative_path_var (element_reg->get_index (), visited,
					 logger);
	if (!index_pv)
	  return path_var (NULL_TREE, 0);
	return path_var (build4 (ARRAY_REF,
				 reg->get_type (),
				 parent_pv.m_tree, index_pv.m_tree,
				 NULL_TREE, NULL_TREE),
			 parent_pv.m_stack_depth);
      }

    case RK_OFFSET:
      {
	const offset_region *offset_reg
	  = as_a <const offset_region *> (reg);
	path_var parent_pv
	  = get_representative_path_var (reg->get_parent_region (), visited,
					 logger);
	if (!parent_pv)
	  return path_var (NULL_TREE, 0);
	path_var offset_pv
	  = get_representative_path_var (offset_reg->get_byte_offset (),
					 visited, logger);
	if (!offset_pv || TREE_CODE (offset_pv.m_tree) != INTEGER_CST)
	  return path_var (NULL_TREE, 0);
	tree addr_parent = build1 (ADDR_EXPR,
				   build_pointer_type (reg->get_type ()),
				   parent_pv.m_tree);
	tree ptype = build_pointer_type_for_mode (char_type_node, ptr_mode,
						  true);
	return path_var (build2 (MEM_REF, reg->get_type (), addr_parent,
				 fold_convert (ptype, offset_pv.m_tree)),
			 parent_pv.m_stack_depth);
      }

    case RK_SIZED:
      return path_var (NULL_TREE, 0);

    case RK_CAST:
      {
	path_var parent_pv
	  = get_representative_path_var (reg->get_parent_region (), visited,
					 logger);
	if (!parent_pv)
	  return path_var (NULL_TREE, 0);
	return path_var (build1 (NOP_EXPR,
				 reg->get_type (),
				 parent_pv.m_tree),
			 parent_pv.m_stack_depth);
      }

    case RK_HEAP_ALLOCATED:
    case RK_ALLOCA:
      /* No good way to express heap-allocated/alloca regions as trees.  */
      return path_var (NULL_TREE, 0);

    case RK_STRING:
      {
	const string_region *string_reg = as_a <const string_region *> (reg);
	return path_var (string_reg->get_string_cst (), 0);
      }

    case RK_VAR_ARG:
    case RK_ERRNO:
    case RK_UNKNOWN:
    case RK_PRIVATE:
      return path_var (NULL_TREE, 0);
    }
}

/* Attempt to return a path_var that represents REG, or return
   the NULL path_var.
   For example, a region for a field of a local would be a path_var
   wrapping a COMPONENT_REF.
   Use VISITED to prevent infinite mutual recursion with the overload for
   svalues.

   This function defers to get_representative_path_var_1 to do the work;
   it adds verification that get_representative_path_var_1 returned a tree
   of the correct type.  */

path_var
region_model::get_representative_path_var (const region *reg,
					   value_set *visited,
					   logger *logger) const
{
  LOG_SCOPE (logger);
  if (logger)
    {
      logger->start_log_line ();
      logger->log_partial ("reg: ");
      reg->dump_to_pp (logger->get_printer (), true);
      logger->end_log_line ();
    }

  path_var result = get_representative_path_var_1 (reg, visited, logger);

  /* Verify that the result has the same type as REG, if any.  */
  if (result.m_tree && reg->get_type ())
    gcc_assert (TREE_TYPE (result.m_tree) == reg->get_type ());

  if (logger)
    {
      logger->start_log_line ();
      logger->log_partial ("reg: ");
      reg->dump_to_pp (logger->get_printer (), true);
      logger->end_log_line ();

      if (result.m_tree)
	logger->log ("tree: %qE", result.m_tree);
      else
	logger->log ("tree: NULL");
    }

  return result;
}

/* Push a new frame_region on to the stack region.
   Populate the frame_region with child regions for the function call's
   parameters, using values from the arguments at the callsite in the
   caller's frame.  */

void
region_model::update_for_gcall (const gcall &call_stmt,
				region_model_context *ctxt,
				function *callee)
{
  /* Build a vec of argument svalues, using the current top
     frame for resolving tree expressions.  */
  auto_vec<const svalue *> arg_svals (gimple_call_num_args (&call_stmt));

  for (unsigned i = 0; i < gimple_call_num_args (&call_stmt); i++)
    {
      tree arg = gimple_call_arg (&call_stmt, i);
      arg_svals.quick_push (get_rvalue (arg, ctxt));
    }

  if(!callee)
  {
    /* Get the function * from the gcall.  */
    tree fn_decl = get_fndecl_for_call (call_stmt, ctxt);
    callee = DECL_STRUCT_FUNCTION (fn_decl);
  }

  gcc_assert (callee);
  push_frame (*callee, &call_stmt, &arg_svals, ctxt);
}

/* Pop the top-most frame_region from the stack, and copy the return
   region's values (if any) into the region for the lvalue of the LHS of
   the call (if any).  */

void
region_model::update_for_return_gcall (const gcall &call_stmt,
				       region_model_context *ctxt)
{
  /* Get the lvalue for the result of the call, passing it to pop_frame,
     so that pop_frame can determine the region with respect to the
     *caller* frame.  */
  tree lhs = gimple_call_lhs (&call_stmt);
  pop_frame (lhs, nullptr, ctxt, &call_stmt);
}

/* Attempt to use R to replay SUMMARY into this object.
   Return true if it is possible.  */

bool
region_model::replay_call_summary (call_summary_replay &r,
				   const region_model &summary)
{
  gcc_assert (summary.get_stack_depth () == 1);

  if (!m_store.replay_call_summary (r, summary.m_store))
    return false;

  if (r.get_ctxt ())
    r.get_ctxt ()->maybe_did_work ();

  if (!m_constraints->replay_call_summary (r, *summary.m_constraints))
    return false;

  for (auto kv : summary.m_dynamic_extents)
    {
      const region *summary_reg = kv.first;
      const region *caller_reg = r.convert_region_from_summary (summary_reg);
      if (!caller_reg)
	continue;
      const svalue *summary_sval = kv.second;
      const svalue *caller_sval = r.convert_svalue_from_summary (summary_sval);
      if (!caller_sval)
	continue;
      m_dynamic_extents.put (caller_reg, caller_sval);
    }

  return true;
}

/* For use with push_frame when handling a top-level call within the analysis.
   PARAM has a defined but unknown initial value.
   Anything it points to has escaped, since the calling context "knows"
   the pointer, and thus calls to unknown functions could read/write into
   the region.
   If NONNULL is true, then assume that PARAM must be non-NULL.  */

void
region_model::on_top_level_param (tree param,
				  bool nonnull,
				  region_model_context *ctxt)
{
  if (POINTER_TYPE_P (TREE_TYPE (param)))
    {
      const region *param_reg = get_lvalue (param, ctxt);
      const svalue *init_ptr_sval
	= m_mgr->get_or_create_initial_value (param_reg);
      const region *pointee_reg = m_mgr->get_symbolic_region (init_ptr_sval);
      m_store.mark_as_escaped (pointee_reg->get_cluster_region (),
			       get_baseline_state ());
      if (nonnull)
	{
	  const svalue *null_ptr_sval
	    = m_mgr->get_or_create_null_ptr (TREE_TYPE (param));
	  add_constraint (init_ptr_sval, NE_EXPR, null_ptr_sval, ctxt);
	}
    }
}

/* Update this region_model to reflect pushing a frame onto the stack
   for a call to FUN.

   If CALL_STMT is non-NULL, this is for the interprocedural case where
   we already have an execution path into the caller.  It can be NULL for
   top-level entrypoints into the analysis, or in selftests.

   If ARG_SVALS is non-NULL, use it to populate the parameters
   in the new frame.
   Otherwise, the params have their initial_svalues.

   Return the frame_region for the new frame.  */

const region *
region_model::push_frame (const function &fun,
			  const gcall *call_stmt,
			  const vec<const svalue *> *arg_svals,
			  region_model_context *ctxt)
{
  tree fndecl = fun.decl;
  if (arg_svals)
    {
      /* If the result of the callee is DECL_BY_REFERENCE, then
	 we'll need to store a reference to the caller's lhs of
	 CALL_STMT within callee's result.
	 If so, determine the region of CALL_STMT's lhs within
	 the caller's frame before updating m_current_frame.  */
      const region *caller_return_by_reference_reg = nullptr;
      if (tree result = DECL_RESULT (fndecl))
	if (DECL_BY_REFERENCE (result))
	  {
	    gcc_assert (call_stmt);
	    tree lhs = gimple_call_lhs (call_stmt);
	    gcc_assert (lhs);
	    caller_return_by_reference_reg = get_lvalue (lhs, ctxt);
	  }

      /* Update m_current_frame.  */
      m_current_frame = m_mgr->get_frame_region (m_current_frame, fun);

      /* Arguments supplied from a caller frame.  */
      unsigned idx = 0;
      for (tree iter_parm = DECL_ARGUMENTS (fndecl); iter_parm;
	   iter_parm = DECL_CHAIN (iter_parm), ++idx)
	{
	  /* If there's a mismatching declaration, the call stmt might
	     not have enough args.  Handle this case by leaving the
	     rest of the params as uninitialized.  */
	  if (idx >= arg_svals->length ())
	    break;
	  tree parm_lval = iter_parm;
	  if (tree parm_default_ssa = get_ssa_default_def (fun, iter_parm))
	    parm_lval = parm_default_ssa;
	  const region *parm_reg = get_lvalue (parm_lval, ctxt);
	  const svalue *arg_sval = (*arg_svals)[idx];
	  set_value (parm_reg, arg_sval, ctxt);
	}

      /* Handle any variadic args.  */
      unsigned va_arg_idx = 0;
      for (; idx < arg_svals->length (); idx++, va_arg_idx++)
	{
	  const svalue *arg_sval = (*arg_svals)[idx];
	  /* Try to preserve the type of arg_sval in the store,
	     by wrapping it in an "unmergeable" decorator.  */
	  if (arg_sval->get_kind () == SK_CONSTANT)
	    arg_sval = m_mgr->get_or_create_unmergeable (arg_sval);
	  const region *var_arg_reg
	    = m_mgr->get_var_arg_region (m_current_frame,
					 va_arg_idx);
	  set_value (var_arg_reg, arg_sval, ctxt);
	}

      /* If the result of the callee is DECL_BY_REFERENCE, then above
	 we should have determined the region within the
	 caller's frame that the callee will be writing back to.
	 Use this now to initialize the reference in callee's frame.  */
      if (tree result = DECL_RESULT (fndecl))
	if (DECL_BY_REFERENCE (result))
	  {
	    /* Get reference to the caller lhs.  */
	    gcc_assert (caller_return_by_reference_reg);
	    const svalue *ref_sval
	      = m_mgr->get_ptr_svalue (TREE_TYPE (result),
				       caller_return_by_reference_reg);

	    /* Get region for default val of DECL_RESULT within the
	       callee.  */
	    if (tree result_default_ssa = get_ssa_default_def (fun, result))
	      {
		const region *callee_result_reg
		  = get_lvalue (result_default_ssa, ctxt);

		/* Set the callee's reference to refer to the caller's lhs.  */
		set_value (callee_result_reg, ref_sval, ctxt);
	      }
	  }
    }
  else
    {
      /* Otherwise we have a top-level call within the analysis.  The params
	 have defined but unknown initial values.
	 Anything they point to has escaped.  */

      /* Update m_current_frame.  */
      m_current_frame = m_mgr->get_frame_region (m_current_frame, fun);

      /* Handle "__attribute__((nonnull))".   */
      tree fntype = TREE_TYPE (fndecl);
      bitmap nonnull_args = get_nonnull_args (fntype);

      unsigned parm_idx = 0;
      for (tree iter_parm = DECL_ARGUMENTS (fndecl); iter_parm;
	   iter_parm = DECL_CHAIN (iter_parm))
	{
	  bool non_null = (nonnull_args
			   ? (bitmap_empty_p (nonnull_args)
			      || bitmap_bit_p (nonnull_args, parm_idx))
			   : false);
	  if (tree parm_default_ssa = get_ssa_default_def (fun, iter_parm))
	    on_top_level_param (parm_default_ssa, non_null, ctxt);
	  else
	    on_top_level_param (iter_parm, non_null, ctxt);
	  parm_idx++;
	}

      BITMAP_FREE (nonnull_args);
    }

  return m_current_frame;
}

/* Get the function of the top-most frame in this region_model's stack.
   There must be such a frame.  */

const function *
region_model::get_current_function () const
{
  const frame_region *frame = get_current_frame ();
  gcc_assert (frame);
  return &frame->get_function ();
}

/* Custom region_model_context for the assignment to the result
   at a call statement when popping a frame (PR analyzer/106203).  */

class caller_context : public region_model_context_decorator
{
public:
  caller_context (region_model_context *inner,
		  const gcall *call_stmt,
		  const frame_region &caller_frame)
    : region_model_context_decorator (inner),
      m_call_stmt (call_stmt),
      m_caller_frame (caller_frame)
  {}

  pending_location
  get_pending_location_for_diag () const override
  {
    pending_location ploc
      = region_model_context_decorator::get_pending_location_for_diag ();

    ploc.m_event_loc_info
      = event_loc_info (m_call_stmt->location,
			m_caller_frame.get_fndecl (),
			m_caller_frame.get_stack_depth ());

    return ploc;
  }

  const gimple *get_stmt () const override
  {
    return m_call_stmt;
  };

private:
  const gcall *m_call_stmt;
  const frame_region &m_caller_frame;
};


/* Pop the topmost frame_region from this region_model's stack;

   If RESULT_LVALUE is non-null, copy any return value from the frame
   into the corresponding region (evaluated with respect to the *caller*
   frame, rather than the called frame).
   If OUT_RESULT is non-null, copy any return value from the frame
   into *OUT_RESULT.

   If non-null, use CALL_STMT as the location when complaining about
   assignment of the return value to RESULT_LVALUE.

   If EVAL_RETURN_SVALUE is false, then don't evaluate the return value.
   This is for use when unwinding frames e.g. due to longjmp, to suppress
   erroneously reporting uninitialized return values.

   Purge the frame region and all its descendent regions.
   Convert any pointers that point into such regions into
   poison_kind::popped_stack svalues.  */

void
region_model::pop_frame (tree result_lvalue,
			 const svalue **out_result,
			 region_model_context *ctxt,
			 const gcall *call_stmt,
			 bool eval_return_svalue)
{
  gcc_assert (m_current_frame);

  const region_model pre_popped_model = *this;
  const frame_region *frame_reg = m_current_frame;

  /* Notify state machines.  */
  if (ctxt)
    ctxt->on_pop_frame (frame_reg);

  /* Evaluate the result, within the callee frame.  */
  tree fndecl = m_current_frame->get_function ().decl;
  tree result = DECL_RESULT (fndecl);
  const svalue *retval = nullptr;
  if (result
      && TREE_TYPE (result) != void_type_node
      && eval_return_svalue)
    {
      retval = get_rvalue (result, ctxt);
      if (out_result)
	*out_result = retval;
    }

  /* Pop the frame.  */
  m_current_frame = m_current_frame->get_calling_frame ();

  if (result_lvalue
      && retval
      /* Don't write back for DECL_BY_REFERENCE; the writes
	 should have happened within the callee already.  */
      && !DECL_BY_REFERENCE (result))
    {
      gcc_assert (eval_return_svalue);

      /* Compute result_dst_reg using RESULT_LVALUE *after* popping
	 the frame, but before poisoning pointers into the old frame.  */
      const region *result_dst_reg = get_lvalue (result_lvalue, ctxt);

      /* Assign retval to result_dst_reg, using caller_context
	 to set the call_stmt and the popped_frame for any diagnostics
	 due to the assignment.  */
      gcc_assert (m_current_frame);
      caller_context caller_ctxt (ctxt, call_stmt, *m_current_frame);
      set_value (result_dst_reg, retval, call_stmt ? &caller_ctxt : ctxt);
    }

  unbind_region_and_descendents (frame_reg,poison_kind::popped_stack);

  if (auto chan = g->get_channels ().analyzer_events_channel.get_if_active ())
    {
      gcc::topics::analyzer_events::on_frame_popped msg
	{this, &pre_popped_model, retval, ctxt};
      chan->publish (msg);
    }
}

/* Get the number of frames in this region_model's stack.  */

int
region_model::get_stack_depth () const
{
  const frame_region *frame = get_current_frame ();
  if (frame)
    return frame->get_stack_depth ();
  else
    return 0;
}

/* Get the frame_region with the given index within the stack.
   The frame_region must exist.  */

const frame_region *
region_model::get_frame_at_index (int index) const
{
  const frame_region *frame = get_current_frame ();
  gcc_assert (frame);
  gcc_assert (index >= 0);
  gcc_assert (index <= frame->get_index ());
  while (index != frame->get_index ())
    {
      frame = frame->get_calling_frame ();
      gcc_assert (frame);
    }
  return frame;
}

/* Unbind svalues for any regions in REG and below.
   Find any pointers to such regions; convert them to
   poisoned values of kind PKIND.
   Also purge any dynamic extents.  */

void
region_model::unbind_region_and_descendents (const region *reg,
					     enum poison_kind pkind)
{
  /* Gather a set of base regions to be unbound.  */
  symbolic::node_set<cluster_region> cluster_regs;
  for (store::cluster_map_t::iterator iter = m_store.begin ();
       iter != m_store.end (); ++iter)
    {
      const cluster_region *iter_cluster_reg = (*iter).first;
      if (iter_cluster_reg->descendent_of_p (reg))
	cluster_regs.add (iter_cluster_reg);
    }
  for (auto iter : cluster_regs)
    m_store.purge_cluster_region (*iter);

  /* Find any pointers to REG or its descendents; convert to poisoned.  */
  poison_any_pointers_to_descendents (reg, pkind);

  /* Purge dynamic extents of any base regions in REG and below
     (e.g. VLAs and alloca stack regions).  */
  for (auto iter : m_dynamic_extents)
    {
      const region *iter_reg = iter.first;
      if (iter_reg->descendent_of_p (reg))
	unset_dynamic_extents (iter_reg);
    }
}

/* Find any pointers to REG or its descendents; convert them to
   poisoned values of kind PKIND.  */

void
region_model::poison_any_pointers_to_descendents (const region *reg,
						  enum poison_kind pkind)
{
  for (const auto &cluster_iter : m_store)
    {
      binding_cluster *cluster = cluster_iter.second;
      cluster->poison_any_pointers_to_descendents (reg, pkind);
    }
}

/* Attempt to merge THIS with OTHER_MODEL, writing the result
   to OUT_MODEL.  Use POINT to distinguish values created as a
   result of merging.  */

bool
region_model::can_merge_with_p (const region_model &other_model,
				const program_point &point,
				region_model *out_model,
				const extrinsic_state *ext_state,
				const program_state *state_a,
				const program_state *state_b) const
{
  gcc_assert (out_model);
  gcc_assert (m_mgr == other_model.m_mgr);
  gcc_assert (m_mgr == out_model->m_mgr);

  if (m_current_frame != other_model.m_current_frame)
    return false;
  out_model->m_current_frame = m_current_frame;

  model_merger m (this, &other_model, point, out_model,
		  ext_state, state_a, state_b);

  if (!store::can_merge_p (&m_store, &other_model.m_store,
			   &out_model->m_store,
			   &m))
    return false;

  if (!m_dynamic_extents.can_merge_with_p (other_model.m_dynamic_extents,
					   &out_model->m_dynamic_extents))
    return false;

  /* Merge constraints.  */
  constraint_manager::merge (*m_constraints,
			      *other_model.m_constraints,
			      out_model->m_constraints);

  for (auto iter : m.m_svals_changing_meaning)
    out_model->m_constraints->purge_state_involving (*iter);

  if (m_thrown_exceptions_stack != other_model.m_thrown_exceptions_stack)
    return false;
  out_model->m_thrown_exceptions_stack = m_thrown_exceptions_stack;

  if (m_caught_exceptions_stack != other_model.m_caught_exceptions_stack)
    return false;
  out_model->m_caught_exceptions_stack = m_caught_exceptions_stack;

  return true;
}

/* Recover the vtable OBJ's vptr (for OBJ_TYPE) actually points to, plus the
   byte offset into it, so callers can recover the most-derived type from the
   vtable's DECL_CONTEXT and BINFO.

   Only recognizes the shape we model for a vptr store, "vptr_field =
   &vtable_decl + offset", i.e. a POINTER_PLUS_EXPR binop_svalue of a
   region_svalue for the _ZTV* decl and a constant offset.  The offset is
   nonzero when this vptr slot belongs to a non-primary base's own sub-vtable
   group within the same decl; we return it via OUT for callers that need to
   index into the vtable (e.g. gimple_get_virt_method_for_vtable).  */

tree
region_model::get_vtable_from_obj (tree obj, tree obj_type,
				   region_model_manager *mgr,
				   region_model_context *ctxt,
				   unsigned HOST_WIDE_INT *out) const
{
  if (!obj_type)
    return NULL_TREE;
  tree vfield = TYPE_VFIELD (obj_type);
  if (!vfield)
    return NULL_TREE;

  const svalue *obj_sval = get_rvalue (obj, ctxt);
  const region *obj_reg = deref_rvalue (obj_sval, obj, ctxt);
  const region *vptr_reg = mgr->get_field_region (obj_reg, vfield);

  const svalue *vptr_sval = get_store_value (vptr_reg, ctxt);
  auto *sym_ptr = vptr_sval->maybe_get_symbolic_pointer ();
  if (!sym_ptr)
    return NULL_TREE;
  concrete_byte_offset conc_byte_offset;
  if (!concrete_from_symbolic (sym_ptr->get_byte_offset (), &conc_byte_offset))
    return NULL_TREE;
  if (out)
    *out = conc_byte_offset.get_integer ().as_unsigned_long ();
  tree vtable = sym_ptr->get_cluster_region ().maybe_get_decl ();
  return vtable;
}

/* Attempt to get the fndecl for a virtual call via OBJ_TYPE_REF, or
   NULL_TREE if it can't be resolved.

   A virtual call's callee is a GIMPLE OBJ_TYPE_REF:
     OBJ_TYPE_REF(EXPR; (TYPE)OBJECT->TOKEN)
   EXPR is the function pointer actually loaded and called; OBJECT, TYPE and
   TOKEN are devirtualization metadata, not needed to perform the call itself.
   OBJECT is the "this" pointer, TYPE its static type, TOKEN the vtable slot
   index.  We ignore EXPR and instead resolve TOKEN against OBJECT's modeled
   dynamic type rather than its static TYPE.

   Reads the value bound to the object's vptr field (OBJ_TYPE_REF_OBJECT's
   vfield).
   If that value has the form "&vtable_decl + constant" (a region_svalue for a
   _ZTV* decl plus a byte offset), recover the vtable decl and offset and use
   gimple_get_virt_method_for_vtable, together with OBJ_TYPE_REF_TOKEN, to look
   up the concrete fndecl in the vtable's initializer.

   Relies on the store having bound the vptr field to the _ZTV* instance, so no
   separate modeling of the object's dynamic type is needed.  */

tree
region_model::get_fndecl_for_virtual_call (const_tree obj_type_ref,
					   region_model_context *ctxt)
{
  tree obj = OBJ_TYPE_REF_OBJECT (obj_type_ref);
  tree obj_type = obj_type_ref_class (obj_type_ref);

  unsigned HOST_WIDE_INT offset;
  tree vtable = get_vtable_from_obj (obj, obj_type, m_mgr, ctxt, &offset);
  if (!vtable)
    return NULL_TREE;

  unsigned HOST_WIDE_INT token
    = tree_to_uhwi (OBJ_TYPE_REF_TOKEN (obj_type_ref));
  bool can_refer;
  tree vptr_fn
    = gimple_get_virt_method_for_vtable (token, vtable, offset, &can_refer);
  if (!vptr_fn || !can_refer)
    return NULL_TREE;

  if (cgraph_node *node = cgraph_node::get_create (vptr_fn))
    if (const cgraph_node *ultimate = node->ultimate_alias_target ())
      return ultimate->decl;

  return NULL_TREE;
}

/* Attempt to get the fndecl used at CALL, if known, or NULL_TREE
   otherwise.  */

tree
region_model::get_fndecl_for_call (const gcall &call,
				   region_model_context *ctxt)
{
  tree fn_ptr = gimple_call_fn (&call);
  if (fn_ptr == NULL_TREE)
    return NULL_TREE;

  /* Handle OBJ_TYPE_REF so that we can try to find the definition for a virtual
     call and treat it like any other call.  */
  if (TREE_CODE (fn_ptr) == OBJ_TYPE_REF)
    return get_fndecl_for_virtual_call (fn_ptr, ctxt);

  const svalue *fn_ptr_sval = get_rvalue (fn_ptr, ctxt);
  if (auto sym_ptr = fn_ptr_sval->maybe_get_symbolic_pointer ())
    if (sym_ptr->zero_offset_p ())
      {
	const region &reg = sym_ptr->get_cluster_region ();
	if (const function_region *fn_reg = reg.dyn_cast_function_region ())
	  {
	    tree fn_decl = fn_reg->get_fndecl ();
	    cgraph_node *node = cgraph_node::get (fn_decl);
	    if (!node)
	      return NULL_TREE;
	    const cgraph_node *ultimate_node = node->ultimate_alias_target ();
	    if (ultimate_node)
	      return ultimate_node->decl;
	}
      }

  return NULL_TREE;
}

/* Would be much simpler to use a lambda here, if it were supported.  */

struct append_regions_cb_data
{
  const region_model *model;
  auto_vec<const decl_region *> *out;
};

/* Populate *OUT with all decl_regions in the current
   frame that have clusters within the store.  */

void
region_model::
get_regions_for_current_frame (auto_vec<const decl_region *> *out) const
{
  append_regions_cb_data data;
  data.model = this;
  data.out = out;
  m_store.for_each_cluster (append_regions_cb, &data);
}

/* Implementation detail of get_regions_for_current_frame.  */

void
region_model::append_regions_cb (const cluster_region &cluster_reg,
				 append_regions_cb_data *cb_data)
{
  if (cluster_reg.get_parent_region () != cb_data->model->m_current_frame)
    return;
  if (const decl_region *decl_reg = cluster_reg.dyn_cast_decl_region ())
    cb_data->out->safe_push (decl_reg);
}


/* Abstract class for diagnostics related to the use of
   floating-point arithmetic where precision is needed.  */

class imprecise_floating_point_arithmetic : public pending_diagnostic
{
public:
  int get_controlling_option () const final override
  {
    return OPT_Wanalyzer_imprecise_fp_arithmetic;
  }
};

/* Concrete diagnostic to complain about uses of floating-point arithmetic
   in the size argument of malloc etc.  */

class float_as_size_arg : public imprecise_floating_point_arithmetic
{
public:
  float_as_size_arg (tree arg) : m_arg (arg)
  {}

  const char *get_kind () const final override
  {
    return "float_as_size_arg_diagnostic";
  }

  bool subclass_equal_p (const pending_diagnostic &other) const final override
  {
    return same_tree_p (m_arg, ((const float_as_size_arg &) other).m_arg);
  }

  bool emit (diagnostic_emission_context &ctxt) final override
  {
    bool warned = ctxt.warn ("use of floating-point arithmetic here might"
			     " yield unexpected results");
    if (warned)
      inform (ctxt.get_location (),
	      "only use operands of an integer type"
	      " inside the size argument");
    return warned;
  }

  bool
  describe_final_event (pretty_printer &pp,
			const evdesc::final_event &) final override
  {
    if (m_arg)
      pp_printf (&pp,
		 "operand %qE is of type %qT",
		 m_arg, TREE_TYPE (m_arg));
    else
      pp_printf (&pp,
		 "at least one operand of the size argument is"
		 " of a floating-point type");
    return true;
  }

private:
  tree m_arg;
};

/* Visitor to find uses of floating-point variables/constants in an svalue.  */

class contains_floating_point_visitor : public visitor
{
public:
  contains_floating_point_visitor (const svalue *root_sval) : m_result (nullptr)
  {
    root_sval->accept (this);
  }

  const svalue *get_svalue_to_report ()
  {
    return m_result;
  }

  void visit_constant_svalue (const constant_svalue *sval) final override
  {
    /* At the point the analyzer runs, constant integer operands in a floating
       point expression are already implicitly converted to floating-points.
       Thus, we do prefer to report non-constants such that the diagnostic
       always reports a floating-point operand.  */
    tree type = sval->get_type ();
    if (type && FLOAT_TYPE_P (type) && !m_result)
      m_result = sval;
  }

  void visit_initial_svalue (const initial_svalue *sval) final override
  {
    tree type = sval->get_type ();
    if (type && FLOAT_TYPE_P (type))
      m_result = sval;
  }

private:
  /* Non-null if at least one floating-point operand was found.  */
  const svalue *m_result;
};

/* May complain about uses of floating-point operands in SIZE_IN_BYTES.  */

void
region_model::check_dynamic_size_for_floats (const svalue *size_in_bytes,
					     region_model_context *ctxt) const
{
  gcc_assert (ctxt);

  contains_floating_point_visitor v (size_in_bytes);
  if (const svalue *float_sval = v.get_svalue_to_report ())
	{
	  tree diag_arg = get_representative_tree (float_sval);
	  ctxt->warn (std::make_unique<float_as_size_arg> (diag_arg));
	}
}

/* Return a region describing a heap-allocated block of memory.
   Use CTXT to complain about tainted sizes.

   Reuse an existing heap_allocated_region if it's not being referenced by
   this region_model; otherwise create a new one.

   Optionally (update_state_machine) transitions the pointer pointing to the
   heap_allocated_region from start to assumed non-null.  */

const cluster_region *
region_model::get_or_create_region_for_heap_alloc (const svalue *size_in_bytes,
						   region_model_context *ctxt,
						   bool update_state_machine,
						   const call_details *cd)
{
  /* Determine which regions are referenced in this region_model, so that
     we can reuse an existing heap_allocated_region if it's not in use on
     this path.  */
  auto_bitmap base_regs_in_use;
  get_referenced_base_regions (base_regs_in_use);

  /* Don't reuse regions that are marked as TOUCHED.  */
  for (store::cluster_map_t::iterator iter = m_store.begin ();
       iter != m_store.end (); ++iter)
    if ((*iter).second->touched_p ())
      {
	const region *base_reg = (*iter).first;
	bitmap_set_bit (base_regs_in_use, base_reg->get_id ());
      }

  const cluster_region *reg
    = m_mgr->get_or_create_region_for_heap_alloc (base_regs_in_use);
  if (size_in_bytes)
    if (compat_types_p (size_in_bytes->get_type (), size_type_node))
      set_dynamic_extents (reg, size_in_bytes, ctxt);

	if (update_state_machine && cd)
		{
		  const svalue *ptr_sval
		    = m_mgr->get_ptr_svalue (cd->get_lhs_type (), reg);
		  transition_ptr_sval_non_null (ctxt, ptr_sval);
		}

  return reg;
}

/* Populate OUT_IDS with the set of IDs of those base regions which are
   reachable in this region_model.  */

void
region_model::get_referenced_base_regions (auto_bitmap &out_ids) const
{
  reachable_regions reachable_regs (const_cast<region_model *> (this));
  m_store.for_each_cluster (reachable_regions::init_cluster_cb,
			    &reachable_regs);
  /* Get regions for locals that have explicitly bound values.  */
  for (store::cluster_map_t::iterator iter = m_store.begin ();
       iter != m_store.end (); ++iter)
    {
      const region *base_reg = (*iter).first;
      if (const region *parent = base_reg->get_parent_region ())
	if (parent->get_kind () == RK_FRAME)
	  reachable_regs.add (base_reg, false);
    }

  for (auto &eh_node : m_thrown_exceptions_stack)
    eh_node.add_to_reachable_regions (reachable_regs);
  for (auto &eh_node : m_caught_exceptions_stack)
    eh_node.add_to_reachable_regions (reachable_regs);


  bitmap_clear (out_ids);
  for (auto iter_reg : reachable_regs)
    bitmap_set_bit (out_ids, iter_reg->get_id ());
}

/* Return a new region describing a block of memory allocated within the
   current frame.
   Use CTXT to complain about tainted sizes.  */

const cluster_region *
region_model::create_region_for_alloca (const svalue *size_in_bytes,
					region_model_context *ctxt)
{
  const cluster_region *reg = m_mgr->create_region_for_alloca (m_current_frame);
  if (compat_types_p (size_in_bytes->get_type (), size_type_node))
    set_dynamic_extents (reg, size_in_bytes, ctxt);
  return reg;
}

/* Record that the size of REG is SIZE_IN_BYTES.
   Use CTXT to complain about tainted sizes.  */

void
region_model::set_dynamic_extents (const region *reg,
				   const svalue *size_in_bytes,
				   region_model_context *ctxt)
{
  assert_compat_types (size_in_bytes->get_type (), size_type_node);
  if (ctxt)
    {
      check_dynamic_size_for_taint (reg->get_memory_space (), size_in_bytes,
				    ctxt);
      check_dynamic_size_for_floats (size_in_bytes, ctxt);
    }
  m_dynamic_extents.put (reg, size_in_bytes);
}

/* Get the recording of REG in bytes, or nullptr if no dynamic size was
   recorded.  */

const svalue *
region_model::get_dynamic_extents (const region *reg) const
{
  if (const svalue * const *slot = m_dynamic_extents.get (reg))
    return *slot;
  return nullptr;
}

/* Unset any recorded dynamic size of REG.  */

void
region_model::unset_dynamic_extents (const region *reg)
{
  m_dynamic_extents.remove (reg);
}

/* Visitor that counts the number of uninitialized bites seen
   in bit_vectors.  */

struct uninit_bit_counter : public symbolic::node_visitor
{
  uninit_bit_counter (symbolic::scalar_manager<concrete_bit_size> &mgr)
  : m_num_uninit_bits (&mgr.get_concrete (0_bits))
  {
  }

  bool
  visit_svalue (const svalue &sval) final override
  {
    return symbolic::node_visitor::visit_svalue (sval);
  }

  bool
  visit_bit_vector (const symbolic::bit_vector &bv) final override
  {
    if (!symbolic::node_visitor::visit_bit_vector (bv))
      return false;
    if (auto *p = bv.dyn_cast_poisoned_bit_vector ())
      if (p->get_poison_kind () == poison_kind::uninit)
	m_num_uninit_bits = &(*m_num_uninit_bits + bv.get_size ());
    return true;
  }

  const symbolic_bit_size *m_num_uninit_bits;
};

/* A subclass of pending_diagnostic for complaining about uninitialized data
   being copied across a trust boundary to an untrusted output
   (e.g. copy_to_user infoleaks in the Linux kernel).  */

class exposure_through_uninit_copy
  : public pending_diagnostic_subclass<exposure_through_uninit_copy>
{
public:
  exposure_through_uninit_copy (const region *src_region,
				const region *dest_region,
				const svalue *copied_sval,
				symbolic::node_manager &node_mgr)
  : m_src_region (src_region),
    m_dest_region (dest_region),
    m_copied_sval (copied_sval),
    m_node_mgr (node_mgr)
  {
  }

  const char *get_kind () const final override
  {
    return "exposure_through_uninit_copy";
  }

  bool operator== (const exposure_through_uninit_copy &other) const
  {
    return (m_src_region == other.m_src_region
	    && m_dest_region == other.m_dest_region
	    && m_copied_sval == other.m_copied_sval);
  }

  int get_controlling_option () const final override
  {
    return OPT_Wanalyzer_exposure_through_uninit_copy;
  }

  bool emit (diagnostic_emission_context &ctxt) final override
  {
    /* CWE-200: Exposure of Sensitive Information to an Unauthorized Actor.  */
    ctxt.add_cwe (200);
    memory_space mem_space = get_src_memory_space ();
    bool warned;
    switch (mem_space)
      {
      default:
	warned = ctxt.warn ("potential exposure of sensitive information"
			    " by copying uninitialized data"
			    " across trust boundary");
	break;
      case memory_space::stack:
	warned = ctxt.warn ("potential exposure of sensitive information"
			    " by copying uninitialized data from stack"
			    " across trust boundary");
	break;
      case memory_space::heap:
	warned = ctxt.warn ("potential exposure of sensitive information"
			    " by copying uninitialized data from heap"
			    " across trust boundary");
	break;
      }
    if (warned)
      {
	const location_t loc = ctxt.get_location ();
	inform_number_of_uninit_bits (loc);
	complain_about_uninit_ranges (loc);

	if (mem_space == memory_space::stack)
	  maybe_emit_fixit_hint ();
      }
    return warned;
  }

  bool
  describe_final_event (pretty_printer &pp,
			const evdesc::final_event &) final override
  {
    memory_space mem_space = get_src_memory_space ();
    switch (mem_space)
      {
      default:
	pp_string (&pp, "uninitialized data copied here");
	return true;

      case memory_space::stack:
	pp_string (&pp, "uninitialized data copied from stack here");
	return true;

      case memory_space::heap:
	pp_string (&pp, "uninitialized data copied from heap here");
	return true;
      }
  }

  void mark_interesting_stuff (interesting_t *interest) final override
  {
    if (m_src_region)
      interest->add_region_creation (m_src_region);
  }

  void
  maybe_add_sarif_properties (diagnostics::sarif_object &result_obj)
    const final override
  {
    auto &props = result_obj.get_or_create_properties ();
#define PROPERTY_PREFIX "gcc/-Wanalyzer-exposure-through-uninit-copy/"
    props.set (PROPERTY_PREFIX "src_region", m_src_region->to_json ());
    props.set (PROPERTY_PREFIX "dest_region", m_dest_region->to_json ());
    props.set (PROPERTY_PREFIX "copied_sval", m_copied_sval->to_json ());
#undef PROPERTY_PREFIX
  }

private:
  memory_space
  get_src_memory_space () const
  {
    return (m_src_region
	    ? m_src_region->get_memory_space ()
	    : memory_space::unknown);
  }

  const symbolic_bit_size &
  calc_num_uninit_bits () const
  {
    auto &bit_mgr = m_node_mgr.get_scalars ().get_bits ();
    uninit_bit_counter v (bit_mgr);
    m_copied_sval->accept_node_visitor (v);
    return *v.m_num_uninit_bits;
  }

  void inform_number_of_uninit_bits (location_t loc) const
  {
    auto &num_uninit_bits = calc_num_uninit_bits ();
    concrete_bit_size conc_num_uninit_bits;
    if (!concrete_from_symbolic (num_uninit_bits, &conc_num_uninit_bits))
      return;
    concrete_byte_size conc_num_uninit_bytes;
    if (maybe_bytes_from_bits (conc_num_uninit_bits, &conc_num_uninit_bytes))
      {
	/* Express in bytes.  */
	if (conc_num_uninit_bytes == 1_byte)
	  inform (loc, "1 byte is uninitialized");
	else
	  {
	    pp_element_integer e_num_bytes
	      (conc_num_uninit_bytes.get_integer ());
	    inform (loc,
		    "%e bytes are uninitialized", &e_num_bytes);
	  }
      }
    else
      {
	/* Express in bits.  */
	if (conc_num_uninit_bits == 1_bit)
	  inform (loc, "1 bit is uninitialized");
	else
	  {
	    pp_element_integer e_num_bits
	      (conc_num_uninit_bits.get_integer ());
	    inform (loc,
		    "%e bits are uninitialized", &e_num_bits);
	  }
      }
  }

  bool
  get_uninit_ranges (std::vector<concrete_bit_range> *out) const
  {
    auto *sval_from_bv = m_copied_sval->dyn_cast_svalue_from_bit_vector ();
    if (!sval_from_bv)
      return false;
    auto &bv = sval_from_bv->get_bit_vector ();
    /* Find keys for uninit svals.  */
    if (auto *p = bv.dyn_cast_poisoned_bit_vector ())
      {
	if (p->get_poison_kind () == poison_kind::uninit)
	  {
	    concrete_bit_size bit_size;
	    if (!concrete_from_symbolic (p->get_size (), &bit_size))
	      return false;
	    out->push_back (concrete_bit_range (0_bits, bit_size));
	    return true;
	  }
      }
    else if (auto *concat = bv.dyn_cast_concat_bit_vector ())
      {
	concrete_bit_offset start_offset (0_bits);
	for (auto iter : *concat)
	  {
	    concrete_bit_size bit_size;
	    if (!concrete_from_symbolic (iter->get_size (), &bit_size))
	      return false;
	    if (auto *p = iter->dyn_cast_poisoned_bit_vector ())
	      if (p->get_poison_kind () == poison_kind::uninit)
		out->push_back (concrete_bit_range (start_offset, bit_size));
	    start_offset += bit_size;
	  }
	return true;
      }
    return false;
  }

  void complain_about_uninit_ranges (location_t loc) const
  {
    std::vector<concrete_bit_range> uninit_bit_ranges;
    if (!get_uninit_ranges (&uninit_bit_ranges))
      return;

    std::unique_ptr<record_layout> layout;

    tree type = m_copied_sval->get_type ();
    if (type && TREE_CODE (type) == RECORD_TYPE)
      {
	layout = std::make_unique<record_layout> (type);

	if (0)
	  layout->dump ();
      }

    for (auto &bits : uninit_bit_ranges)
      {
	concrete_bit_offset start_bit = bits.get_start_offset ();
	concrete_bit_offset next_bit = bits.get_next_offset ();
	complain_about_uninit_range (loc, start_bit, next_bit,
				     layout.get ());
      }
  }

  void complain_about_uninit_range (location_t loc,
				    concrete_bit_offset start_bit,
				    concrete_bit_offset next_bit,
				    const record_layout *layout) const
  {
    if (layout)
      {
	while (start_bit < next_bit)
	  {
	    if (const record_layout::item *item
		  = layout->get_item_at (start_bit))
	      {
		gcc_assert (start_bit >= item->get_start_offset ());
		gcc_assert (start_bit < item->get_next_offset ());
		if (item->get_start_offset () == start_bit
		    && item->get_next_offset () <= next_bit)
		  complain_about_fully_uninit_item (*item);
		else
		  complain_about_partially_uninit_item (*item);
		start_bit = item->get_next_offset ();
		continue;
	      }
	    else
	      break;
	  }
      }

    if (start_bit >= next_bit)
      return;

    concrete_byte_offset start_byte;
    concrete_byte_offset next_byte;
    if (maybe_bytes_from_bits (start_bit, &start_byte)
	&& maybe_bytes_from_bits (next_bit, &next_byte))
      {
	/* Express in bytes.  */
	concrete_byte_offset last_byte = next_byte - 1_byte;
	pp_element_integer e_start_byte (start_byte.get_integer ());
	pp_element_integer e_last_byte (last_byte.get_integer ());
	if (last_byte == start_byte)
	  inform (loc,
		  "byte %e is uninitialized",
		  &e_start_byte);
	else
	  inform (loc,
		  "bytes %e - %e are uninitialized",
		  &e_start_byte, &e_last_byte);
      }
    else
      {
	/* Express in bits.  */
	concrete_bit_offset last_bit = next_bit - 1_bit;
	pp_element_integer e_start_bit (start_bit.get_integer ());
	pp_element_integer e_last_bit (last_bit.get_integer ());
	if (last_bit == start_bit)
	  inform (loc,
		  "bit %e is uninitialized",
		  &e_start_bit);
	else
	  inform (loc,
		  "bits %e - %e are uninitialized",
		  &e_start_bit, &e_last_bit);
      }
  }

  static void
  complain_about_fully_uninit_item (const record_layout::item &item)
  {
    const_tree field = item.m_field;
    concrete_bit_size num_bits = item.m_bit_range.get_size ();
    if (item.m_is_padding)
      {
	concrete_byte_size num_bytes;
	if (maybe_bytes_from_bits (num_bits, &num_bytes))
	  {
	    /* Express in bytes.  */
	    if (num_bytes == 1_byte)
	      inform (DECL_SOURCE_LOCATION (field),
		      "padding after field %qD is uninitialized (1 byte)",
		      field);
	    else
	      {
		pp_element_integer e_num_bytes (num_bytes.get_integer ());
		inform (DECL_SOURCE_LOCATION (field),
			"padding after field %qD is uninitialized (%e bytes)",
			field, &e_num_bytes);
	      }
	  }
	else
	  {
	    /* Express in bits.  */
	    if (num_bits == 1_bit)
	      inform (DECL_SOURCE_LOCATION (field),
		      "padding after field %qD is uninitialized (1 bit)",
		      field);
	    else
	      {
		pp_element_integer e_num_bits (num_bits.get_integer ());
		inform (DECL_SOURCE_LOCATION (field),
			"padding after field %qD is uninitialized (%e bits)",
			field, &e_num_bits);
	      }
	  }
      }
    else
      {
	concrete_byte_size num_bytes;
	if (maybe_bytes_from_bits (num_bits, &num_bytes))
	  {
	    /* Express in bytes.  */
	    if (num_bytes == 1_byte)
	      inform (DECL_SOURCE_LOCATION (field),
		      "field %qD is uninitialized (1 byte)", field);
	    else
	      {
		pp_element_integer e_num_bytes (num_bytes.get_integer ());
		inform (DECL_SOURCE_LOCATION (field),
			"field %qD is uninitialized (%e bytes)",
			field, &e_num_bytes);
	      }
	  }
	else
	  {
	    /* Express in bits.  */
	    if (num_bits == 1_bit)
	      inform (DECL_SOURCE_LOCATION (field),
		      "field %qD is uninitialized (1 bit)", field);
	    else
	      {
		pp_element_integer e_num_bits (num_bits.get_integer ());
		inform (DECL_SOURCE_LOCATION (field),
			"field %qD is uninitialized (%e bits)",
			field, &e_num_bits);
	      }
	  }
      }
  }

  static void
  complain_about_partially_uninit_item (const record_layout::item &item)
  {
    const_tree field = item.m_field;
    if (item.m_is_padding)
      inform (DECL_SOURCE_LOCATION (field),
	      "padding after field %qD is partially uninitialized",
	      field);
    else
      inform (DECL_SOURCE_LOCATION (field),
	      "field %qD is partially uninitialized",
	      field);
    /* TODO: ideally we'd describe what parts are uninitialized.  */
  }

  void maybe_emit_fixit_hint () const
  {
    if (tree decl = m_src_region->maybe_get_decl ())
      {
	gcc_rich_location hint_richloc (DECL_SOURCE_LOCATION (decl));
	hint_richloc.add_fixit_insert_after (" = {0}");
	inform (&hint_richloc,
		"suggest forcing zero-initialization by"
		" providing a %<{0}%> initializer");
      }
  }

private:
  const region *m_src_region;
  const region *m_dest_region;
  const svalue *m_copied_sval;
  symbolic::node_manager &m_node_mgr;
};

/* Return true if any part of SVAL is uninitialized.  */

static bool
contains_uninit_p (const svalue *sval)
{
  poison_finder v;
  sval->accept_node_visitor (v);
  if (!v.m_found_poison)
    return false;
  return v.m_pkind == poison_kind::uninit;
}

/* Function for use by plugins when simulating writing data through a
   pointer to an "untrusted" region DST_REG (and thus crossing a security
   boundary), such as copying data to user space in an OS kernel.

   Check that COPIED_SVAL is fully initialized.  If not, complain about
   an infoleak to CTXT.

   SRC_REG can be nullptr; if non-NULL it is used as a hint in the diagnostic
   as to where COPIED_SVAL came from.  */

void
region_model::maybe_complain_about_infoleak (const region *dst_reg,
					     const svalue *copied_sval,
					     const region *src_reg,
					     region_model_context *ctxt)
{
  /* Check for exposure.  */
  if (contains_uninit_p (copied_sval))
    {
      auto &node_mgr = get_manager ()->get_node_manager ();
      ctxt->warn
	(std::make_unique<exposure_through_uninit_copy> (src_reg,
							 dst_reg,
							 copied_sval,
							 node_mgr));
    }
}

/* Set errno to a positive symbolic int, as if some error has occurred.  */

void
region_model::set_errno (const call_details &cd)
{
  const region *errno_reg = m_mgr->get_errno_region ();
  conjured_purge p (this, cd.get_ctxt ());
  const svalue *new_errno_sval
    = m_mgr->get_or_create_conjured_svalue (integer_type_node,
					    &cd.get_call_stmt (),
					    errno_reg, p);
  const svalue *zero
    = m_mgr->get_or_create_int_cst (integer_type_node, 0);
  add_constraint (new_errno_sval, GT_EXPR, zero, cd.get_ctxt ());
  set_value (errno_reg, new_errno_sval, cd.get_ctxt ());
}

// class region_model_context

bool
region_model_context::
warn (std::unique_ptr<pending_diagnostic> d,
      std::unique_ptr<pending_location::fixer_for_epath> ploc_fixer)
{
  pending_location ploc (get_pending_location_for_diag ());
  ploc.m_fixer_for_epath = std::move (ploc_fixer);
  return warn_at (std::move (d), std::move (ploc));
}

/* class noop_region_model_context : public region_model_context.  */

void
noop_region_model_context::add_note (std::unique_ptr<pending_note>)
{
}

void
noop_region_model_context::add_event (std::unique_ptr<checker_event>)
{
}

void
noop_region_model_context::bifurcate (std::unique_ptr<custom_edge_info>)
{
}

void
noop_region_model_context::terminate_path ()
{
}

/* class region_model_context_decorator : public region_model_context.  */

void
region_model_context_decorator::add_event (std::unique_ptr<checker_event> event)
{
  if (m_inner)
    m_inner->add_event (std::move (event));
}

/* struct model_merger.  */

/* Return true if it's OK to merge SVAL with other svalues.  */

bool
model_merger::mergeable_svalue_p (const svalue *sval) const
{
  if (m_ext_state)
    {
      /* Reject merging svalues that have non-purgeable sm-state,
	 to avoid falsely reporting memory leaks by merging them
	 with something else.  For example, given a local var "p",
	 reject the merger of a:
	   store_a mapping "p" to a malloc-ed ptr
	 with:
	   store_b mapping "p" to a NULL ptr.  */
      if (m_state_a)
	if (!m_state_a->can_purge_p (*m_ext_state, sval))
	  return false;
      if (m_state_b)
	if (!m_state_b->can_purge_p (*m_ext_state, sval))
	  return false;
    }
  return true;
}

/* Return true if it's OK to merge BV with other bit vectors.  */

bool
model_merger::mergeable_bit_vector_p (const symbolic::bit_vector &bv) const
{
  if (auto *from_sval = bv.dyn_cast_bit_vector_from_svalue ())
    return mergeable_svalue_p (&from_sval->get_svalue ());

  return true;
}

/* Mark WIDENING_SVAL as changing meaning during the merge.  */

void
model_merger::on_widening_reuse (const widening_svalue *widening_sval)
{
  m_svals_changing_meaning.add (widening_sval);
}

} // namespace ana

// class rejected_constraint

std::unique_ptr<json::object>
rejected_constraint::make_base_json (const char *kind) const
{
  auto obj = std::make_unique<json::object> ();
  obj->set_string ("kind", kind);
  obj->set<json::object> ("region_model", m_model.to_json ());
  return obj;
}

/* class rejected_op_constraint : public rejected_constraint.  */

void
rejected_op_constraint::dump_to_pp (pretty_printer *pp) const
{
  region_model m (m_model);
  m_lhs->dump_to_pp (pp, true);
  pp_printf (pp, " %s ", op_symbol_code (m_op));
  m_rhs->dump_to_pp (pp, true);
}

std::unique_ptr<json::object>
rejected_op_constraint::to_json () const
{
  auto obj = rejected_constraint::make_base_json ("rejected_op_constraint");
  obj->set<json::value> ("lhs", m_lhs->to_json ());
  obj->set_string ("op", op_symbol_code (m_op));
  obj->set<json::value> ("rhs", m_rhs->to_json ());
  return obj;
}

/* class rejected_default_case : public rejected_constraint.  */

void
rejected_default_case::dump_to_pp (pretty_printer *pp) const
{
  pp_string (pp, "implicit default for enum");
}

std::unique_ptr<json::object>
rejected_default_case::to_json () const
{
  return rejected_constraint::make_base_json ("rejected_default_case");
}

/* class rejected_ranges_constraint : public rejected_constraint.  */

void
rejected_ranges_constraint::dump_to_pp (pretty_printer *pp) const
{
  region_model m (m_model);
  const svalue *sval = m.get_rvalue (m_expr, nullptr);
  sval->dump_to_pp (pp, true);
  pp_string (pp, " in ");
  m_ranges->dump_to_pp (pp, true);
}

std::unique_ptr<json::object>
rejected_ranges_constraint::to_json () const
{
  auto obj = rejected_constraint::make_base_json ("rejected_ranges_constraint");
  if (m_expr)
    obj->set ("expr", tree_to_json (m_expr));
  obj->set<json::value> ("ranges", m_ranges->to_json ());
  return obj;
}

/* class engine.  */

/* engine's ctor.  */

engine::engine (symbolic::node_manager &node_mgr,
		const supergraph *sg)
: m_node_mgr (node_mgr),
  m_sg (sg)
{
}

/* Dump the managed objects by class to LOGGER, and the per-class totals.  */

void
engine::log_stats (logger *logger) const
{
  m_node_mgr.log_stats (logger, true);
}

namespace ana {

#if CHECKING_P

namespace selftest {

/* Build a constant tree of the given type from STR.  */

static tree
build_real_cst_from_string (tree type, const char *str)
{
  REAL_VALUE_TYPE real;
  real_from_string (&real, str);
  return build_real (type, real);
}

/* Append various "interesting" constants to OUT (e.g. NaN).  */

static void
append_interesting_constants (auto_vec<tree> *out)
{
  out->safe_push (integer_zero_node);
  out->safe_push (build_int_cst (integer_type_node, 42));
  out->safe_push (build_int_cst (unsigned_type_node, 0));
  out->safe_push (build_int_cst (unsigned_type_node, 42));
  out->safe_push (build_real_cst_from_string (float_type_node, "QNaN"));
  out->safe_push (build_real_cst_from_string (float_type_node, "-QNaN"));
  out->safe_push (build_real_cst_from_string (float_type_node, "SNaN"));
  out->safe_push (build_real_cst_from_string (float_type_node, "-SNaN"));
  out->safe_push (build_real_cst_from_string (float_type_node, "0.0"));
  out->safe_push (build_real_cst_from_string (float_type_node, "-0.0"));
  out->safe_push (build_real_cst_from_string (float_type_node, "Inf"));
  out->safe_push (build_real_cst_from_string (float_type_node, "-Inf"));
}

/* Verify that tree_cmp is a well-behaved comparator for qsort, even
   if the underlying constants aren't comparable.  */

static void
test_tree_cmp_on_constants ()
{
  auto_vec<tree> csts;
  append_interesting_constants (&csts);

  /* Try sorting every triple. */
  const unsigned num = csts.length ();
  for (unsigned i = 0; i < num; i++)
    for (unsigned j = 0; j < num; j++)
      for (unsigned k = 0; k < num; k++)
	{
	  auto_vec<tree> v (3);
	  v.quick_push (csts[i]);
	  v.quick_push (csts[j]);
	  v.quick_push (csts[k]);
	  v.qsort (tree_cmp);
	}
}

/* Implementation detail of the ASSERT_CONDITION_* macros.  */

void
assert_condition (const location &loc,
		  region_model &model,
		  const svalue *lhs, tree_code op, const svalue *rhs,
		  tristate expected)
{
  tristate actual = model.eval_condition (lhs, op, rhs);
  ASSERT_EQ_AT (loc, actual, expected);
}

/* Implementation detail of the ASSERT_CONDITION_* macros.  */

void
assert_condition (const location &loc,
		  region_model &model,
		  tree lhs, tree_code op, tree rhs,
		  tristate expected)
{
  tristate actual = model.eval_condition (lhs, op, rhs, nullptr);
  ASSERT_EQ_AT (loc, actual, expected);
}

/* Implementation detail of ASSERT_DUMP_TREE_EQ.  */

static void
assert_dump_tree_eq (const location &loc, tree t, const char *expected)
{
  auto_fix_quotes sentinel;
  pretty_printer pp;
  pp_format_decoder (&pp) = default_tree_printer;
  dump_tree (&pp, t);
  ASSERT_STREQ_AT (loc, pp_formatted_text (&pp), expected);
}

/* Assert that dump_tree (T) is EXPECTED.  */

#define ASSERT_DUMP_TREE_EQ(T, EXPECTED) \
  SELFTEST_BEGIN_STMT							\
  assert_dump_tree_eq ((SELFTEST_LOCATION), (T), (EXPECTED)); \
  SELFTEST_END_STMT

/* Smoketest for region_model::dump_to_pp.  */

static void
test_dump ()
{
  symbolic::node_manager node_mgr;
  region_model model (node_mgr);

  text_art::ascii_theme theme;
  pretty_printer pp;
  symbolic::dump_node_tree_to_pp<region_model> (model, &theme, &pp,
						false, false);
  ASSERT_STREQ ("Region Model\n"
		"`- Store\n"
		"   `- m_called_unknown_fn: false\n",
		pp_formatted_text (&pp));
}

/* Verify usage of a struct.  */

static void
test_struct ()
{
  coord_test ct;

  tree c = build_global_decl ("c", ct.m_coord_type);
  tree c_x = build3 (COMPONENT_REF, TREE_TYPE (ct.m_x_field),
		     c, ct.m_x_field, NULL_TREE);
  tree c_y = build3 (COMPONENT_REF, TREE_TYPE (ct.m_y_field),
		     c, ct.m_y_field, NULL_TREE);

  tree int_17 = build_int_cst (integer_type_node, 17);
  tree int_m3 = build_int_cst (integer_type_node, -3);

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  auto &bit_mgr = node_mgr.get_scalars ().get_bits ();
  region_model model (node_mgr);
  /* Set fields in order y, then x.  */
  model.set_value (c_y, int_m3, nullptr);
  model.set_value (c_x, int_17, nullptr);

  const region *c_reg = model.get_lvalue (c, nullptr);

  diagnostics::markup::lowering_options opts;
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*c_reg, opts, "c");

  auto int_size_bits = concrete_bit_size (INT_TYPE_SIZE);
  auto int_size_bytes = concrete_byte_size (INT_TYPE_SIZE / BITS_PER_UNIT);

  /* Verify offsets/pointers for "c.x".  */
  {
    const region *c_x_reg = model.get_lvalue (c_x, nullptr);

    ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*c_x_reg, opts, "c.x");

    ASSERT_SAME_SYMBOLIC_NODE
      (c_x_reg->maybe_get_bit_offset_relative_to_parent (mgr),
       &node_mgr.get_scalars ().get_bits ().get_concrete (0_bits));

    ASSERT_SAME_SYMBOLIC_NODE
      (c_x_reg->maybe_get_byte_offset_relative_to_parent (mgr),
       &node_mgr.get_scalars ().get_bytes ().get_concrete (0_bytes));

    auto sym_ptr = c_x_reg->get_pointer (mgr);
    ASSERT_SAME_SYMBOLIC_NODE (sym_ptr.get_cluster_region (),
			*c_reg);
    ASSERT_SAME_SYMBOLIC_NODE
      (sym_ptr.get_byte_offset (),
       node_mgr.get_scalars ().get_bytes ().get_concrete (0_bytes));

    ASSERT_EQ (c_reg->get_pointer (mgr), c_x_reg->get_pointer (mgr));

    auto mem_range = c_x_reg->get_memory_range (mgr);
    ASSERT_SAME_SYMBOLIC_NODE (mem_range.get_cluster_region (), *c_reg);
    ASSERT_EQ
      (mem_range.get_bit_range (),
       symbolic_from_concrete (concrete_bit_range (0_bits, int_size_bits),
			       bit_mgr));
    ASSERT_SAME_SYMBOLIC_NODE
      (model.maybe_get_region_for_mem_range (mem_range, TREE_TYPE (c_x)),
       c_x_reg);
  }

  /* Verify offsets/pointers for "c.y".  */
  {
    const region *c_y_reg = model.get_lvalue (c_y, nullptr);

    ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*c_y_reg, opts, "c.y");

    ASSERT_SAME_SYMBOLIC_NODE
      (c_y_reg->maybe_get_bit_offset_relative_to_parent (mgr),
       &node_mgr.get_scalars ().get_bits ().get_concrete (int_size_bits));

    ASSERT_SAME_SYMBOLIC_NODE
      (c_y_reg->maybe_get_byte_offset_relative_to_parent (mgr),
       &node_mgr.get_scalars ().get_bytes ().get_concrete (int_size_bytes));

    auto sym_ptr = c_y_reg->get_pointer (mgr);
    ASSERT_SAME_SYMBOLIC_NODE (sym_ptr.get_cluster_region (),
			       *c_reg);
    ASSERT_SAME_SYMBOLIC_NODE
      (sym_ptr.get_byte_offset (),
       node_mgr.get_scalars ().get_bytes ().get_concrete (int_size_bytes));

    ASSERT_NE (c_reg->get_pointer (mgr), c_y_reg->get_pointer (mgr));

    ASSERT_SAME_SYMBOLIC_NODE
      (model.maybe_get_region_for_mem_range (c_y_reg->get_memory_range (mgr),
					     TREE_TYPE (c_x)),
       c_y_reg);

    auto mem_range = c_y_reg->get_memory_range (mgr);
    ASSERT_SAME_SYMBOLIC_NODE (mem_range.get_cluster_region (), *c_reg);
    ASSERT_EQ
      (mem_range.get_bit_range (),
       symbolic_from_concrete (concrete_bit_range (int_size_bits,
						   int_size_bits),
			       bit_mgr));
    ASSERT_SAME_SYMBOLIC_NODE
      (model.maybe_get_region_for_mem_range (mem_range, TREE_TYPE (c_y)),
       c_y_reg);
  }
}

/* Verify usage of an array element.  */

static void
test_array_1 ()
{
  tree tlen = size_int (10);
  tree arr_type = build_array_type (char_type_node, build_index_type (tlen));

  tree a = build_global_decl ("a", arr_type);

  symbolic::node_manager node_mgr;
  region_model model (node_mgr);
  tree int_0 = integer_zero_node;
  tree a_0 = build4 (ARRAY_REF, char_type_node,
		     a, int_0, NULL_TREE, NULL_TREE);
  tree char_A = build_int_cst (char_type_node, 'A');
  model.set_value (a_0, char_A, nullptr);

  diagnostics::markup::lowering_options opts;
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*model.get_lvalue (a_0, nullptr),
				       opts,
				       "a[0]");
}

/* Verify that region_model::get_representative_tree works as expected.  */

static void
test_get_representative_tree ()
{
  symbolic::node_manager node_mgr;

  /* STRING_CST.  */
  {
    tree string_cst = build_string (4, "foo");
    region_model m (node_mgr);
    const svalue *str_sval = m.get_rvalue (string_cst, nullptr);
    tree rep = m.get_representative_tree (str_sval);
    ASSERT_EQ (rep, string_cst);
  }

  /* String literal.  */
  {
    tree string_cst_ptr = build_string_literal (4, "foo");
    region_model m (node_mgr);
    const svalue *str_sval = m.get_rvalue (string_cst_ptr, nullptr);
    tree rep = m.get_representative_tree (str_sval);
    ASSERT_DUMP_TREE_EQ (rep, "\"foo\"");
  }

  /* Value of an element within an array.  */
  {
    tree tlen = size_int (10);
    tree arr_type = build_array_type (char_type_node, build_index_type (tlen));
    tree a = build_global_decl ("a", arr_type);
    placeholder_svalue test_sval (node_mgr.alloc_node_id (),
				  char_type_node, "test value");

    /* Value of a[3].  */
    {
      test_region_model_context ctxt;
      region_model model (node_mgr);
      tree int_3 = build_int_cst (integer_type_node, 3);
      tree a_3 = build4 (ARRAY_REF, char_type_node,
			 a, int_3, NULL_TREE, NULL_TREE);
      const region *a_3_reg = model.get_lvalue (a_3, &ctxt);
      model.set_value (a_3_reg, &test_sval, &ctxt);
      tree rep = model.get_representative_tree (&test_sval);
      ASSERT_DUMP_TREE_EQ (rep, "a[3]");
    }

    /* Value of a[0].  */
    {
      test_region_model_context ctxt;
      region_model model (node_mgr);
      tree idx = integer_zero_node;
      tree a_0 = build4 (ARRAY_REF, char_type_node,
			 a, idx, NULL_TREE, NULL_TREE);
      const region *a_0_reg = model.get_lvalue (a_0, &ctxt);
      model.set_value (a_0_reg, &test_sval, &ctxt);
      tree rep = model.get_representative_tree (&test_sval);
      ASSERT_DUMP_TREE_EQ (rep, "a[0]");
    }
  }

  /* Value of a field within a struct.  */
  {
    coord_test ct;

    tree c = build_global_decl ("c", ct.m_coord_type);
    tree c_x = build3 (COMPONENT_REF, TREE_TYPE (ct.m_x_field),
		       c, ct.m_x_field, NULL_TREE);
    tree c_y = build3 (COMPONENT_REF, TREE_TYPE (ct.m_y_field),
		       c, ct.m_y_field, NULL_TREE);

    test_region_model_context ctxt;

    /* Value of initial field.  */
    {
      region_model m (node_mgr);
      const region *c_x_reg = m.get_lvalue (c_x, &ctxt);
      placeholder_svalue test_sval_x (node_mgr.alloc_node_id (),
				      integer_type_node, "test x val");
      m.set_value (c_x_reg, &test_sval_x, &ctxt);
      tree rep = m.get_representative_tree (&test_sval_x);
      ASSERT_DUMP_TREE_EQ (rep, "c.x");
    }

    /* Value of non-initial field.  */
    {
      region_model m (node_mgr);
      const region *c_y_reg = m.get_lvalue (c_y, &ctxt);
      placeholder_svalue test_sval_y (node_mgr.alloc_node_id (),
				      integer_type_node, "test y val");
      m.set_value (c_y_reg, &test_sval_y, &ctxt);
      tree rep = m.get_representative_tree (&test_sval_y);
      ASSERT_DUMP_TREE_EQ (rep, "c.y");
    }
  }

  /* Value of a single field within a struct,
     so sizeof(field) == sizeof(struct).
  */
  {
    /* Consider:
       | struct foo {
       |   void *ptr;
       | };
       | c.ptr = VAL;
    */
    tree t_field_ptr = build_decl (UNKNOWN_LOCATION, FIELD_DECL,
				   get_identifier ("ptr"), ptr_type_node);
    tree t_struct_foo_type = make_test_compound_type ("foo", true, {t_field_ptr});
    tree c = build_global_decl ("c", t_struct_foo_type);
    tree c_ptr = build3 (COMPONENT_REF, TREE_TYPE (t_field_ptr),
			 c, t_field_ptr, NULL_TREE);

    test_region_model_context ctxt;

    /* Value of single field.  */
    region_model m (node_mgr);
    const region *c_ptr_reg = m.get_lvalue (c_ptr, &ctxt);
    placeholder_svalue test_val (node_mgr.alloc_node_id (),
				 ptr_type_node, "test val");
    m.set_value (c_ptr_reg, &test_val, &ctxt);
    tree rep = m.get_representative_tree (&test_val);
    ASSERT_DUMP_TREE_EQ (rep, "c.ptr");
  }
}

/* Verify that calling region_model::get_rvalue repeatedly on the same
   tree constant retrieves the same svalue *.  */

static void
test_unique_constants ()
{
  tree int_0 = integer_zero_node;
  tree int_42 = build_int_cst (integer_type_node, 42);

  test_region_model_context ctxt;
  symbolic::node_manager node_mgr;
  region_model model (node_mgr);
  ASSERT_EQ (model.get_rvalue (int_0, &ctxt), model.get_rvalue (int_0, &ctxt));
  ASSERT_EQ (model.get_rvalue (int_42, &ctxt),
	     model.get_rvalue (int_42, &ctxt));
  ASSERT_NE (model.get_rvalue (int_0, &ctxt), model.get_rvalue (int_42, &ctxt));
  ASSERT_EQ (ctxt.get_num_diagnostics (), 0);

  diagnostics::markup::lowering_options opts;
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*model.get_rvalue (int_42, &ctxt),
				       opts,
				       "42");

  /* A "(const int)42" will be a different tree from "(int)42)"...  */
  tree const_int_type_node
    = build_qualified_type (integer_type_node, TYPE_QUAL_CONST);
  tree const_int_42 = build_int_cst (const_int_type_node, 42);
  ASSERT_NE (int_42, const_int_42);
  /* It should have a different const_svalue.  */
  const svalue *int_42_sval = model.get_rvalue (int_42, &ctxt);
  const svalue *const_int_42_sval = model.get_rvalue (const_int_42, &ctxt);
  ASSERT_NE (int_42_sval, const_int_42_sval);
  /* But they should compare as equal.  */
  ASSERT_CONDITION_TRUE (model, int_42_sval, EQ_EXPR, const_int_42_sval);
  ASSERT_CONDITION_FALSE (model, int_42_sval, NE_EXPR, const_int_42_sval);
}

/* Verify that each type gets its own singleton unknown_svalue within a
   region_model_manager, and that NULL_TREE gets its own singleton.  */

static void
test_unique_unknowns ()
{
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  const svalue *unknown_int
    = mgr.get_or_create_unknown_svalue (integer_type_node);
  /* Repeated calls with the same type should get the same "unknown"
     svalue.  */
  const svalue *unknown_int_2
    = mgr.get_or_create_unknown_svalue (integer_type_node);
  ASSERT_EQ (unknown_int, unknown_int_2);

  /* Different types (or the NULL type) should have different
     unknown_svalues.  */
  const svalue *unknown_NULL_type = mgr.get_or_create_unknown_svalue (nullptr);
  ASSERT_NE (unknown_NULL_type, unknown_int);

  /* Repeated calls with NULL for the type should get the same "unknown"
     svalue.  */
  const svalue *unknown_NULL_type_2 = mgr.get_or_create_unknown_svalue (nullptr);
  ASSERT_EQ (unknown_NULL_type, unknown_NULL_type_2);

  diagnostics::markup::lowering_options opts;
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*unknown_int, opts, "unknown");
}

/* Verify that initial_svalue are handled as expected.  */

static void
test_initial_svalue_folding ()
{
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  tree x = build_global_decl ("x", integer_type_node);
  tree y = build_global_decl ("y", integer_type_node);

  test_region_model_context ctxt;
  region_model model (node_mgr);
  const svalue *x_init = model.get_rvalue (x, &ctxt);
  const svalue *y_init = model.get_rvalue (y, &ctxt);
  ASSERT_NE (x_init, y_init);
  const region *x_reg = model.get_lvalue (x, &ctxt);
  ASSERT_SAME_SYMBOLIC_NODE (x_init,
			     mgr.get_or_create_initial_value (x_reg));

  diagnostics::markup::lowering_options opts;
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*x_init, opts, "x");
}

/* Verify that unary ops are folded as expected.  */

static void
test_unaryop_svalue_folding ()
{
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();

  tree x = build_global_decl ("x", integer_type_node);
  tree y = build_global_decl ("y", integer_type_node);

  test_region_model_context ctxt;
  region_model model (node_mgr);
  const svalue *x_init = model.get_rvalue (x, &ctxt);
  const svalue *y_init = model.get_rvalue (y, &ctxt);
  const region *x_reg = model.get_lvalue (x, &ctxt);
  ASSERT_SAME_SYMBOLIC_NODE (x_init,
			     mgr.get_or_create_initial_value (x_reg));

  /* "(int)x" -> "x".  */
  ASSERT_EQ (x_init, mgr.get_or_create_cast (integer_type_node, x_init));

  /* "(void *)x" -> something other than "x".  */
  ASSERT_NE (x_init, mgr.get_or_create_cast (ptr_type_node, x_init));

  /* "!(x == y)" -> "x != y".  */
  ASSERT_EQ (mgr.get_or_create_unaryop
	       (boolean_type_node, TRUTH_NOT_EXPR,
		mgr.get_or_create_binop (boolean_type_node, EQ_EXPR,
					 x_init, y_init)),
	     mgr.get_or_create_binop (boolean_type_node, NE_EXPR,
				      x_init, y_init));
  /* "!(x > y)" -> "x <= y".  */
  ASSERT_EQ (mgr.get_or_create_unaryop
	       (boolean_type_node, TRUTH_NOT_EXPR,
		mgr.get_or_create_binop (boolean_type_node, GT_EXPR,
					 x_init, y_init)),
	     mgr.get_or_create_binop (boolean_type_node, LE_EXPR,
				      x_init, y_init));
}

/* Verify that binops on constant svalues are folded.  */

static void
test_binop_svalue_folding ()
{
#define NUM_CSTS 10
  tree cst_int[NUM_CSTS];
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  const svalue *cst_sval[NUM_CSTS];
  for (int i = 0; i < NUM_CSTS; i++)
    {
      cst_int[i] = build_int_cst (integer_type_node, i);
      cst_sval[i] = mgr.get_or_create_constant_svalue (cst_int[i]);
      ASSERT_EQ (cst_sval[i]->get_kind (), SK_CONSTANT);
      ASSERT_EQ (cst_sval[i]->maybe_get_constant (), cst_int[i]);
    }

  for (int i = 0; i < NUM_CSTS; i++)
    for (int j = 0; j < NUM_CSTS; j++)
      {
	if (i != j)
	  ASSERT_NE (cst_sval[i], cst_sval[j]);
	if (i + j < NUM_CSTS)
	  {
	    const svalue *sum
	      = mgr.get_or_create_binop (integer_type_node, PLUS_EXPR,
					 cst_sval[i], cst_sval[j]);
	    ASSERT_EQ (sum, cst_sval[i + j]);
	  }
	if (i - j >= 0)
	  {
	    const svalue *difference
	      = mgr.get_or_create_binop (integer_type_node, MINUS_EXPR,
					 cst_sval[i], cst_sval[j]);
	    ASSERT_EQ (difference, cst_sval[i - j]);
	  }
	if (i * j < NUM_CSTS)
	  {
	    const svalue *product
	      = mgr.get_or_create_binop (integer_type_node, MULT_EXPR,
					 cst_sval[i], cst_sval[j]);
	    ASSERT_EQ (product, cst_sval[i * j]);
	  }
	const svalue *eq = mgr.get_or_create_binop (integer_type_node, EQ_EXPR,
					       cst_sval[i], cst_sval[j]);
	ASSERT_EQ (eq, i == j ? cst_sval[1] : cst_sval [0]);
	const svalue *neq = mgr.get_or_create_binop (integer_type_node, NE_EXPR,
						cst_sval[i], cst_sval[j]);
	ASSERT_EQ (neq, i != j ? cst_sval[1] : cst_sval [0]);
	// etc
      }

  tree x = build_global_decl ("x", integer_type_node);

  test_region_model_context ctxt;
  region_model model (node_mgr);
  const svalue *x_init = model.get_rvalue (x, &ctxt);

  /* PLUS_EXPR folding.  */
  const svalue *x_init_plus_zero
    = mgr.get_or_create_binop (integer_type_node, PLUS_EXPR,
			       x_init, cst_sval[0]);
  ASSERT_EQ (x_init_plus_zero, x_init);
  const svalue *zero_plus_x_init
    = mgr.get_or_create_binop (integer_type_node, PLUS_EXPR,
			       cst_sval[0], x_init);
  ASSERT_EQ (zero_plus_x_init, x_init);

  /* MULT_EXPR folding.  */
  const svalue *x_init_times_zero
    = mgr.get_or_create_binop (integer_type_node, MULT_EXPR,
			       x_init, cst_sval[0]);
  ASSERT_EQ (x_init_times_zero, cst_sval[0]);
  const svalue *zero_times_x_init
    = mgr.get_or_create_binop (integer_type_node, MULT_EXPR,
			       cst_sval[0], x_init);
  ASSERT_EQ (zero_times_x_init, cst_sval[0]);

  const svalue *x_init_times_one
    = mgr.get_or_create_binop (integer_type_node, MULT_EXPR,
			       x_init, cst_sval[1]);
  ASSERT_EQ (x_init_times_one, x_init);
  const svalue *one_times_x_init
    = mgr.get_or_create_binop (integer_type_node, MULT_EXPR,
			       cst_sval[1], x_init);
  ASSERT_EQ (one_times_x_init, x_init);

  // etc
  // TODO: do we want to use the match-and-simplify DSL for this?

  /* Verify that binops put any constants on the RHS.  */
  const svalue *four_times_x_init
    = mgr.get_or_create_binop (integer_type_node, MULT_EXPR,
			       cst_sval[4], x_init);
  const svalue *x_init_times_four
    = mgr.get_or_create_binop (integer_type_node, MULT_EXPR,
			       x_init, cst_sval[4]);
  ASSERT_EQ (four_times_x_init, x_init_times_four);
  const binop_svalue *binop = four_times_x_init->dyn_cast_binop_svalue ();
  ASSERT_EQ (binop->get_op (), MULT_EXPR);
  ASSERT_EQ (binop->get_arg0 (), x_init);
  ASSERT_EQ (binop->get_arg1 (), cst_sval[4]);

  /* Verify that ((x + 1) + 1) == (x + 2).  */
  const svalue *x_init_plus_one
    = mgr.get_or_create_binop (integer_type_node, PLUS_EXPR,
			       x_init, cst_sval[1]);
  const svalue *x_init_plus_two
    = mgr.get_or_create_binop (integer_type_node, PLUS_EXPR,
			       x_init, cst_sval[2]);
  const svalue *x_init_plus_one_plus_one
    = mgr.get_or_create_binop (integer_type_node, PLUS_EXPR,
			       x_init_plus_one, cst_sval[1]);
  ASSERT_EQ (x_init_plus_one_plus_one, x_init_plus_two);

  diagnostics::markup::lowering_options opts;
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*x_init_plus_one, opts, "x + 1");

  /* Verify various binops on booleans.  */
  {
    const svalue *sval_true = mgr.get_or_create_int_cst (boolean_type_node, 1);
    const svalue *sval_false = mgr.get_or_create_int_cst (boolean_type_node, 0);
    const svalue *sval_unknown
      = mgr.get_or_create_unknown_svalue (boolean_type_node);
    const placeholder_svalue sval_placeholder (mgr.alloc_node_id (),
					       boolean_type_node, "v");
    for (auto op : {BIT_IOR_EXPR, TRUTH_OR_EXPR})
      {
	ASSERT_EQ (mgr.get_or_create_binop (boolean_type_node, op,
					    sval_true, sval_unknown),
		   sval_true);
	ASSERT_EQ (mgr.get_or_create_binop (boolean_type_node, op,
					    sval_false, sval_unknown),
		   sval_unknown);
	ASSERT_EQ (mgr.get_or_create_binop (boolean_type_node, op,
					    sval_false, &sval_placeholder),
		   &sval_placeholder);
      }
    for (auto op : {BIT_AND_EXPR, TRUTH_AND_EXPR})
      {
	ASSERT_SAME_SYMBOLIC_NODE
	  (mgr.get_or_create_binop (boolean_type_node, op,
				    sval_false, sval_unknown),
	   sval_false);
	ASSERT_SAME_SYMBOLIC_NODE
	  (mgr.get_or_create_binop (boolean_type_node, op,
				    sval_true, sval_unknown),
	   sval_unknown);
      }
  }
}

/* Test that region::descendent_of_p works as expected.  */

static void
test_descendent_of_p ()
{
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  const region *stack = mgr.get_stack_region ();
  const region *heap = mgr.get_heap_region ();
  const region *code = mgr.get_code_region ();
  const region *globals = mgr.get_globals_region ();

  /* descendent_of_p should return true when used on the region itself.  */
  ASSERT_TRUE (stack->descendent_of_p (stack));
  ASSERT_FALSE (stack->descendent_of_p (heap));
  ASSERT_FALSE (stack->descendent_of_p (code));
  ASSERT_FALSE (stack->descendent_of_p (globals));

  tree x = build_global_decl ("x", integer_type_node);
  const region *x_reg = mgr.get_region_for_global (x);
  ASSERT_TRUE (x_reg->descendent_of_p (globals));

  /* A cast_region should be a descendent of the original region.  */
  const region *cast_reg = mgr.get_cast_region (x_reg, ptr_type_node);
  ASSERT_TRUE (cast_reg->descendent_of_p (x_reg));
}

/* Verify that bit_range_region works as expected.  */

static void
test_bit_range_regions ()
{
  tree x = build_global_decl ("x", integer_type_node);
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  const region *x_reg = mgr.get_region_for_global (x);
  const region *byte0
    = mgr.get_bit_range (x_reg, char_type_node,
			 concrete_bit_range (0_bits, 8_bits));
  const region *byte1
    = mgr.get_bit_range (x_reg, char_type_node,
			 concrete_bit_range (8_bits, 8_bits));
  ASSERT_TRUE (byte0->descendent_of_p (x_reg));
  ASSERT_TRUE (byte1->descendent_of_p (x_reg));
  ASSERT_NE (byte0, byte1);

  diagnostics::markup::lowering_options opts;
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*byte1, opts,
				       "bit_range_region (x, bits=[8, 16))");
}

/* Verify that simple assignments work as expected.  */

static void
test_assignment ()
{
  tree int_0 = integer_zero_node;
  tree x = build_global_decl ("x", integer_type_node);
  tree y = build_global_decl ("y", integer_type_node);

  /* "x == 0", then use of y, then "y = 0;".  */
  symbolic::node_manager node_mgr;
  region_model model (node_mgr);
  ADD_SAT_CONSTRAINT (model, x, EQ_EXPR, int_0);
  ASSERT_CONDITION_UNKNOWN (model, y, EQ_EXPR, int_0);
  model.set_value (model.get_lvalue (y, nullptr),
		   model.get_rvalue (int_0, nullptr),
		   nullptr);
  ASSERT_CONDITION_TRUE (model, y, EQ_EXPR, int_0);
  ASSERT_CONDITION_TRUE (model, y, EQ_EXPR, x);
}

/* Verify that compound assignments work as expected.  */

static void
test_compound_assignment ()
{
  coord_test ct;

  tree c = build_global_decl ("c", ct.m_coord_type);
  tree c_x = build3 (COMPONENT_REF, TREE_TYPE (ct.m_x_field),
		     c, ct.m_x_field, NULL_TREE);
  tree c_y = build3 (COMPONENT_REF, TREE_TYPE (ct.m_y_field),
		     c, ct.m_y_field, NULL_TREE);
  tree d = build_global_decl ("d", ct.m_coord_type);
  tree d_x = build3 (COMPONENT_REF, TREE_TYPE (ct.m_x_field),
		     d, ct.m_x_field, NULL_TREE);
  tree d_y = build3 (COMPONENT_REF, TREE_TYPE (ct.m_y_field),
		     d, ct.m_y_field, NULL_TREE);

  tree int_17 = build_int_cst (integer_type_node, 17);
  tree int_m3 = build_int_cst (integer_type_node, -3);

  symbolic::node_manager node_mgr;
  region_model model (node_mgr);
  model.set_value (c_x, int_17, nullptr);
  model.set_value (c_y, int_m3, nullptr);

  /* Copy c to d.  */
  const svalue *sval = model.get_rvalue (c, nullptr);
  model.set_value (model.get_lvalue (d, nullptr), sval, nullptr);

  /* Check that the fields have the same svalues.  */
  ASSERT_EQ (model.get_rvalue (c_x, nullptr), model.get_rvalue (d_x, nullptr));
  ASSERT_EQ (model.get_rvalue (c_y, nullptr), model.get_rvalue (d_y, nullptr));
}

/* Verify the details of pushing and popping stack frames.  */

static void
test_stack_frames ()
{
  tree int_42 = build_int_cst (integer_type_node, 42);
  tree int_10 = build_int_cst (integer_type_node, 10);
  tree int_5 = build_int_cst (integer_type_node, 5);
  tree int_0 = integer_zero_node;

  auto_vec <tree> param_types;
  tree parent_fndecl = make_fndecl (integer_type_node,
				    "parent_fn",
				    param_types);
  allocate_struct_function (parent_fndecl, true);

  tree child_fndecl = make_fndecl (integer_type_node,
				   "child_fn",
				   param_types);
  allocate_struct_function (child_fndecl, true);

  /* "a" and "b" in the parent frame.  */
  tree a = build_decl (UNKNOWN_LOCATION, PARM_DECL,
		       get_identifier ("a"),
		       integer_type_node);
  DECL_CONTEXT (a) = parent_fndecl;
  tree b = build_decl (UNKNOWN_LOCATION, PARM_DECL,
		       get_identifier ("b"),
		       integer_type_node);
  DECL_CONTEXT (b) = parent_fndecl;
  /* "x" and "y" in a child frame.  */
  tree x = build_decl (UNKNOWN_LOCATION, PARM_DECL,
		       get_identifier ("x"),
		       integer_type_node);
  DECL_CONTEXT (x) = child_fndecl;
  tree y = build_decl (UNKNOWN_LOCATION, PARM_DECL,
		       get_identifier ("y"),
		       integer_type_node);
  DECL_CONTEXT (y) = child_fndecl;

  /* "p" global.  */
  tree p = build_global_decl ("p", ptr_type_node);

  /* "q" global.  */
  tree q = build_global_decl ("q", ptr_type_node);

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  test_region_model_context ctxt;
  region_model model (node_mgr);

  /* Push stack frame for "parent_fn".  */
  const region *parent_frame_reg
    = model.push_frame (*DECL_STRUCT_FUNCTION (parent_fndecl),
			nullptr, nullptr, &ctxt);
  ASSERT_EQ (model.get_current_frame (), parent_frame_reg);
  ASSERT_TRUE (model.region_exists_p (parent_frame_reg));
  const region *a_in_parent_reg = model.get_lvalue (a, &ctxt);
  model.set_value (a_in_parent_reg,
		   model.get_rvalue (int_42, &ctxt),
		   &ctxt);
  ASSERT_EQ (a_in_parent_reg->maybe_get_frame_region (), parent_frame_reg);

  model.add_constraint (b, LT_EXPR, int_10, &ctxt);
  ASSERT_EQ (model.eval_condition (b, LT_EXPR, int_10, &ctxt),
	     tristate (tristate::TS_TRUE));

  /* Push stack frame for "child_fn".  */
  const region *child_frame_reg
    = model.push_frame (*DECL_STRUCT_FUNCTION (child_fndecl),
			nullptr, nullptr, &ctxt);
  ASSERT_EQ (model.get_current_frame (), child_frame_reg);
  ASSERT_TRUE (model.region_exists_p (child_frame_reg));
  const region *x_in_child_reg = model.get_lvalue (x, &ctxt);
  model.set_value (x_in_child_reg,
		   model.get_rvalue (int_0, &ctxt),
		   &ctxt);
  ASSERT_EQ (x_in_child_reg->maybe_get_frame_region (), child_frame_reg);

  model.add_constraint (y, NE_EXPR, int_5, &ctxt);
  ASSERT_EQ (model.eval_condition (y, NE_EXPR, int_5, &ctxt),
	     tristate (tristate::TS_TRUE));

  /* Point a global pointer at a local in the child frame:  p = &x.  */
  const region *p_in_globals_reg = model.get_lvalue (p, &ctxt);
  model.set_value (p_in_globals_reg,
		   mgr.get_ptr_svalue (ptr_type_node, x_in_child_reg),
		   &ctxt);
  ASSERT_EQ (p_in_globals_reg->maybe_get_frame_region (), nullptr);

  /* Point another global pointer at p: q = &p.  */
  const region *q_in_globals_reg = model.get_lvalue (q, &ctxt);
  model.set_value (q_in_globals_reg,
		   mgr.get_ptr_svalue (ptr_type_node, p_in_globals_reg),
		   &ctxt);

  /* Test region::descendent_of_p.  */
  ASSERT_TRUE (child_frame_reg->descendent_of_p (child_frame_reg));
  ASSERT_TRUE (x_in_child_reg->descendent_of_p (child_frame_reg));
  ASSERT_FALSE (a_in_parent_reg->descendent_of_p (child_frame_reg));

  /* Pop the "child_fn" frame from the stack.  */
  model.pop_frame (nullptr, nullptr, &ctxt, nullptr);
  ASSERT_FALSE (model.region_exists_p (child_frame_reg));
  ASSERT_TRUE (model.region_exists_p (parent_frame_reg));

  /* Verify that p (which was pointing at the local "x" in the popped
     frame) has been poisoned.  */
  const svalue *new_p_sval = model.get_rvalue (p, nullptr);
  ASSERT_EQ (new_p_sval->get_kind (), SK_BIT_VECTOR);
  auto &new_p_bv
    = new_p_sval->dyn_cast_svalue_from_bit_vector ()->get_bit_vector ();
  ASSERT_EQ (new_p_bv.get_kind (), symbolic::bit_vector::kind::poisoned);
  ASSERT_EQ (new_p_bv.dyn_cast_poisoned_bit_vector ()->get_poison_kind (),
	     poison_kind::popped_stack);

  /* Verify that q still points to p, in spite of the region
     renumbering.  */
  const svalue *new_q_sval = model.get_rvalue (q, &ctxt);
  ASSERT_EQ (new_q_sval->get_kind (), SK_POINTER);
  ASSERT_SAME_SYMBOLIC_NODE
    (new_q_sval->maybe_get_symbolic_pointer ()->get_cluster_region (),
     *model.get_lvalue (p, &ctxt));

  /* Verify that top of stack has been updated.  */
  ASSERT_EQ (model.get_current_frame (), parent_frame_reg);

  /* Verify locals in parent frame.  */
  /* Verify "a" still has its value.  */
  const svalue *new_a_sval = model.get_rvalue (a, &ctxt);
  ASSERT_EQ (new_a_sval->get_kind (), SK_CONSTANT);
  ASSERT_EQ (new_a_sval->dyn_cast_constant_svalue ()->get_constant (),
	     int_42);
  /* Verify "b" still has its constraint.  */
  ASSERT_EQ (model.eval_condition (b, LT_EXPR, int_10, &ctxt),
	     tristate (tristate::TS_TRUE));
}

/* Verify that get_representative_path_var works as expected, that
   we can map from regions to parms and back within a recursive call
   stack.  */

static void
test_get_representative_path_var ()
{
  auto_vec <tree> param_types;
  tree fndecl = make_fndecl (integer_type_node,
			     "factorial",
			     param_types);
  allocate_struct_function (fndecl, true);

  /* Parm "n".  */
  tree n = build_decl (UNKNOWN_LOCATION, PARM_DECL,
		       get_identifier ("n"),
		       integer_type_node);
  DECL_CONTEXT (n) = fndecl;

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  test_region_model_context ctxt;
  region_model model (node_mgr);

  /* Push 5 stack frames for "factorial", each with a param  */
  auto_vec<const region *> parm_regs;
  auto_vec<const svalue *> parm_svals;
  for (int depth = 0; depth < 5; depth++)
    {
      const region *frame_n_reg
	= model.push_frame (*DECL_STRUCT_FUNCTION (fndecl),
			    nullptr, nullptr, &ctxt);
      const region *parm_n_reg = model.get_lvalue (path_var (n, depth), &ctxt);
      parm_regs.safe_push (parm_n_reg);

      ASSERT_EQ (parm_n_reg->get_parent_region (), frame_n_reg);
      const svalue *sval_n = mgr.get_or_create_initial_value (parm_n_reg);
      parm_svals.safe_push (sval_n);
    }

  /* Verify that we can recognize that the regions are the parms,
     at every depth.  */
  for (int depth = 0; depth < 5; depth++)
    {
      {
	value_set visited;
	ASSERT_EQ (model.get_representative_path_var (parm_regs[depth],
						      &visited,
						      nullptr),
		   path_var (n, depth + 1));
      }
      /* ...and that we can lookup lvalues for locals for all frames,
	 not just the top.  */
      ASSERT_EQ (model.get_lvalue (path_var (n, depth), nullptr),
		 parm_regs[depth]);
      /* ...and that we can locate the svalues.  */
      {
	value_set visited;
	ASSERT_EQ (model.get_representative_path_var (parm_svals[depth],
						      &visited,
						      nullptr),
		   path_var (n, depth + 1));
      }
    }
}

/* Ensure that region_model::operator== works as expected.  */

static void
test_equality_1 ()
{
  tree int_42 = build_int_cst (integer_type_node, 42);
  tree int_17 = build_int_cst (integer_type_node, 17);

/* Verify that "empty" region_model instances are equal to each other.  */
  symbolic::node_manager node_mgr;
  region_model model0 (node_mgr);
  region_model model1 (node_mgr);
  ASSERT_EQ (model0, model1);

  /* Verify that setting state in model1 makes the models non-equal.  */
  tree x = build_global_decl ("x", integer_type_node);
  model0.set_value (x, int_42, nullptr);
  ASSERT_EQ (model0.get_rvalue (x, nullptr)->maybe_get_constant (), int_42);
  ASSERT_NE (model0, model1);

  /* Verify the copy-ctor.  */
  region_model model2 (model0);
  ASSERT_EQ (model0, model2);
  ASSERT_EQ (model2.get_rvalue (x, nullptr)->maybe_get_constant (), int_42);
  ASSERT_NE (model1, model2);

  /* Verify that models obtained from copy-ctor are independently editable
     w/o affecting the original model.  */
  model2.set_value (x, int_17, nullptr);
  ASSERT_NE (model0, model2);
  ASSERT_EQ (model2.get_rvalue (x, nullptr)->maybe_get_constant (), int_17);
  ASSERT_EQ (model0.get_rvalue (x, nullptr)->maybe_get_constant (), int_42);
}

/* Verify that region models for
      x = 42; y = 113;
   and
      y = 113; x = 42;
   are equal.  */

static void
test_canonicalization_2 ()
{
  tree int_42 = build_int_cst (integer_type_node, 42);
  tree int_113 = build_int_cst (integer_type_node, 113);
  tree x = build_global_decl ("x", integer_type_node);
  tree y = build_global_decl ("y", integer_type_node);

  symbolic::node_manager node_mgr;
  region_model model0 (node_mgr);
  model0.set_value (model0.get_lvalue (x, nullptr),
		    model0.get_rvalue (int_42, nullptr),
		    nullptr);
  model0.set_value (model0.get_lvalue (y, nullptr),
		    model0.get_rvalue (int_113, nullptr),
		    nullptr);

  region_model model1 (node_mgr);
  model1.set_value (model1.get_lvalue (y, nullptr),
		    model1.get_rvalue (int_113, nullptr),
		    nullptr);
  model1.set_value (model1.get_lvalue (x, nullptr),
		    model1.get_rvalue (int_42, nullptr),
		    nullptr);

  ASSERT_EQ (model0, model1);
}

/* Verify that constraints for
     x > 3 && y > 42
   and
     y > 42 && x > 3
   are equal after canonicalization.  */

static void
test_canonicalization_3 ()
{
  tree int_3 = build_int_cst (integer_type_node, 3);
  tree int_42 = build_int_cst (integer_type_node, 42);
  tree x = build_global_decl ("x", integer_type_node);
  tree y = build_global_decl ("y", integer_type_node);

  symbolic::node_manager node_mgr;
  region_model model0 (node_mgr);
  model0.add_constraint (x, GT_EXPR, int_3, nullptr);
  model0.add_constraint (y, GT_EXPR, int_42, nullptr);

  region_model model1 (node_mgr);
  model1.add_constraint (y, GT_EXPR, int_42, nullptr);
  model1.add_constraint (x, GT_EXPR, int_3, nullptr);

  model0.canonicalize ();
  model1.canonicalize ();
  ASSERT_EQ (model0, model1);
}

/* Verify that we can canonicalize a model containing NaN and other real
   constants.  */

static void
test_canonicalization_4 ()
{
  auto_vec<tree> csts;
  append_interesting_constants (&csts);

  symbolic::node_manager node_mgr;
  region_model model (node_mgr);

  for (tree cst : csts)
    model.get_rvalue (cst, nullptr);

  model.canonicalize ();
}

/* Assert that if we have two region_model instances
   with values VAL_A and VAL_B for EXPR that they are
   mergeable.  Write the merged model to *OUT_MERGED_MODEL,
   and the merged svalue ptr to *OUT_MERGED_SVALUE.
   If VAL_A or VAL_B are nullptr_TREE, don't populate EXPR
   for that region_model.  */

static void
assert_region_models_merge (tree expr, tree val_a, tree val_b,
			    region_model *out_merged_model,
			    const svalue **out_merged_svalue)
{
  region_model_manager *mgr = out_merged_model->get_manager ();
  auto &node_mgr = mgr->get_node_manager ();
  program_point point (program_point::origin (*mgr));
  test_region_model_context ctxt;
  region_model model0 (node_mgr);
  region_model model1 (node_mgr);
  if (val_a)
    model0.set_value (model0.get_lvalue (expr, &ctxt),
		      model0.get_rvalue (val_a, &ctxt),
		      &ctxt);
  if (val_b)
    model1.set_value (model1.get_lvalue (expr, &ctxt),
		      model1.get_rvalue (val_b, &ctxt),
		      &ctxt);

  /* They should be mergeable.  */
  ASSERT_TRUE (model0.can_merge_with_p (model1, point, out_merged_model));
  *out_merged_svalue = out_merged_model->get_rvalue (expr, &ctxt);
}

/* Verify that we can merge region_model instances.  */

static void
test_state_merging ()
{
  tree int_42 = build_int_cst (integer_type_node, 42);
  tree int_113 = build_int_cst (integer_type_node, 113);
  tree x = build_global_decl ("x", integer_type_node);
  tree y = build_global_decl ("y", integer_type_node);
  tree z = build_global_decl ("z", integer_type_node);
  tree p = build_global_decl ("p", ptr_type_node);

  tree addr_of_y = build1 (ADDR_EXPR, ptr_type_node, y);
  tree addr_of_z = build1 (ADDR_EXPR, ptr_type_node, z);

  auto_vec <tree> param_types;
  tree test_fndecl = make_fndecl (integer_type_node, "test_fn", param_types);
  allocate_struct_function (test_fndecl, true);

  /* Param "a".  */
  tree a = build_decl (UNKNOWN_LOCATION, PARM_DECL,
		       get_identifier ("a"),
		       integer_type_node);
  DECL_CONTEXT (a) = test_fndecl;
  tree addr_of_a = build1 (ADDR_EXPR, ptr_type_node, a);

  /* Param "q", a pointer.  */
  tree q = build_decl (UNKNOWN_LOCATION, PARM_DECL,
		       get_identifier ("q"),
		       ptr_type_node);
  DECL_CONTEXT (q) = test_fndecl;

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  program_point point (program_point::origin (mgr));

  {
    region_model model0 (node_mgr);
    region_model model1 (node_mgr);
    region_model merged (node_mgr);
    /* Verify empty models can be merged.  */
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
    ASSERT_EQ (model0, merged);
  }

  /* Verify that we can merge two contradictory constraints on the
     value for a global.  */
  /* TODO: verify that the merged model doesn't have a value for
     the global  */
  {
    region_model model0 (node_mgr);
    region_model model1 (node_mgr);
    region_model merged (node_mgr);
    test_region_model_context ctxt;
    model0.add_constraint (x, EQ_EXPR, int_42, &ctxt);
    model1.add_constraint (x, EQ_EXPR, int_113, &ctxt);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
    ASSERT_NE (model0, merged);
    ASSERT_NE (model1, merged);
  }

  /* Verify handling of a PARM_DECL.  */
  {
    test_region_model_context ctxt;
    region_model model0 (node_mgr);
    region_model model1 (node_mgr);
    ASSERT_EQ (model0.get_stack_depth (), 0);
    model0.push_frame (*DECL_STRUCT_FUNCTION (test_fndecl),
		       nullptr, nullptr, &ctxt);
    ASSERT_EQ (model0.get_stack_depth (), 1);
    model1.push_frame (*DECL_STRUCT_FUNCTION (test_fndecl),
		       nullptr, nullptr, &ctxt);

    placeholder_svalue test_sval (mgr.alloc_node_id (),
				  integer_type_node, "test sval");
    model0.set_value (model0.get_lvalue (a, &ctxt), &test_sval, &ctxt);
    model1.set_value (model1.get_lvalue (a, &ctxt), &test_sval, &ctxt);
    ASSERT_EQ (model0, model1);

    /* They should be mergeable, and the result should be the same.  */
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
    ASSERT_EQ (model0, merged);
    /* In particular, "a" should have the placeholder value.  */
    ASSERT_EQ (merged.get_rvalue (a, &ctxt), &test_sval);
  }

  /* Verify handling of a global.  */
  {
    test_region_model_context ctxt;
    region_model model0 (node_mgr);
    region_model model1 (node_mgr);

    placeholder_svalue test_sval (mgr.alloc_node_id (),
				  integer_type_node, "test sval");
    model0.set_value (model0.get_lvalue (x, &ctxt), &test_sval, &ctxt);
    model1.set_value (model1.get_lvalue (x, &ctxt), &test_sval, &ctxt);
    ASSERT_EQ (model0, model1);

    /* They should be mergeable, and the result should be the same.  */
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
    ASSERT_EQ (model0, merged);
    /* In particular, "x" should have the placeholder value.  */
    ASSERT_EQ (merged.get_rvalue (x, &ctxt), &test_sval);
  }

  /* Use global-handling to verify various combinations of values.  */

  /* Two equal constant values.  */
  {
    region_model merged (node_mgr);
    const svalue *merged_x_sval;
    assert_region_models_merge (x, int_42, int_42, &merged, &merged_x_sval);

    /* In particular, there should be a constant value for "x".  */
    ASSERT_EQ (merged_x_sval->get_kind (), SK_CONSTANT);
    ASSERT_EQ (merged_x_sval->dyn_cast_constant_svalue ()->get_constant (),
	       int_42);
  }

  /* Two non-equal constant values.  */
  {
    region_model merged (node_mgr);
    const svalue *merged_x_sval;
    assert_region_models_merge (x, int_42, int_113, &merged, &merged_x_sval);

    /* In particular, there should be a "widening" value for "x".  */
    ASSERT_EQ (merged_x_sval->get_kind (), SK_WIDENING);
  }

  /* Initial and constant.  */
  {
    region_model merged (node_mgr);
    const svalue *merged_x_sval;
    assert_region_models_merge (x, NULL_TREE, int_113, &merged, &merged_x_sval);

    /* In particular, there should be an unknown value for "x".  */
    ASSERT_EQ (merged_x_sval->get_kind (), SK_UNKNOWN);
  }

  /* Constant and initial.  */
  {
    region_model merged (node_mgr);
    const svalue *merged_x_sval;
    assert_region_models_merge (x, int_42, NULL_TREE, &merged, &merged_x_sval);

    /* In particular, there should be an unknown value for "x".  */
    ASSERT_EQ (merged_x_sval->get_kind (), SK_UNKNOWN);
  }

  /* Unknown and constant.  */
  // TODO

  /* Pointers: NULL and NULL.  */
  // TODO

  /* Pointers: NULL and non-NULL.  */
  // TODO

  /* Pointers: non-NULL and non-NULL: ptr to a local.  */
  {
    region_model model0 (node_mgr);
    model0.push_frame (*DECL_STRUCT_FUNCTION (test_fndecl),
		       nullptr, nullptr, nullptr);
    model0.set_value (model0.get_lvalue (p, nullptr),
		      model0.get_rvalue (addr_of_a, nullptr), nullptr);

    region_model model1 (model0);
    ASSERT_EQ (model0, model1);

    /* They should be mergeable, and the result should be the same.  */
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
    ASSERT_EQ (model0, merged);
  }

  /* Pointers: non-NULL and non-NULL: ptr to a global.  */
  {
    region_model merged (node_mgr);
    /* p == &y in both input models.  */
    const svalue *merged_p_sval;
    assert_region_models_merge (p, addr_of_y, addr_of_y, &merged,
				&merged_p_sval);

    /* We should get p == &y in the merged model.  */
    auto *sym_ptr = merged_p_sval->maybe_get_symbolic_pointer ();
    ASSERT_NE (sym_ptr, nullptr);
    ASSERT_SAME_SYMBOLIC_NODE (sym_ptr->get_cluster_region (),
			       *merged.get_lvalue (y, nullptr));
    ASSERT_TRUE (sym_ptr->get_byte_offset ().is_zero_p ());
  }

  /* Pointers: non-NULL ptrs to different globals should not merge;
     see e.g. gcc.dg/analyzer/torture/uninit-pr108725.c  */
  {
    region_model merged_model (node_mgr);
    program_point point (program_point::origin (mgr));
    test_region_model_context ctxt;
    /* p == &y vs p == &z in the input models.  */
    region_model model0 (node_mgr);
    region_model model1 (node_mgr);
    model0.set_value (model0.get_lvalue (p, &ctxt),
		      model0.get_rvalue (addr_of_y, &ctxt),
		      &ctxt);
    model1.set_value (model1.get_lvalue (p, &ctxt),
		      model1.get_rvalue (addr_of_z, &ctxt),
		      &ctxt);
    /* They should not be mergeable.  */
    ASSERT_FALSE (model0.can_merge_with_p (model1, point, &merged_model));
  }

  /* Pointers: non-NULL and non-NULL: ptr to a heap region.  */
  {
    test_region_model_context ctxt;
    region_model model0 (node_mgr);
    tree size = build_int_cst (size_type_node, 1024);
    const svalue *size_sval = mgr.get_or_create_constant_svalue (size);
    const region *new_reg
      = model0.get_or_create_region_for_heap_alloc (size_sval, &ctxt);
    const svalue *ptr_sval = mgr.get_ptr_svalue (ptr_type_node, new_reg);
    model0.set_value (model0.get_lvalue (p, &ctxt),
		      ptr_sval, &ctxt);

    region_model model1 (model0);

    ASSERT_EQ (model0, model1);

    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));

    /* The merged model ought to be identical.  */
    ASSERT_EQ (model0, merged);
  }

  /* Two regions sharing the same placeholder svalue should continue sharing
     it after self-merger.  */
  {
    test_region_model_context ctxt;
    region_model model0 (node_mgr);
    placeholder_svalue placeholder_sval (mgr.alloc_node_id (),
					 integer_type_node, "test");
    model0.set_value (model0.get_lvalue (x, &ctxt),
		      &placeholder_sval, &ctxt);
    model0.set_value (model0.get_lvalue (y, &ctxt), &placeholder_sval, &ctxt);
    region_model model1 (model0);

    /* They should be mergeable, and the result should be the same.  */
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
    ASSERT_EQ (model0, merged);

    /* In particular, we should have x == y.  */
    ASSERT_EQ (merged.eval_condition (x, EQ_EXPR, y, &ctxt),
	       tristate (tristate::TS_TRUE));
  }

  {
    region_model model0 (node_mgr);
    region_model model1 (node_mgr);
    test_region_model_context ctxt;
    model0.add_constraint (x, EQ_EXPR, int_42, &ctxt);
    model1.add_constraint (x, NE_EXPR, int_42, &ctxt);
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
  }

  {
    region_model model0 (node_mgr);
    region_model model1 (node_mgr);
    test_region_model_context ctxt;
    model0.add_constraint (x, EQ_EXPR, int_42, &ctxt);
    model1.add_constraint (x, NE_EXPR, int_42, &ctxt);
    model1.add_constraint (x, EQ_EXPR, int_113, &ctxt);
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
  }

  // TODO: what can't we merge? need at least one such test

  /* TODO: various things
     - heap regions
     - value merging:
       - every combination, but in particular
	   - pairs of regions
   */

  /* Views.  */
  {
    test_region_model_context ctxt;
    region_model model0 (node_mgr);

    const region *x_reg = model0.get_lvalue (x, &ctxt);
    const region *x_as_ptr = mgr.get_cast_region (x_reg, ptr_type_node);
    model0.set_value (x_as_ptr, model0.get_rvalue (addr_of_y, &ctxt), &ctxt);

    region_model model1 (model0);
    ASSERT_EQ (model1, model0);

    /* They should be mergeable, and the result should be the same.  */
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
  }

  /* Verify that we can merge a model in which a local in an older stack
     frame points to a local in a more recent stack frame.  */
  {
    region_model model0 (node_mgr);
    model0.push_frame (*DECL_STRUCT_FUNCTION (test_fndecl),
		       nullptr, nullptr, nullptr);
    const region *q_in_first_frame = model0.get_lvalue (q, nullptr);

    /* Push a second frame.  */
    const region *reg_2nd_frame
      = model0.push_frame (*DECL_STRUCT_FUNCTION (test_fndecl),
			   nullptr, nullptr, nullptr);

    /* Have a pointer in the older frame point to a local in the
       more recent frame.  */
    const svalue *sval_ptr = model0.get_rvalue (addr_of_a, nullptr);
    model0.set_value (q_in_first_frame, sval_ptr, nullptr);

    /* Verify that it's pointing at the newer frame.  */
    auto *sym_ptr = sval_ptr->maybe_get_symbolic_pointer ();
    ASSERT_NE (sym_ptr, nullptr);
    ASSERT_SAME_SYMBOLIC_NODE
      (*sym_ptr->get_cluster_region ().get_parent_region (),
       *reg_2nd_frame);
    ASSERT_TRUE (sym_ptr->get_byte_offset ().is_zero_p ());
    model0.canonicalize ();

    region_model model1 (model0);
    ASSERT_EQ (model0, model1);

    /* They should be mergeable, and the result should be the same
       (after canonicalization, at least).  */
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
    merged.canonicalize ();
    ASSERT_EQ (model0, merged);
  }

  /* Verify that we can merge a model in which a local points to a global.  */
  {
    region_model model0 (node_mgr);
    model0.push_frame (*DECL_STRUCT_FUNCTION (test_fndecl),
		       nullptr, nullptr, nullptr);
    model0.set_value (model0.get_lvalue (q, nullptr),
		      model0.get_rvalue (addr_of_y, nullptr), nullptr);

    region_model model1 (model0);
    ASSERT_EQ (model0, model1);

    /* They should be mergeable, and the result should be the same
       (after canonicalization, at least).  */
    region_model merged (node_mgr);
    ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));
    ASSERT_EQ (model0, merged);
  }
}

/* Verify that constraints are correctly merged when merging region_model
   instances.  */

static void
test_constraint_merging ()
{
  tree int_0 = integer_zero_node;
  tree int_5 = build_int_cst (integer_type_node, 5);
  tree x = build_global_decl ("x", integer_type_node);
  tree y = build_global_decl ("y", integer_type_node);
  tree z = build_global_decl ("z", integer_type_node);
  tree n = build_global_decl ("n", integer_type_node);

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  test_region_model_context ctxt;

  /* model0: 0 <= (x == y) < n.  */
  region_model model0 (node_mgr);
  model0.add_constraint (x, EQ_EXPR, y, &ctxt);
  model0.add_constraint (x, GE_EXPR, int_0, nullptr);
  model0.add_constraint (x, LT_EXPR, n, nullptr);

  /* model1: z != 5 && (0 <= x < n).  */
  region_model model1 (node_mgr);
  model1.add_constraint (z, NE_EXPR, int_5, nullptr);
  model1.add_constraint (x, GE_EXPR, int_0, nullptr);
  model1.add_constraint (x, LT_EXPR, n, nullptr);

  /* They should be mergeable; the merged constraints should
     be: (0 <= x < n).  */
  program_point point (program_point::origin (mgr));
  region_model merged (node_mgr);
  ASSERT_TRUE (model0.can_merge_with_p (model1, point, &merged));

  ASSERT_EQ (merged.eval_condition (x, GE_EXPR, int_0, &ctxt),
	     tristate (tristate::TS_TRUE));
  ASSERT_EQ (merged.eval_condition (x, LT_EXPR, n, &ctxt),
	     tristate (tristate::TS_TRUE));

  ASSERT_EQ (merged.eval_condition (z, NE_EXPR, int_5, &ctxt),
	     tristate (tristate::TS_UNKNOWN));
  ASSERT_EQ (merged.eval_condition (x, LT_EXPR, y, &ctxt),
	     tristate (tristate::TS_UNKNOWN));
}

/* Verify that widening_svalue::eval_condition_without_cm works as
   expected.  */

static void
test_widening_constraints ()
{
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  const supernode *snode = nullptr;
  tree int_0 = integer_zero_node;
  tree int_m1 = build_int_cst (integer_type_node, -1);
  tree int_1 = integer_one_node;
  tree int_256 = build_int_cst (integer_type_node, 256);
  test_region_model_context ctxt;
  const svalue *int_0_sval = mgr.get_or_create_constant_svalue (int_0);
  const svalue *int_1_sval = mgr.get_or_create_constant_svalue (int_1);
  const svalue *w_zero_then_one_sval
    = mgr.get_or_create_widening_svalue (integer_type_node, snode,
					  int_0_sval, int_1_sval);
  const widening_svalue *w_zero_then_one
    = w_zero_then_one_sval->dyn_cast_widening_svalue ();
  ASSERT_EQ (w_zero_then_one->get_direction (),
	     widening_svalue::DIR_ASCENDING);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (LT_EXPR, int_m1),
	     tristate::TS_FALSE);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (LT_EXPR, int_0),
	     tristate::TS_FALSE);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (LT_EXPR, int_1),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (LT_EXPR, int_256),
	     tristate::TS_UNKNOWN);

  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (LE_EXPR, int_m1),
	     tristate::TS_FALSE);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (LE_EXPR, int_0),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (LE_EXPR, int_1),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (LE_EXPR, int_256),
	     tristate::TS_UNKNOWN);

  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (GT_EXPR, int_m1),
	     tristate::TS_TRUE);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (GT_EXPR, int_0),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (GT_EXPR, int_1),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (GT_EXPR, int_256),
	     tristate::TS_UNKNOWN);

  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (GE_EXPR, int_m1),
	     tristate::TS_TRUE);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (GE_EXPR, int_0),
	     tristate::TS_TRUE);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (GE_EXPR, int_1),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (GE_EXPR, int_256),
	     tristate::TS_UNKNOWN);

  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (EQ_EXPR, int_m1),
	     tristate::TS_FALSE);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (EQ_EXPR, int_0),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (EQ_EXPR, int_1),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (EQ_EXPR, int_256),
	     tristate::TS_UNKNOWN);

  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (NE_EXPR, int_m1),
	     tristate::TS_TRUE);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (NE_EXPR, int_0),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (NE_EXPR, int_1),
	     tristate::TS_UNKNOWN);
  ASSERT_EQ (w_zero_then_one->eval_condition_without_cm (NE_EXPR, int_256),
	     tristate::TS_UNKNOWN);
}

/* Verify merging constraints for states simulating successive iterations
   of a loop.
   Simulate:
     for (i = 0; i < 256; i++)
       [...body...]
   i.e. this gimple:.
     i_15 = 0;
     goto <bb 4>;

   <bb 4> :
     i_11 = PHI <i_15(2), i_23(3)>
     if (i_11 <= 255)
       goto <bb 3>;
     else
       goto [AFTER LOOP]

   <bb 3> :
     [LOOP BODY]
     i_23 = i_11 + 1;

   and thus these ops (and resultant states):
     i_11 = PHI()
       {i_11: 0}
     add_constraint (i_11 <= 255) [for the true edge]
       {i_11: 0}  [constraint was a no-op]
     i_23 = i_11 + 1;
       {i_22: 1}
     i_11 = PHI()
       {i_11: WIDENED (at phi, 0, 1)}
     add_constraint (i_11 <= 255) [for the true edge]
       {i_11: WIDENED (at phi, 0, 1); WIDENED <= 255}
     i_23 = i_11 + 1;
       {i_23: (WIDENED (at phi, 0, 1) + 1); WIDENED <= 255}
     i_11 = PHI(); merge with state at phi above
       {i_11: WIDENED (at phi, 0, 1); WIDENED <= 256}
         [changing meaning of "WIDENED" here]
     if (i_11 <= 255)
        T: {i_11: WIDENED (at phi, 0, 1); WIDENED <= 255}; cache hit
        F: {i_11: 256}
 */

static void
test_iteration_1 ()
{
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  program_point point (program_point::origin (mgr));

  tree int_0 = integer_zero_node;
  tree int_1 = integer_one_node;
  tree int_256 = build_int_cst (integer_type_node, 256);
  tree i = build_global_decl ("i", integer_type_node);

  test_region_model_context ctxt;

  /* model0: i: 0.  */
  region_model model0 (node_mgr);
  model0.set_value (i, int_0, &ctxt);

  /* model1: i: 1.  */
  region_model model1 (node_mgr);
  model1.set_value (i, int_1, &ctxt);

  /* Should merge "i" to a widened value.  */
  region_model model2 (node_mgr);
  ASSERT_TRUE (model1.can_merge_with_p (model0, point, &model2));
  const svalue *merged_i = model2.get_rvalue (i, &ctxt);
  ASSERT_EQ (merged_i->get_kind (), SK_WIDENING);
  const widening_svalue *w = merged_i->dyn_cast_widening_svalue ();
  ASSERT_EQ (w->get_direction (), widening_svalue::DIR_ASCENDING);

  /* Add constraint: i < 256  */
  model2.add_constraint (i, LT_EXPR, int_256, &ctxt);
  ASSERT_EQ (model2.eval_condition (i, LT_EXPR, int_256, &ctxt),
	     tristate (tristate::TS_TRUE));
  ASSERT_EQ (model2.eval_condition (i, GE_EXPR, int_0, &ctxt),
	     tristate (tristate::TS_TRUE));

  /* Try merging with the initial state.  */
  region_model model3 (node_mgr);
  ASSERT_TRUE (model2.can_merge_with_p (model0, point, &model3));
  /* Merging the merged value with the initial value should be idempotent,
     so that the analysis converges.  */
  ASSERT_EQ (model3.get_rvalue (i, &ctxt), merged_i);
  /* Merger of 0 and a widening value with constraint < CST
     should retain the constraint, even though it was implicit
     for the 0 case.  */
  ASSERT_EQ (model3.eval_condition (i, LT_EXPR, int_256, &ctxt),
	     tristate (tristate::TS_TRUE));
  /* ...and we should have equality: the analysis should have converged.  */
  ASSERT_EQ (model3, model2);

  /* "i_23 = i_11 + 1;"  */
  region_model model4 (model3);
  ASSERT_EQ (model4, model2);
  model4.set_value (i, build2 (PLUS_EXPR, integer_type_node, i, int_1), &ctxt);
  const svalue *plus_one = model4.get_rvalue (i, &ctxt);
  ASSERT_EQ (plus_one->get_kind (), SK_BINOP);

  /* Try merging with the "i: 1" state.  */
  region_model model5 (node_mgr);
  ASSERT_TRUE (model4.can_merge_with_p (model1, point, &model5));
  ASSERT_EQ (model5.get_rvalue (i, &ctxt), plus_one);
  ASSERT_EQ (model5, model4);

  /* "i_11 = PHI();" merge with state at phi above.
     For i, we should have a merger of WIDENING with WIDENING + 1,
     and this should be WIDENING again.  */
  region_model model6 (node_mgr);
  ASSERT_TRUE (model5.can_merge_with_p (model2, point, &model6));
  const svalue *merged_widening = model6.get_rvalue (i, &ctxt);
  ASSERT_EQ (merged_widening->get_kind (), SK_WIDENING);
}

/* Verify that if we mark a pointer to a malloc-ed region as non-NULL,
   all cast pointers to that region are also known to be non-NULL.  */

static void
test_malloc_constraints ()
{
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  region_model model (node_mgr);
  tree p = build_global_decl ("p", ptr_type_node);
  tree char_star = build_pointer_type (char_type_node);
  tree q = build_global_decl ("q", char_star);
  tree null_ptr = build_int_cst (ptr_type_node, 0);

  const svalue *size_in_bytes
    = mgr.get_or_create_unknown_svalue (size_type_node);
  const region *reg
    = model.get_or_create_region_for_heap_alloc (size_in_bytes, nullptr);
  const svalue *sval = mgr.get_ptr_svalue (ptr_type_node, reg);
  model.set_value (model.get_lvalue (p, nullptr), sval, nullptr);
  model.set_value (q, p, nullptr);

  ASSERT_CONDITION_UNKNOWN (model, p, NE_EXPR, null_ptr);
  ASSERT_CONDITION_UNKNOWN (model, p, EQ_EXPR, null_ptr);
  ASSERT_CONDITION_UNKNOWN (model, q, NE_EXPR, null_ptr);
  ASSERT_CONDITION_UNKNOWN (model, q, EQ_EXPR, null_ptr);

  model.add_constraint (p, NE_EXPR, null_ptr, nullptr);

  ASSERT_CONDITION_TRUE (model, p, NE_EXPR, null_ptr);
  ASSERT_CONDITION_FALSE (model, p, EQ_EXPR, null_ptr);
  ASSERT_CONDITION_TRUE (model, q, NE_EXPR, null_ptr);
  ASSERT_CONDITION_FALSE (model, q, EQ_EXPR, null_ptr);
}

/* Smoketest of getting and setting the value of a variable.  */

static void
test_var ()
{
  /* "int i;"  */
  tree i = build_global_decl ("i", integer_type_node);

  tree int_17 = build_int_cst (integer_type_node, 17);
  tree int_m3 = build_int_cst (integer_type_node, -3);

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  region_model model (node_mgr);

  const region *i_reg = model.get_lvalue (i, nullptr);
  ASSERT_EQ (i_reg->get_kind (), RK_DECL);

  /* Reading "i" should give a symbolic "initial value".  */
  const svalue *sval_init = model.get_rvalue (i, nullptr);
  ASSERT_EQ (sval_init->get_kind (), SK_INITIAL);
  ASSERT_EQ (sval_init->dyn_cast_initial_svalue ()->get_region (), i_reg);
  /* ..and doing it again should give the same "initial value".  */
  ASSERT_EQ (model.get_rvalue (i, nullptr), sval_init);

  /* "i = 17;".  */
  model.set_value (i, int_17, nullptr);
  ASSERT_EQ (model.get_rvalue (i, nullptr),
	     model.get_rvalue (int_17, nullptr));

  /* "i = -3;".  */
  model.set_value (i, int_m3, nullptr);
  ASSERT_EQ (model.get_rvalue (i, nullptr),
	     model.get_rvalue (int_m3, nullptr));

  /* Verify get_memory_range for "i".  */
  {
    auto mem_range = i_reg->get_memory_range (mgr);
    ASSERT_SAME_SYMBOLIC_NODE
      (mem_range.get_cluster_region (),
       *i_reg);
    ASSERT_SAME_SYMBOLIC_NODE
      (mem_range.get_start_offset (),
       node_mgr.get_scalars ().get_bits ().get_concrete (0_bits));
  }
}

static void
test_array_2 ()
{
  /* "int arr[10];"  */
  tree tlen = size_int (10);
  tree arr_type
    = build_array_type (integer_type_node, build_index_type (tlen));
  tree arr = build_global_decl ("arr", arr_type);

  /* "int i;"  */
  tree i = build_global_decl ("i", integer_type_node);

  tree int_0 = integer_zero_node;
  tree int_1 = integer_one_node;

  tree arr_0 = build4 (ARRAY_REF, integer_type_node,
		       arr, int_0, NULL_TREE, NULL_TREE);
  tree arr_1 = build4 (ARRAY_REF, integer_type_node,
		       arr, int_1, NULL_TREE, NULL_TREE);
  tree arr_i = build4 (ARRAY_REF, integer_type_node,
		       arr, i, NULL_TREE, NULL_TREE);

  tree int_17 = build_int_cst (integer_type_node, 17);
  tree int_42 = build_int_cst (integer_type_node, 42);
  tree int_m3 = build_int_cst (integer_type_node, -3);

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  auto &bit_mgr = node_mgr.get_scalars ().get_bits ();
  auto int_size_bits = concrete_bit_size (INT_TYPE_SIZE);
  region_model model (node_mgr);
  /* "arr[0] = 17;".  */
  model.set_value (arr_0, int_17, nullptr);
  /* "arr[1] = -3;".  */
  model.set_value (arr_1, int_m3, nullptr);

  ASSERT_EQ (model.get_rvalue (arr_0, nullptr),
	     model.get_rvalue (int_17, nullptr));
  ASSERT_EQ (model.get_rvalue (arr_1, nullptr),
	     model.get_rvalue (int_m3, nullptr));

  /* Overwrite a pre-existing binding: "arr[1] = 42;".  */
  model.set_value (arr_1, int_42, nullptr);
  ASSERT_EQ (model.get_rvalue (arr_1, nullptr),
	     model.get_rvalue (int_42, nullptr));

  /* Verify get_memory_offset for "arr[0]".  */
  {
    const region *arr_0_reg = model.get_lvalue (arr_0, nullptr);
    auto mem_offset = arr_0_reg->get_memory_offset (mgr);
    ASSERT_SAME_SYMBOLIC_NODE (mem_offset.get_cluster_region (),
			       *model.get_lvalue (arr, nullptr));
    ASSERT_SAME_SYMBOLIC_NODE (mem_offset.get_bit_offset (),
			       bit_mgr.get_concrete (0_bits));
    auto mem_range = arr_0_reg->get_memory_range (mgr);
    ASSERT_EQ
      (mem_range.get_bit_range (),
       symbolic_from_concrete (concrete_bit_range (0_bits, int_size_bits),
			       bit_mgr));
    ASSERT_SAME_SYMBOLIC_NODE
      (model.maybe_get_region_for_mem_range (mem_range, integer_type_node),
       arr_0_reg);
  }

  /* Verify get_memory_offset for "arr[1]".  */
  {
    const region *arr_1_reg = model.get_lvalue (arr_1, nullptr);
    auto mem_offset = arr_1_reg->get_memory_offset (mgr);
    ASSERT_SAME_SYMBOLIC_NODE
      (mem_offset.get_cluster_region (),
       *model.get_lvalue (arr, nullptr));
    auto mem_range = arr_1_reg->get_memory_range (mgr);
    ASSERT_EQ
      (mem_range.get_bit_range (),
       symbolic_from_concrete (concrete_bit_range (int_size_bits, int_size_bits),
			       bit_mgr));
    ASSERT_SAME_SYMBOLIC_NODE
      (model.maybe_get_region_for_mem_range (mem_range, integer_type_node),
       arr_1_reg);
  }

  /* Verify get_memory_offset for "arr[i]".  */
  {
    const region *arr_i_reg = model.get_lvalue (arr_i, nullptr);
    auto mem_offset = arr_i_reg->get_memory_offset (mgr);
    ASSERT_SAME_SYMBOLIC_NODE (mem_offset.get_cluster_region (),
			       *model.get_lvalue (arr, nullptr));
    auto mem_range = arr_i_reg->get_memory_range (mgr);
    ASSERT_EQ
      (mem_range.get_bit_range (),
       symbolic_bit_range (mem_offset.get_bit_offset (),
			   bit_mgr.get_concrete (int_size_bits)));
    ASSERT_SAME_SYMBOLIC_NODE
      (model.maybe_get_region_for_mem_range (mem_range, integer_type_node),
       arr_i_reg);
  }

  /* "arr[i] = i;" - this should remove the earlier bindings.  */
  model.set_value (arr_i, i, nullptr);
  ASSERT_EQ (model.get_rvalue (arr_i, nullptr), model.get_rvalue (i, nullptr));
  ASSERT_EQ (model.get_rvalue (arr_0, nullptr)->get_kind (), SK_UNKNOWN);

  /* "arr[0] = 17;" - this should remove the arr[i] binding.  */
  model.set_value (arr_0, int_17, nullptr);
  ASSERT_EQ (model.get_rvalue (arr_0, nullptr),
	     model.get_rvalue (int_17, nullptr));
  ASSERT_EQ (model.get_rvalue (arr_i, nullptr)->get_kind (), SK_UNKNOWN);
}

/* Smoketest of dereferencing a pointer via MEM_REF.  */

static void
test_mem_ref ()
{
  /*
    x = 17;
    p = &x;
    *p;
   */
  tree x = build_global_decl ("x", integer_type_node);
  tree int_star = build_pointer_type (integer_type_node);
  tree p = build_global_decl ("p", int_star);

  tree int_17 = build_int_cst (integer_type_node, 17);
  tree addr_of_x = build1 (ADDR_EXPR, int_star, x);
  tree ptype = build_pointer_type_for_mode (char_type_node, ptr_mode, true);
  tree offset_0 = build_int_cst (ptype, 0);
  tree star_p = build2 (MEM_REF, integer_type_node, p, offset_0);

  symbolic::node_manager node_mgr;
  region_model model (node_mgr);

  /* "x = 17;".  */
  model.set_value (x, int_17, nullptr);

  /* "p = &x;".  */
  model.set_value (p, addr_of_x, nullptr);

  const svalue *sval = model.get_rvalue (star_p, nullptr);
  ASSERT_EQ (sval->maybe_get_constant (), int_17);
}

/* Test for a POINTER_PLUS_EXPR followed by a MEM_REF.
   Analogous to this code:
     void test_6 (int a[10])
     {
       __analyzer_eval (a[3] == 42); [should be UNKNOWN]
       a[3] = 42;
       __analyzer_eval (a[3] == 42); [should be TRUE]
     }
   from data-model-1.c, which looks like this at the gimple level:
       # __analyzer_eval (a[3] == 42); [should be UNKNOWN]
       int *_1 = a_10(D) + 12;   # POINTER_PLUS_EXPR
       int _2 = *_1;             # MEM_REF
       _Bool _3 = _2 == 42;
       int _4 = (int) _3;
       __analyzer_eval (_4);

       # a[3] = 42;
       int *_5 = a_10(D) + 12;   # POINTER_PLUS_EXPR
       *_5 = 42;                 # MEM_REF

       # __analyzer_eval (a[3] == 42); [should be TRUE]
       int *_6 = a_10(D) + 12;   # POINTER_PLUS_EXPR
       int _7 = *_6;             # MEM_REF
       _Bool _8 = _7 == 42;
       int _9 = (int) _8;
       __analyzer_eval (_9);  */

static void
test_POINTER_PLUS_EXPR_then_MEM_REF ()
{
  tree int_star = build_pointer_type (integer_type_node);
  tree a = build_global_decl ("a", int_star);
  tree offset_12 = build_int_cst (size_type_node, 12);
  tree pointer_plus_expr = build2 (POINTER_PLUS_EXPR, int_star, a, offset_12);
  tree ptype = build_pointer_type_for_mode (char_type_node, ptr_mode, true);
  tree offset_0 = build_int_cst (ptype, 0);
  tree mem_ref = build2 (MEM_REF, integer_type_node,
			 pointer_plus_expr, offset_0);
  symbolic::node_manager node_mgr;
  region_model m (node_mgr);

  tree int_42 = build_int_cst (integer_type_node, 42);
  m.set_value (mem_ref, int_42, nullptr);
  ASSERT_EQ (m.get_rvalue (mem_ref, nullptr)->maybe_get_constant (), int_42);
}

/* Verify that malloc works.  */

static void
test_malloc ()
{
  tree int_star = build_pointer_type (integer_type_node);
  tree p = build_global_decl ("p", int_star);
  tree n = build_global_decl ("n", integer_type_node);
  tree n_times_4 = build2 (MULT_EXPR, size_type_node,
			   n, build_int_cst (size_type_node, 4));

  symbolic::node_manager node_mgr;
  test_region_model_context ctxt;
  region_model model (node_mgr);

  /* "p = malloc (n * 4);".  */
  const svalue *size_sval = model.get_rvalue (n_times_4, &ctxt);
  const region *reg
    = model.get_or_create_region_for_heap_alloc (size_sval, &ctxt);
  auto &mgr = node_mgr.get_region_model_manager ();
  const svalue *ptr = mgr.get_ptr_svalue (int_star, reg);
  model.set_value (model.get_lvalue (p, &ctxt), ptr, &ctxt);
  ASSERT_EQ (model.get_capacity (reg), size_sval);
}

/* Verify that alloca works.  */

static void
test_alloca ()
{
  auto_vec <tree> param_types;
  tree fndecl = make_fndecl (integer_type_node,
			     "test_fn",
			     param_types);
  allocate_struct_function (fndecl, true);


  tree int_star = build_pointer_type (integer_type_node);
  tree p = build_global_decl ("p", int_star);
  tree n = build_global_decl ("n", integer_type_node);
  tree n_times_4 = build2 (MULT_EXPR, size_type_node,
			   n, build_int_cst (size_type_node, 4));

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  test_region_model_context ctxt;
  region_model model (node_mgr);

  /* Push stack frame.  */
  const region *frame_reg
    = model.push_frame (*DECL_STRUCT_FUNCTION (fndecl),
			nullptr, nullptr, &ctxt);
  /* "p = alloca (n * 4);".  */
  const svalue *size_sval = model.get_rvalue (n_times_4, &ctxt);
  const region *reg = model.create_region_for_alloca (size_sval, &ctxt);
  ASSERT_EQ (reg->get_parent_region (), frame_reg);
  const svalue *ptr = mgr.get_ptr_svalue (int_star, reg);
  model.set_value (model.get_lvalue (p, &ctxt), ptr, &ctxt);
  ASSERT_EQ (model.get_capacity (reg), size_sval);

  /* Verify that the pointers to the alloca region are replaced by
     poisoned values when the frame is popped.  */
  model.pop_frame (nullptr, nullptr, &ctxt, nullptr);
  auto *sval = model.get_rvalue (p, nullptr);
  auto *sval_from_bv = sval->dyn_cast_svalue_from_bit_vector ();
  ASSERT_NE (sval_from_bv, nullptr);
  auto *poisoned_bv
    = sval_from_bv->get_bit_vector ().dyn_cast_poisoned_bit_vector ();
  ASSERT_NE (poisoned_bv, nullptr);
  ASSERT_EQ (poisoned_bv->get_poison_kind (), poison_kind::popped_stack);
}

/* Verify that svalue::involves_p works.  */

static void
test_involves_p ()
{
  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();

  tree int_star = build_pointer_type (integer_type_node);
  tree p = build_global_decl ("p", int_star);
  tree q = build_global_decl ("q", int_star);

  test_region_model_context ctxt;
  region_model model (node_mgr);
  const svalue *p_init = model.get_rvalue (p, &ctxt);
  const svalue *q_init = model.get_rvalue (q, &ctxt);

  ASSERT_TRUE (p_init->involves_p (*p_init));
  ASSERT_FALSE (p_init->involves_p (*q_init));

  const region *star_p_reg = mgr.get_symbolic_region (p_init);
  const region *star_q_reg = mgr.get_symbolic_region (q_init);

  const svalue *init_star_p = mgr.get_or_create_initial_value (star_p_reg);
  const svalue *init_star_q = mgr.get_or_create_initial_value (star_q_reg);

  ASSERT_TRUE (init_star_p->involves_p (*p_init));
  ASSERT_FALSE (p_init->involves_p (*init_star_p));
  ASSERT_FALSE (init_star_p->involves_p (*q_init));
  ASSERT_TRUE (init_star_q->involves_p (*q_init));
  ASSERT_FALSE (init_star_q->involves_p (*p_init));
}

/* Simulate:

   | struct quad {
   |   int m_i;
   |   // padding, potentially //
   |   struct coord m_vertex[4];
   | } q;

   Verify that we can roundtrip between regions and memory_range
   for "q.m_coord[q.m_i].m_x" and "q.m_coord[q.m_i].m_y"
   (which have symbolic start offsets).  */

static void
test_array_in_struct ()
{
  coord_test ct;

  tree quad_i_field = build_decl (UNKNOWN_LOCATION, FIELD_DECL,
			       get_identifier ("m_i"), integer_type_node);
  tree vert_arr_type = build_array_type_nelts (ct.m_coord_type, 3);
  tree quad_vertex_field
    = build_decl (UNKNOWN_LOCATION, FIELD_DECL,
		  get_identifier ("m_vertex"), vert_arr_type);
  tree quad_type = make_test_compound_type ("quad", true,
					    {quad_i_field, quad_vertex_field});

  tree q = build_global_decl ("q", quad_type);
  // "q.m_i":
  tree q_i = build3 (COMPONENT_REF, TREE_TYPE (quad_i_field),
		     q, quad_i_field, NULL_TREE);
  // "q.m_vertex":
  tree q_vertex = build3 (COMPONENT_REF, TREE_TYPE (quad_vertex_field),
			  q, quad_vertex_field, NULL_TREE);

  // "q.m_vertex[q.m_i]":
  tree q_vertex_q_i = build4 (ARRAY_REF, TREE_TYPE (ct.m_coord_type),
			      q_vertex, q_i, NULL_TREE, NULL_TREE);
  // "q.m_vertex[q.m_i].m_x":
  tree q_vertex_q_i_x = build3 (COMPONENT_REF, TREE_TYPE (ct.m_y_field),
				q_vertex_q_i, ct.m_x_field, NULL_TREE);
  // "q.m_vertex[q.m_i].m_y":
  tree q_vertex_q_i_y = build3 (COMPONENT_REF, TREE_TYPE (ct.m_y_field),
				q_vertex_q_i, ct.m_y_field, NULL_TREE);

  symbolic::node_manager node_mgr;
  auto &mgr = node_mgr.get_region_model_manager ();
  auto &bit_mgr = node_mgr.get_scalars ().get_bits ();
  region_model model (node_mgr);

  auto int_size_bits = concrete_bit_size (INT_TYPE_SIZE);

  const region *q_reg = model.get_lvalue (q, nullptr);
  diagnostics::markup::lowering_options opts;
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*q_reg, opts, "q");

  const region *vertex_reg = model.get_lvalue (q_vertex, nullptr);
  ASSERT_SYMBOLIC_NODE_MARKUP_TEXT_EQ (*vertex_reg, opts, "q.m_vertex");

  const region *x_reg = model.get_lvalue (q_vertex_q_i_x, nullptr);
  const region *y_reg = model.get_lvalue (q_vertex_q_i_y, nullptr);

  /* Verify memory range for the access of "q.m_vertex[q.m_i].m_x".  */
  {
    auto mem_range = x_reg->get_memory_range (mgr);
    ASSERT_SAME_SYMBOLIC_NODE (&mem_range.get_cluster_region (), q_reg);

    ASSERT_SAME_SYMBOLIC_NODE (mem_range.get_size (),
			       bit_mgr.get_concrete (int_size_bits));

    ASSERT_SAME_SYMBOLIC_NODE
      (model.maybe_get_region_for_mem_range (mem_range, NULL_TREE),
       x_reg);
  }

  /* Verify memory range for the access of "q.m_vertex[q.m_i].m_y".  */
  {
    auto mem_range = y_reg->get_memory_range (mgr);
    ASSERT_SAME_SYMBOLIC_NODE (&mem_range.get_cluster_region (), q_reg);

    ASSERT_SAME_SYMBOLIC_NODE (mem_range.get_size (),
			       bit_mgr.get_concrete (int_size_bits));

    /* Verify that we can get the region back from the symbolic
       memory range, even without a type.  */
    ASSERT_SAME_SYMBOLIC_NODE
      (model.maybe_get_region_for_mem_range (mem_range, NULL_TREE),
       y_reg);
  }
}

/* Check that we can construct a region from an awkward memory_range.  */

static void
test_maybe_get_region_for_mem_range ()
{
  coord_test ct;
  tree c = build_global_decl ("c", ct.m_coord_type);

  symbolic::node_manager node_mgr;
  auto &rmm = node_mgr.get_region_model_manager ();
  auto &bit_mgr = node_mgr.get_scalars ().get_bits ();
  auto &byte_mgr = node_mgr.get_scalars ().get_bytes ();
  region_model model (node_mgr);

  const region *reg = model.get_lvalue (c, nullptr);
  const cluster_region *cluster_reg = reg->get_cluster_region ();
  ASSERT_SAME_SYMBOLIC_NODE (reg, cluster_reg);

  // Fully concrete case
  {
    symbolic::memory_range mem_range
      (*cluster_reg,
       symbolic_from_concrete (concrete_bit_range (16_bits, 8_bits),
			       bit_mgr));
    auto *subreg = model.maybe_get_region_for_mem_range (mem_range, NULL_TREE);
    ASSERT_NE (subreg, nullptr);
    /* Check that the memory range roundtrips.  */
    ASSERT_EQ (subreg->get_memory_range (rmm),
	       mem_range);
  }

  // Symbolic start offset
  {
    placeholder_svalue sval
      (node_mgr.alloc_node_id (), size_type_node, "sval");
    auto &num_bytes = byte_mgr.get_scalar_from_svalue (sval);
    symbolic::memory_range mem_range
      (*cluster_reg,
       symbolic_bit_range (bits_from_bytes (num_bytes),
			   bit_mgr.get_concrete (8_bits)));
    auto *subreg = model.maybe_get_region_for_mem_range (mem_range, NULL_TREE);
    ASSERT_NE (subreg, nullptr);
  }
}

/* Run all of the selftests within this file.  */

void
analyzer_region_model_cc_tests ()
{
  test_tree_cmp_on_constants ();
  test_dump ();
  test_struct ();
  test_array_1 ();
  test_get_representative_tree ();
  test_unique_constants ();
  test_unique_unknowns ();
  test_initial_svalue_folding ();
  test_unaryop_svalue_folding ();
  test_binop_svalue_folding ();
  test_descendent_of_p ();
  test_bit_range_regions ();
  test_assignment ();
  test_compound_assignment ();
  test_stack_frames ();
  test_get_representative_path_var ();
  test_equality_1 ();
  test_canonicalization_2 ();
  test_canonicalization_3 ();
  test_canonicalization_4 ();
  test_state_merging ();
  test_constraint_merging ();
  test_widening_constraints ();
  test_iteration_1 ();
  test_malloc_constraints ();
  test_var ();
  test_array_2 ();
  test_mem_ref ();
  test_POINTER_PLUS_EXPR_then_MEM_REF ();
  test_malloc ();
  test_alloca ();
  test_involves_p ();
  test_array_in_struct ();
  test_maybe_get_region_for_mem_range ();
}

} // namespace selftest

#endif /* CHECKING_P */

} // namespace ana

#endif /* #if ENABLE_ANALYZER */
