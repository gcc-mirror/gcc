/* Finding reachable regions and values.
   Copyright (C) 2020-2026 Free Software Foundation, Inc.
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

#include "analyzer/common.h"

#include "ordered-hash-map.h"
#include "diagnostic.h"
#include "tree-diagnostic.h"

#include "analyzer/analyzer-logging.h"
#include "analyzer/call-string.h"
#include "analyzer/program-point.h"
#include "analyzer/store.h"
#include "analyzer/region-model.h"
#include "analyzer/region-model-reachability.h"
#include "analyzer/liveness-context.h"

#if ENABLE_ANALYZER

namespace ana {

static bool
recurse_into_children_p (const symbolic::value_node &val)
{
  /* Don't recurse into children for cropped bit vectors:
     the values aren't complete, so aren't live.  */
  if (auto *bv = val.dyn_cast_bit_vector ())
    if (bv->get_kind () == symbolic::bit_vector::kind::cropped)
      return false;
  return true;
}

reachable_regions::reachable_regions (region_model *model)
: m_model (model), m_store (model->get_store ()),
  m_reachable_cluster_regs (), m_mutable_cluster_regs ()
{
}

/* Callback called for each cluster when initializing this object.  */

void
reachable_regions::init_cluster_cb (const cluster_region &cluster_reg,
				    reachable_regions *this_ptr)
{
  this_ptr->init_cluster (cluster_reg);
}

/* Called for each cluster when initializing this object.  */
void
reachable_regions::init_cluster (const cluster_region &cluster_reg)
{
  /* Mark any globals as mutable (and traverse what they point to).  */
  if (cluster_reg.get_memory_space () == memory_space::globals)
    add (&cluster_reg, true);

  /* Mark any clusters that already escaped in previous unknown calls
     as mutable (and traverse what they currently point to).  */
  if (m_store->escaped_p (cluster_reg))
    add (&cluster_reg, true);

  if (const symbolic_region *sym_reg = cluster_reg.dyn_cast_symbolic_region ())
    {
      const svalue *ptr = sym_reg->get_pointer ();
      symbolic::liveness_context liveness_ctxt (value_set (), *m_model);
      if (ptr->implicitly_live_p (liveness_ctxt))
	add (&cluster_reg, true);
      switch (ptr->get_kind ())
	{
	default:
	  break;
	case SK_INITIAL:
	  {
	    /* If CLUSTER_REG is *INIT_VAL(REG) for some other REG, see if REG is
	       unbound and untouched.  If so, then add CLUSTER_REG as a root.  */
	    const initial_svalue *init_sval
	      = as_a <const initial_svalue *> (ptr);
	    const region *init_sval_reg = init_sval->get_region ();
	    const cluster_region *other_cluster_reg
	      = init_sval_reg->get_cluster_region ();
	    gcc_assert (other_cluster_reg);
	    const binding_cluster *other_cluster
	      = m_store->get_cluster (*other_cluster_reg);
	    if (other_cluster == nullptr
		|| !other_cluster->touched_p ())
	      add (&cluster_reg, true);
	  }
	  break;

	case SK_UNKNOWN:
	  {
	    /* If this cluster is due to dereferencing an unknown pointer,
	       any values written through the pointer could still
	       be live.  */
	    add (&cluster_reg, true);
	  }
	  break;
	}
    }
}

  /* Lazily mark the cluster containing REG as being reachable, recursively
     adding clusters reachable from REG's cluster.  */
void
reachable_regions::add (const region *reg, bool is_mutable)
{
  gcc_assert (reg);

  const cluster_region *cluster_reg = reg->get_cluster_region ();
  gcc_assert (cluster_reg);

  /* Bail out if this cluster is already in the sets at the IS_MUTABLE
     level of mutability.  */
  if (!is_mutable && m_reachable_cluster_regs.contains (cluster_reg))
    return;
  m_reachable_cluster_regs.add (cluster_reg);

  if (is_mutable)
    {
      if (m_mutable_cluster_regs.contains (cluster_reg))
	return;
      else
	m_mutable_cluster_regs.add (cluster_reg);
    }

  /* Add values within the cluster.  If any are pointers, add the pointee.  */
  if (binding_cluster *bind_cluster = m_store->get_cluster (*cluster_reg))
    {
      bind_cluster->for_each_value
	([] (const symbolic::value_node &val,
	     void *user_data) -> iter_result
	 {
	   ((reachable_regions *)user_data)->handle_value (val);
	   return iter_result::keep_going;
	 },
	 this);
    }
}

void
reachable_regions::handle_sval_cb (const svalue *sval,
				   reachable_regions *this_ptr)
{
  this_ptr->handle_value (*sval);
}

/* Add VAL.  If it is a pointer, add the pointed-to region.  */

void
reachable_regions::handle_value (const symbolic::value_node &val)
{
  auto cb = [] (const symbolic::value_node &val, void *user_data) -> bool
  {
    reachable_regions *rr = (reachable_regions *)user_data;
    if (!rr->m_reachable_svals.contains (&val))
      {
	rr->m_reachable_svals.insert (&val);
	rr->handle_value (val);
      }

    return recurse_into_children_p (val);
  };

  symbolic::value_node_visitor v {cb, this};
  val.accept_node_visitor (v);

  m_mutable_svals.insert (&val);

  if (auto sval = val.dyn_cast_svalue ())
    {
      if (auto *bit_vec_sval = sval->dyn_cast_svalue_from_bit_vector ())
	handle_value (bit_vec_sval->get_bit_vector ());

      if (auto *ptr = sval->maybe_get_symbolic_pointer ())
	{
	  /* Use const-ness of pointer type to affect mutability.  */
	  bool ptr_is_mutable = true;
	  if (sval->get_type ()
	      && TREE_CODE (sval->get_type ()) == POINTER_TYPE
	      && TYPE_READONLY (TREE_TYPE (sval->get_type ())))
	    {
	      ptr_is_mutable = false;
	    }
	  else
	    {
	      m_mutable_svals.insert (sval);
	    }
	  add (&ptr->get_cluster_region (), ptr_is_mutable);
	}
      if (const svalue *cast = sval->maybe_undo_cast ())
	handle_value (*cast);

      /* If SVAL is the result of a reversible operation, then the operands
	 are reachable.  */
      switch (sval->get_kind ())
	{
	default:
	  break;
	case SK_UNARYOP:
	  {
	    const unaryop_svalue *unaryop_sval = (const unaryop_svalue *)sval;
	    switch (unaryop_sval->get_op ())
	      {
	      default:
		break;
	      case NEGATE_EXPR:
		handle_value (*unaryop_sval->get_arg ());
		break;
	      }
	  }
	  break;
	case SK_BINOP:
	  {
	    const binop_svalue *binop_sval = (const binop_svalue *)sval;
	    switch (binop_sval->get_op ())
	      {
	      default:
		break;
	      case POINTER_PLUS_EXPR:
		handle_value (*binop_sval->get_arg0 ());
		handle_value (*binop_sval->get_arg1 ());
		break;
	      }
	  }
	}
    }

  if (auto *bv = val.dyn_cast_bit_vector ())
    if (auto *from_svalue = bv->dyn_cast_bit_vector_from_svalue ())
      handle_value (from_svalue->get_svalue ());
}

/* Add SVAL.  If it is a pointer, add the pointed-to region.
   Use PARAM_TYPE for determining mutability.  */

void
reachable_regions::handle_parm (const svalue *sval, tree param_type)
{
  bool is_mutable = true;
  if (param_type
      && TREE_CODE (param_type) == POINTER_TYPE
      &&  TYPE_READONLY (TREE_TYPE (param_type)))
    is_mutable = false;
  if (is_mutable)
    m_mutable_svals.insert (sval);
  else
    m_reachable_svals.insert (sval);
  if (const region *cluster_reg = sval->maybe_get_deref_cluster_region ())
    add (cluster_reg, is_mutable);
  if (auto *sval_from_bv = sval->dyn_cast_svalue_from_bit_vector ())
    {
      auto &bv = sval_from_bv->get_bit_vector ();
      if (auto *concat_bv = bv.dyn_cast_concat_bit_vector ())
	for (auto child_bv : *concat_bv)
	  if (auto *bv_from_sval = child_bv->dyn_cast_bit_vector_from_svalue ())
	    handle_value (bv_from_sval->get_svalue ());
    }
  if (const svalue *cast = sval->maybe_undo_cast ())
    handle_value (*cast);
}

/* Update the store to mark the clusters that were found to be mutable
   as having escaped.
   Notify CTXT about escaping function_decls.  */

void
reachable_regions::mark_escaped_clusters (region_model_context *ctxt)
{
  auto_vec<const function_region *> escaped_fn_regs
    (m_mutable_cluster_regs.elements ());
  for (hash_set<const cluster_region *>::iterator iter
	 = m_mutable_cluster_regs.begin ();
       iter != m_mutable_cluster_regs.end (); ++iter)
    {
      const cluster_region *cluster_reg = *iter;
      m_store->mark_as_escaped (cluster_reg,
				m_model->get_baseline_state ());

      /* If we have a function that's escaped, potentially add
	 it to the worklist.  */
      if (const function_region *fn_reg
	    = cluster_reg->dyn_cast_function_region ())
	escaped_fn_regs.quick_push (fn_reg);
    }
  if (ctxt)
    {
      /* Sort to ensure deterministic results.  */
      escaped_fn_regs.qsort (region::cmp_ptr_ptr);
      unsigned i;
      const function_region *fn_reg;
      FOR_EACH_VEC_ELT (escaped_fn_regs, i, fn_reg)
	ctxt->on_escaped_function (fn_reg->get_fndecl ());
    }
}

/* Dump SET to PP, sorting it to avoid churn when comparing dumps.  */

template <typename T>
static void
dump_set (const hash_set<const T *> &set, pretty_printer *pp)
{
  auto_vec<const T *> elements (set.elements ());
  for (typename hash_set<const T *>::iterator iter = set.begin ();
       iter != set.end (); ++iter)
    elements.quick_push (*iter);

  elements.qsort (T::cmp_ptr_ptr);

  unsigned i;
  const T *element;
  FOR_EACH_VEC_ELT (elements, i, element)
    {
      pp_string (pp, "  ");
      element->dump_to_pp (pp, true);
      pp_newline (pp);
    }
}

/* Dump a multiline representation of this object to PP.  */

void
reachable_regions::dump_to_pp (pretty_printer *pp) const
{
  pp_string (pp, "reachable clusters: ");
  pp_newline (pp);
  dump_set (m_reachable_cluster_regs, pp);

  pp_string (pp, "mutable clusters: ");
  pp_newline (pp);
  dump_set (m_mutable_cluster_regs, pp);

  pp_string (pp, "reachable svals: ");
  pp_newline (pp);
  m_reachable_svals.dump_to_pp (pp);

  pp_string (pp, "mutable svals: ");
  pp_newline (pp);
  m_mutable_svals.dump_to_pp (pp);
}

/* Dump a multiline representation of this object to stderr.  */

DEBUG_FUNCTION void
reachable_regions::dump () const
{
  tree_dump_pretty_printer pp (stderr);
  dump_to_pp (&pp);
}

} // namespace ana

#endif /* #if ENABLE_ANALYZER */
