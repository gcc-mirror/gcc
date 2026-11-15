/* Interprocedural analyses.
   Copyright (C) 2005-2027 Free Software Foundation, Inc.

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
#include "backend.h"
#include "target.h"
#include "rtl.h"
#include "tree.h"
#include "gimple.h"
#include "alloc-pool.h"
#include "tree-pass.h"
#include "ssa.h"
#include "tree-streamer.h"
#include "cgraph.h"
#include "diagnostic.h"
#include "fold-const.h"
#include "gimple-iterator.h"
#include "gimple-fold.h"
#include "tree-eh.h"
#include "calls.h"
#include "stor-layout.h"
#include "print-tree.h"
#include "gimplify.h"
#include "gimplify-me.h"
#include "gimple-walk.h"
#include "symbol-summary.h"
#include "sreal.h"
#include "ipa-cp.h"
#include "ipa-prop.h"
#include "tree-cfg.h"
#include "tree-dfa.h"
#include "tree-inline.h"
#include "ipa-fnsummary.h"
#include "ipa-modref-tree.h"
#include "ipa-modref.h"
#include "gimple-pretty-print.h"
#include "ipa-utils.h"
#include "dbgcnt.h"
#include "domwalk.h"
#include "builtins.h"
#include "tree-cfgcleanup.h"
#include "options.h"
#include "symtab-clones.h"
#include "attr-fnspec.h"
#include "pointer-query.h"
#include "gimple-range.h"
#include "value-range-storage.h"
#include "vr-values.h"
#include "lto-streamer.h"
#include "attribs.h"
#include "attr-callback.h"
#include "callback-info.h"

/* Function summary where the parameter infos are actually stored. */
ipa_node_params_t *ipa_node_params_sum = NULL;

function_summary <ipcp_transformation *> *ipcp_transformation_sum = NULL;

/* Edge summary for IPA-CP edge information.  */
ipa_edge_args_sum_t *ipa_edge_args_sum;

/* Traits for a hash table for reusing ranges.  */

struct ipa_vr_ggc_hash_traits : public ggc_cache_remove <ipa_vr *>
{
  typedef ipa_vr *value_type;
  typedef const vrange *compare_type;
  static hashval_t
  hash (const ipa_vr *p)
    {
      // This never get called, except in the verification code, as
      // ipa_get_value_range() calculates the hash itself.  This
      // function is mostly here for completeness' sake.
      value_range vr;
      p->get_vrange (vr);
      inchash::hash hstate;
      add_vrange (vr, hstate);
      return hstate.end ();
    }
  static bool
  equal (const ipa_vr *a, const vrange *b)
    {
      return a->equal_p (*b);
    }
  static const bool empty_zero_p = true;
  static void
  mark_empty (ipa_vr *&p)
    {
      p = NULL;
    }
  static bool
  is_empty (const ipa_vr *p)
    {
      return p == NULL;
    }
  static bool
  is_deleted (const ipa_vr *p)
    {
      return p == reinterpret_cast<const ipa_vr *> (1);
    }
  static void
  mark_deleted (ipa_vr *&p)
    {
      p = reinterpret_cast<ipa_vr *> (1);
    }
};

/* Hash table for avoid repeated allocations of equal ranges.  */
static GTY ((cache)) hash_table<ipa_vr_ggc_hash_traits> *ipa_vr_hash_table;

/* Holders of ipa cgraph hooks: */
static struct cgraph_node_hook_list *function_insertion_hook_holder;

/* Description of a reference to an IPA constant.  */
struct ipa_cst_ref_desc
{
  /* Edge that corresponds to the statement which took the reference.  */
  struct cgraph_edge *cs;
  /* Linked list of duplicates created when call graph edges are cloned.  */
  struct ipa_cst_ref_desc *next_duplicate;
  /* Number of references in IPA structures, IPA_UNDESCRIBED_USE if the value
     is out of control.  */
  int refcount;
};

/* Allocation pool for reference descriptions.  */

static object_allocator<ipa_cst_ref_desc> ipa_refdesc_pool
  ("IPA-PROP ref descriptions");

ipa_vr::ipa_vr ()
  : m_storage (NULL),
    m_type (NULL)
{
}

ipa_vr::ipa_vr (const vrange &r)
  : m_storage (ggc_alloc_vrange_storage (r, false /* shared_p */)),
    m_type (r.type ())
{
}

bool
ipa_vr::equal_p (const vrange &r) const
{
  gcc_checking_assert (!r.undefined_p ());
  return (types_compatible_p (m_type, r.type ()) && m_storage->equal_p (r));
}

bool
ipa_vr::equal_p (const ipa_vr &o) const
{
  if (!known_p ())
    return !o.known_p ();

  if (!types_compatible_p (m_type, o.m_type))
    return false;

  value_range r;
  o.get_vrange (r);
  return m_storage->equal_p (r);
}

void
ipa_vr::get_vrange (value_range &r) const
{
  r.set_range_class (m_type);
  m_storage->get_vrange (r, m_type);
}

void
ipa_vr::set_unknown ()
{
  if (m_storage)
    ggc_free (m_storage);

  m_storage = NULL;
}

void
ipa_vr::streamer_read (lto_input_block *ib, data_in *data_in)
{
  struct bitpack_d bp = streamer_read_bitpack (ib);
  bool known = bp_unpack_value (&bp, 1);
  if (known)
    {
      value_range vr;
      streamer_read_value_range (ib, data_in, vr);
      if (!m_storage || !m_storage->fits_p (vr))
	{
	  if (m_storage)
	    ggc_free (m_storage);
	  m_storage = ggc_alloc_vrange_storage (vr);
	}
      m_storage->set_vrange (vr);
      m_type = vr.type ();
    }
  else
    {
      m_storage = NULL;
      m_type = NULL;
    }
}

void
ipa_vr::streamer_write (output_block *ob) const
{
  struct bitpack_d bp = bitpack_create (ob->main_stream);
  bp_pack_value (&bp, !!m_storage, 1);
  streamer_write_bitpack (&bp);
  if (m_storage)
    {
      value_range vr (m_type);
      m_storage->get_vrange (vr, m_type);
      streamer_write_vrange (ob, vr);
    }
}

void
ipa_vr::dump (FILE *out) const
{
  if (known_p ())
    {
      value_range vr (m_type);
      m_storage->get_vrange (vr, m_type);
      vr.dump (out);
    }
  else
    fprintf (out, "NO RANGE");
}

// These stubs are because we use an ipa_vr in a hash_traits and
// hash-traits.h defines an extern of gt_ggc_mx (T &) instead of
// picking up the gt_ggc_mx (T *) version.
void
gt_pch_nx (ipa_vr *&x)
{
  return gt_pch_nx ((ipa_vr *) x);
}

void
gt_ggc_mx (ipa_vr *&x)
{
  return gt_ggc_mx ((ipa_vr *) x);
}

/* Analysis summery of function call return value.  */
struct GTY(()) ipa_return_value_summary
{
  /* Known value range.
     This needs to be wrapped in struccture due to specific way
     we allocate ipa_vr. */
  ipa_vr *vr;
};

/* Function summary for return values.  */
class ipa_return_value_sum_t : public function_summary <ipa_return_value_summary *>
{
public:
  ipa_return_value_sum_t (symbol_table *table, bool ggc):
    function_summary <ipa_return_value_summary *> (table, ggc) { }

  /* Hook that is called by summary when a node is duplicated.  */
  void duplicate (cgraph_node *,
		  cgraph_node *,
		  ipa_return_value_summary *data,
		  ipa_return_value_summary *data2) final override
  {
    *data2=*data;
  }
};

/* Structure holding the information that all stores to FLD_OFFSET (measured in
   bytes) of a particular record type REC_TYPE was storing a pointer to
   function FN or that there were multiple functions, which is denoted by fn
   being nullptr. */

struct GTY((for_user)) noted_fnptr_store
{
  tree rec_type;
  tree fn;
  unsigned fld_offset;
};

/* Hash traits to have a hash table of noted_fnptr_stores.  */

struct noted_fnptr_hasher : ggc_ptr_hash <noted_fnptr_store>
{
  static hashval_t hash (noted_fnptr_store *);
  static bool equal (noted_fnptr_store *,
		     noted_fnptr_store *);
};

hashval_t
noted_fnptr_hasher::hash (noted_fnptr_store *val)
{
  return iterative_hash_host_wide_int (val->fld_offset,
				       TYPE_UID (val->rec_type));
}

bool
noted_fnptr_hasher::equal (noted_fnptr_store *v1,
			   noted_fnptr_store *v2)
{
  return (v1->rec_type == v2->rec_type
	  && v1->fld_offset == v2->fld_offset);
}


/* Structure holding the information that all stores to OFFSET of a particular
   record type RECTYPE was storing a pointer to specific function or that there
   were multiple such functions. */

static GTY(()) hash_table <noted_fnptr_hasher> *noted_fnptrs_in_records;

/* Variable hoding the return value summary.  */
static GTY(()) function_summary <ipa_return_value_summary *> *ipa_return_value_sum;

/* GC root keeping trees referenced by ipcp_cst_values_pool alive between
   pass_ipa_cp and pass_ipa_inline.  */
vec<tree, va_gc> *ipcp_cst_values_gc_roots;


/* Return true if DECL_FUNCTION_SPECIFIC_OPTIMIZATION of the decl associated
   with NODE should prevent us from analyzing it for the purposes of IPA-CP.  */

static bool
ipa_func_spec_opts_forbid_analysis_p (struct cgraph_node *node)
{
  tree fs_opts = DECL_FUNCTION_SPECIFIC_OPTIMIZATION (node->decl);

  if (!fs_opts)
    return false;
  return !opt_for_fn (node->decl, optimize) || !opt_for_fn (node->decl, flag_ipa_cp);
}

/* Return index of the formal whose tree is PTREE in function which corresponds
   to INFO.  */

static int
ipa_get_param_decl_index_1 (vec<ipa_param_descriptor, va_gc> *descriptors,
			    tree ptree)
{
  int i, count;

  count = vec_safe_length (descriptors);
  for (i = 0; i < count; i++)
    if ((*descriptors)[i].decl_or_type == ptree)
      return i;

  return -1;
}

/* Return index of the formal whose tree is PTREE in function which corresponds
   to INFO.  */

int
ipa_get_param_decl_index (class ipa_node_params *info, tree ptree)
{
  return ipa_get_param_decl_index_1 (info->descriptors, ptree);
}

static void
ipa_duplicate_jump_function (cgraph_edge *src, cgraph_edge *dst,
			     ipa_jump_func *src_jf, ipa_jump_func *dst_jf);

/* Populate the param_decl field in parameter DESCRIPTORS that correspond to
   NODE.  */

static void
ipa_populate_param_decls (struct cgraph_node *node,
			  vec<ipa_param_descriptor, va_gc> &descriptors)
{
  tree fndecl;
  tree fnargs;
  tree parm;
  int param_num;

  fndecl = node->decl;
  gcc_assert (gimple_has_body_p (fndecl));
  fnargs = DECL_ARGUMENTS (fndecl);
  param_num = 0;
  for (parm = fnargs; parm; parm = DECL_CHAIN (parm))
    {
      descriptors[param_num].decl_or_type = parm;
      unsigned int cost = estimate_move_cost (TREE_TYPE (parm), true);
      descriptors[param_num].move_cost = cost;
      /* Watch overflow, move_cost is a bitfield.  */
      gcc_checking_assert (cost == descriptors[param_num].move_cost);
      param_num++;
    }
}

/* Return how many formal parameters FNDECL has.  */

int
count_formal_params (tree fndecl)
{
  tree parm;
  int count = 0;
  gcc_assert (gimple_has_body_p (fndecl));

  for (parm = DECL_ARGUMENTS (fndecl); parm; parm = DECL_CHAIN (parm))
    count++;

  return count;
}

/* Return the declaration of Ith formal parameter of the function corresponding
   to INFO.  Note there is no setter function as this array is built just once
   using ipa_initialize_node_params. */

void
ipa_dump_param (FILE *file, class ipa_node_params *info, int i)
{
  fprintf (file, "param #%i", i);
  if ((*info->descriptors)[i].decl_or_type)
    {
      fprintf (file, " ");
      print_generic_expr (file, (*info->descriptors)[i].decl_or_type);
    }
}

/* If necessary, allocate vector of parameter descriptors in info of NODE.
   Return true if they were allocated, false if not.  */

static bool
ipa_alloc_node_params (struct cgraph_node *node, int param_count)
{
  ipa_node_params *info = ipa_node_params_sum->get_create (node);

  if (!info->descriptors && param_count)
    {
      vec_safe_grow_cleared (info->descriptors, param_count, true);
      return true;
    }
  else
    return false;
}

/* Initialize the ipa_node_params structure associated with NODE by counting
   the function parameters, creating the descriptors and populating their
   param_decls.  */

void
ipa_initialize_node_params (struct cgraph_node *node)
{
  ipa_node_params *info = ipa_node_params_sum->get_create (node);

  if (!info->descriptors
      && ipa_alloc_node_params (node, count_formal_params (node->decl)))
    ipa_populate_param_decls (node, *info->descriptors);
}

/* Print VAL which is extracted from a jump function to F.  */

void
ipa_print_constant_value (FILE *f, tree val)
{
  print_generic_expr (f, val);

  /* This is in keeping with values_equal_for_ipcp_p.  */
  if (TREE_CODE (val) == ADDR_EXPR
      && (TREE_CODE (TREE_OPERAND (val, 0)) == CONST_DECL
	  || (TREE_CODE (TREE_OPERAND (val, 0)) == VAR_DECL
	      && DECL_IN_CONSTANT_POOL (TREE_OPERAND (val, 0)))))
    {
      fputs (" -> ", f);
      print_generic_expr (f, DECL_INITIAL (TREE_OPERAND (val, 0)));
    }
}

/* Print contents of JFUNC to F.  If CTX is non-NULL, dump it too.  */

DEBUG_FUNCTION void
ipa_dump_jump_function (FILE *f, ipa_jump_func *jump_func,
			class ipa_polymorphic_call_context *ctx)
{
  enum jump_func_type type = jump_func->type;

  if (type == IPA_JF_UNKNOWN)
    fprintf (f, "UNKNOWN\n");
  else if (type == IPA_JF_CONST)
    {
      fprintf (f, "CONST: ");
      ipa_print_constant_value (f, jump_func->value.constant.value);
      fprintf (f, "\n");
    }
  else if (type == IPA_JF_CONST_UNKNOWN_OFFSET)
    {
      fprintf (f, "CONST UNKNOWN OFFSET: ");
      ipa_print_constant_value (f, jump_func->value.constant_unknown_offset);
      fprintf (f, "\n");
    }
  else if (type == IPA_JF_PASS_THROUGH)
    {
      fprintf (f, "PASS THROUGH: ");
      fprintf (f, "%d, op %s",
	       jump_func->value.pass_through.formal_id,
	       get_tree_code_name(jump_func->value.pass_through.operation));
      if (jump_func->value.pass_through.operation != NOP_EXPR)
	{
	  fprintf (f, " ");
	  if (jump_func->value.pass_through.operand)
	    print_generic_expr (f, jump_func->value.pass_through.operand);
	  else if (TREE_CODE_CLASS (jump_func->value.pass_through.operation)
		   != tcc_unary)
	    {
	      gcc_checking_assert (jump_func->value.pass_through.operation
				   == POINTER_PLUS_EXPR);
	      fprintf (f, "unknown_offset");
	    }
	  fprintf (f, " (in type ");
	  print_generic_expr (f, jump_func->value.pass_through.op_type);
	  fprintf (f, ")");
	}
      if (jump_func->value.pass_through.agg_preserved)
	fprintf (f, ", agg_preserved");
      if (jump_func->value.pass_through.refdesc_decremented)
	fprintf (f, ", refdesc_decremented");
      fprintf (f, "\n");
    }
  else if (type == IPA_JF_ANCESTOR)
    {
      fprintf (f, "ANCESTOR: ");
      fprintf (f, "%d, offset " HOST_WIDE_INT_PRINT_DEC,
	       jump_func->value.ancestor.formal_id,
	       jump_func->value.ancestor.offset);
      if (jump_func->value.ancestor.agg_preserved)
	fprintf (f, ", agg_preserved");
      if (jump_func->value.ancestor.keep_null)
	fprintf (f, ", keep_null");
      fprintf (f, "\n");
    }

  if (jump_func->agg.items)
    {
      struct ipa_agg_jf_item *item;
      int j;

      fprintf (f, "         Aggregate passed by %s:\n",
	       jump_func->agg.by_ref ? "reference" : "value");
      FOR_EACH_VEC_ELT (*jump_func->agg.items, j, item)
	{
	  fprintf (f, "           offset: " HOST_WIDE_INT_PRINT_DEC ", ",
		   item->offset);
	  fprintf (f, "type: ");
	  print_generic_expr (f, item->type);
	  fprintf (f, ", ");
	  if (item->jftype == IPA_JF_PASS_THROUGH)
	    fprintf (f, "PASS THROUGH: %d,",
		     item->value.pass_through.formal_id);
	  else if (item->jftype == IPA_JF_LOAD_AGG)
	    {
	      fprintf (f, "LOAD AGG: %d",
		       item->value.pass_through.formal_id);
	      fprintf (f, " [offset: " HOST_WIDE_INT_PRINT_DEC ", by %s],",
		       item->value.load_agg.offset,
		       item->value.load_agg.by_ref ? "reference"
		       : "value");
	    }

	  if (item->jftype == IPA_JF_PASS_THROUGH
	      || item->jftype == IPA_JF_LOAD_AGG)
	    {
	      fprintf (f, " op %s",
		       get_tree_code_name (item->value.pass_through.operation));
	      if (item->value.pass_through.operation != NOP_EXPR)
		{
		  fprintf (f, " ");
		  if (item->value.pass_through.operand)
		    print_generic_expr (f, item->value.pass_through.operand);
		  else if (TREE_CODE_CLASS (item->value.pass_through.operation)
			   != tcc_unary)
		    {
		      gcc_checking_assert (item->value.pass_through.operation
					   == POINTER_PLUS_EXPR);
		      fprintf (f, "unknown_offset");
		    }
		  fprintf (f, " (in type ");
		  print_generic_expr (f, item->value.pass_through.op_type);
		  fprintf (f, ")");
		}
	    }
	  else if (item->jftype == IPA_JF_CONST)
	    {
	      fprintf (f, "CONST: ");
	      ipa_print_constant_value (f, item->value.constant);
	    }
	  else if (item->jftype == IPA_JF_CONST_UNKNOWN_OFFSET)
	    {
	      fprintf (f, "CONST UNKNOWN OFFSET: ");
	      ipa_print_constant_value (f, item->value.constant_unknown_offset);
	    }
	  else if (item->jftype == IPA_JF_UNKNOWN)
	    fprintf (f, "UNKNOWN: " HOST_WIDE_INT_PRINT_DEC " bits",
		     tree_to_uhwi (TYPE_SIZE (item->type)));
	  fprintf (f, "\n");
	}
    }

  if (ctx && !ctx->useless_p ())
    {
      fprintf (f, "         Context: ");
      ctx->dump (dump_file);
    }

  if (jump_func->m_vr)
    {
      fprintf (f, "         ");
      jump_func->m_vr->dump (f);
      fprintf (f, "\n");
    }
  else
    fprintf (f, "         Unknown VR\n");
}

/* Print the jump functions associated with call graph edge CS to file F.  */

static void
ipa_print_node_jump_functions_for_edge (FILE *f, struct cgraph_edge *cs)
{
  ipa_edge_args *args = ipa_edge_args_sum->get (cs);
  int count = ipa_get_cs_argument_count (args);

  for (int i = 0; i < count; i++)
    {
      struct ipa_jump_func *jump_func = ipa_get_ith_jump_func (args, i);
      class ipa_polymorphic_call_context *ctx
	= ipa_get_ith_polymorhic_call_context (args, i);

      fprintf (f, "       param %d: ", i);
      ipa_dump_jump_function (f, jump_func, ctx);
    }
}


/* Print the jump functions of all arguments on all call graph edges going from
   NODE to file F.  */

void
ipa_print_node_jump_functions (FILE *f, struct cgraph_node *node)
{
  struct cgraph_edge *cs;

  fprintf (f, "  Jump functions of caller  %s:\n", node->dump_name ());
  for (cs = node->callees; cs; cs = cs->next_callee)
    {

      fprintf (f, "    callsite  %s -> %s : \n",
	       node->dump_name (),
	       cs->callee->dump_name ());
      if (!ipa_edge_args_info_available_for_edge_p (cs))
	fprintf (f, "       no arg info\n");
      else
        ipa_print_node_jump_functions_for_edge (f, cs);
    }

  for (cs = node->indirect_calls; cs; cs = cs->next_callee)
    {
      fprintf (f, "    ");
      cs->indirect_info->dump (f, false);
      if (cs->call_stmt)
	{
	  fprintf (f, ", for stmt ");
	  print_gimple_stmt (f, cs->call_stmt, 0, TDF_SLIM);
	}
      else
	fprintf (f, "\n");
      if (!ipa_edge_args_info_available_for_edge_p (cs))
	fprintf (f, "       no arg info\n");
      else
        ipa_print_node_jump_functions_for_edge (f, cs);
    }
}

/* Print ipa_jump_func data structures of all nodes in the call graph to F.  */

void
ipa_print_all_jump_functions (FILE *f)
{
  struct cgraph_node *node;

  fprintf (f, "\nJump functions:\n");
  FOR_EACH_FUNCTION (node)
    {
      ipa_print_node_jump_functions (f, node);
    }
}

/* Set jfunc to be a know-really nothing jump function.  */

static void
ipa_set_jf_unknown (struct ipa_jump_func *jfunc)
{
  jfunc->type = IPA_JF_UNKNOWN;
}

/* Set DST to be a copy of another SRC.  The two functions will share their
   rdesc.  */

static void
ipa_set_jf_cst_copy (struct ipa_jump_func *dst,
		     struct ipa_jump_func *src)

{
  gcc_checking_assert (src->type == IPA_JF_CONST);
  dst->type = IPA_JF_CONST;
  dst->value.constant = src->value.constant;
}

/* Set DST to be a copy of another jump function SRC but possibly adjust it to
   a new passed type PARM_TYPE.  If the adjustment fails, the jump function can
   end up being set to the unknown type.  If the conversion is not necessary or
   it succeeds and if the destination rdesc has not been already used, the two
   functions will share their rdesc.  */

static void
ipa_convert_prop_cst_jf (struct ipa_jump_func *dst,
			 struct ipa_jump_func *src,
			 tree parm_type)

{
  gcc_checking_assert (src->type == IPA_JF_CONST);
  tree new_val = ipacp_value_safe_for_type (parm_type,
					    ipa_get_jf_constant (src));
  if (new_val)
    {
      bool rd = ipa_get_jf_pass_through_refdesc_decremented (dst);

      dst->type = IPA_JF_CONST;
      dst->value.constant.value = new_val;
      if (!rd)
	dst->value.constant.rdesc = src->value.constant.rdesc;
      else
	ipa_zap_jf_refdesc (dst);
    }
  else
    ipa_set_jf_unknown (dst);
}

/* Set JFUNC to be a constant jmp function.  */

static void
ipa_set_jf_constant (struct ipa_jump_func *jfunc, tree constant,
		     struct cgraph_edge *cs)
{
  jfunc->type = IPA_JF_CONST;
  jfunc->value.constant.value = unshare_expr_without_location (constant);

  if (TREE_CODE (constant) == ADDR_EXPR
      && (TREE_CODE (TREE_OPERAND (constant, 0)) == FUNCTION_DECL
	  || (VAR_P (TREE_OPERAND (constant, 0))
	      && TREE_STATIC (TREE_OPERAND (constant, 0)))))
    {
      struct ipa_cst_ref_desc *rdesc;

      rdesc = ipa_refdesc_pool.allocate ();
      rdesc->cs = cs;
      rdesc->next_duplicate = NULL;
      rdesc->refcount = 1;
      jfunc->value.constant.rdesc = rdesc;
    }
  else
    jfunc->value.constant.rdesc = NULL;
}

/* Set JFUNC to be an unknown-offset constant jump function holding base
   address CONSTANT.  */

static void
ipa_set_jf_constant_unknown_offset (struct ipa_jump_func *jfunc, tree constant)
{
  jfunc->type = IPA_JF_CONST_UNKNOWN_OFFSET;
  jfunc->value.constant_unknown_offset
    = unshare_expr_without_location (constant);
}

/* Set JFUNC to be a simple pass-through jump function.  */
static void
ipa_set_jf_simple_pass_through (struct ipa_jump_func *jfunc, int formal_id,
				bool agg_preserved)
{
  jfunc->type = IPA_JF_PASS_THROUGH;
  jfunc->value.pass_through.operand = NULL_TREE;
  jfunc->value.pass_through.op_type = NULL_TREE;
  jfunc->value.pass_through.formal_id = formal_id;
  jfunc->value.pass_through.operation = NOP_EXPR;
  jfunc->value.pass_through.agg_preserved = agg_preserved;
  jfunc->value.pass_through.refdesc_decremented = false;
}

/* Set JFUNC to be an unary pass through jump function.  */

static void
ipa_set_jf_unary_pass_through (struct ipa_jump_func *jfunc, int formal_id,
			       enum tree_code operation, tree op_type)
{
  jfunc->type = IPA_JF_PASS_THROUGH;
  jfunc->value.pass_through.operand = NULL_TREE;
  jfunc->value.pass_through.op_type = op_type;
  jfunc->value.pass_through.formal_id = formal_id;
  jfunc->value.pass_through.operation = operation;
  jfunc->value.pass_through.agg_preserved = false;
  jfunc->value.pass_through.refdesc_decremented = false;
}
/* Set JFUNC to be an arithmetic pass through jump function.  */

static void
ipa_set_jf_arith_pass_through (struct ipa_jump_func *jfunc, int formal_id,
			       tree operand, enum tree_code operation,
			       tree op_type)
{
  gcc_checking_assert (operand || operation == POINTER_PLUS_EXPR);
  jfunc->type = IPA_JF_PASS_THROUGH;
  jfunc->value.pass_through.operand
    = operand ? unshare_expr_without_location (operand) : NULL_TREE;
  jfunc->value.pass_through.op_type = op_type;
  jfunc->value.pass_through.formal_id = formal_id;
  jfunc->value.pass_through.operation = operation;
  jfunc->value.pass_through.agg_preserved = false;
  jfunc->value.pass_through.refdesc_decremented = false;
}

/* Set JFUNC to be an ancestor jump function.  */

static void
ipa_set_ancestor_jf (struct ipa_jump_func *jfunc, HOST_WIDE_INT offset,
		     int formal_id, bool agg_preserved, bool keep_null)
{
  jfunc->type = IPA_JF_ANCESTOR;
  jfunc->value.ancestor.formal_id = formal_id;
  jfunc->value.ancestor.offset = offset;
  jfunc->value.ancestor.agg_preserved = agg_preserved;
  jfunc->value.ancestor.keep_null = keep_null;
}

/* Get IPA BB information about the given BB.  FBI is the context of analysis
   of this function body.  */

static struct ipa_bb_info *
ipa_get_bb_info (struct ipa_func_body_info *fbi, basic_block bb)
{
  gcc_checking_assert (fbi);
  return &fbi->bb_infos[bb->index];
}

/* Structure to be passed in between detect_type_change and
   check_stmt_for_type_change.  */

struct prop_type_change_info
{
  /* Offset into the object where there is the virtual method pointer we are
     looking for.  */
  HOST_WIDE_INT offset;
  /* The declaration or SSA_NAME pointer of the base that we are checking for
     type change.  */
  tree object;
  /* Set to true if dynamic type change has been detected.  */
  bool type_maybe_changed;
};

/* Return true if STMT can modify a virtual method table pointer.

   This function makes special assumptions about both constructors and
   destructors which are all the functions that are allowed to alter the VMT
   pointers.  It assumes that destructors begin with assignment into all VMT
   pointers and that constructors essentially look in the following way:

   1) The very first thing they do is that they call constructors of ancestor
   sub-objects that have them.

   2) Then VMT pointers of this and all its ancestors is set to new values
   corresponding to the type corresponding to the constructor.

   3) Only afterwards, other stuff such as constructor of member sub-objects
   and the code written by the user is run.  Only this may include calling
   virtual functions, directly or indirectly.

   There is no way to call a constructor of an ancestor sub-object in any
   other way.

   This means that we do not have to care whether constructors get the correct
   type information because they will always change it (in fact, if we define
   the type to be given by the VMT pointer, it is undefined).

   The most important fact to derive from the above is that if, for some
   statement in the section 3, we try to detect whether the dynamic type has
   changed, we can safely ignore all calls as we examine the function body
   backwards until we reach statements in section 2 because these calls cannot
   be ancestor constructors or destructors (if the input is not bogus) and so
   do not change the dynamic type (this holds true only for automatically
   allocated objects but at the moment we devirtualize only these).  We then
   must detect that statements in section 2 change the dynamic type and can try
   to derive the new type.  That is enough and we can stop, we will never see
   the calls into constructors of sub-objects in this code.  Therefore we can
   safely ignore all call statements that we traverse.
  */

static bool
stmt_may_be_vtbl_ptr_store (gimple *stmt)
{
  if (is_gimple_call (stmt))
    return false;
  if (gimple_clobber_p (stmt))
    return false;
  else if (gassign *a_stmt = dyn_cast<gassign *> (stmt))
    {
      tree lhs = gimple_assign_lhs (a_stmt);

      if (!AGGREGATE_TYPE_P (TREE_TYPE (lhs)))
	{
	  if (flag_strict_aliasing
	      && !POINTER_TYPE_P (TREE_TYPE (lhs)))
	    return false;

	  if (TREE_CODE (lhs) == COMPONENT_REF
	      && !DECL_VIRTUAL_P (TREE_OPERAND (lhs, 1)))
	    return false;
	  /* In the future we might want to use get_ref_base_and_extent to find
	     if there is a field corresponding to the offset and if so, proceed
	     almost like if it was a component ref.  */
	}
    }
  return true;
}

/* Callback of walk_aliased_vdefs and a helper function for detect_type_change
   to check whether a particular statement may modify the virtual table
   pointerIt stores its result into DATA, which points to a
   prop_type_change_info structure.  */

static bool
check_stmt_for_type_change (ao_ref *ao ATTRIBUTE_UNUSED, tree vdef, void *data)
{
  gimple *stmt = SSA_NAME_DEF_STMT (vdef);
  struct prop_type_change_info *tci = (struct prop_type_change_info *) data;

  if (stmt_may_be_vtbl_ptr_store (stmt))
    {
      tci->type_maybe_changed = true;
      return true;
    }
  else
    return false;
}

/* See if ARG is PARAM_DECl describing instance passed by pointer
   or reference in FUNCTION.  Return false if the dynamic type may change
   in between beginning of the function until CALL is invoked.

   Generally functions are not allowed to change type of such instances,
   but they call destructors.  We assume that methods cannot destroy the THIS
   pointer.  Also as a special cases, constructor and destructors may change
   type of the THIS pointer.  */

static bool
param_type_may_change_p (tree function, tree arg, gimple *call)
{
  /* Pure functions cannot do any changes on the dynamic type;
     that require writing to memory.  */
  if (flags_from_decl_or_type (function) & (ECF_PURE | ECF_CONST))
    return false;
  /* We need to check if we are within inlined constructor
     or destructor (ideally we would have way to check that the
     inline cdtor is actually working on ARG, but we don't have
     easy tie on this, so punt on all non-pure cdtors.
     We may also record the types of cdtors and once we know type
     of the instance match them.

     Also code unification optimizations may merge calls from
     different blocks making return values unreliable.  So
     do nothing during late optimization.  */
  if (DECL_STRUCT_FUNCTION (function)->after_inlining)
    return true;
  if (TREE_CODE (arg) == SSA_NAME
      && SSA_NAME_IS_DEFAULT_DEF (arg)
      && TREE_CODE (SSA_NAME_VAR (arg)) == PARM_DECL)
    {
      /* Normal (non-THIS) argument.  */
      if ((SSA_NAME_VAR (arg) != DECL_ARGUMENTS (function)
	   || TREE_CODE (TREE_TYPE (function)) != METHOD_TYPE)
	  /* THIS pointer of an method - here we want to watch constructors
	     and destructors as those definitely may change the dynamic
	     type.  */
	  || (TREE_CODE (TREE_TYPE (function)) == METHOD_TYPE
	      && !DECL_CXX_CONSTRUCTOR_P (function)
	      && !DECL_CXX_DESTRUCTOR_P (function)
	      && (SSA_NAME_VAR (arg) == DECL_ARGUMENTS (function))))
	{
	  /* Walk the inline stack and watch out for ctors/dtors.  */
	  for (tree block = gimple_block (call); block && TREE_CODE (block) == BLOCK;
	       block = BLOCK_SUPERCONTEXT (block))
	    if (inlined_polymorphic_ctor_dtor_block_p (block, false))
	      return true;
	  return false;
	}
    }
  return true;
}

/* Detect whether the dynamic type of ARG of COMP_TYPE has changed (before
   callsite CALL) by looking for assignments to its virtual table pointer.  If
   it is, return true.  ARG is the object itself (not a pointer
   to it, unless dereferenced).  BASE is the base of the memory access as
   returned by get_ref_base_and_extent, as is the offset.

   This is helper function for detect_type_change and detect_type_change_ssa
   that does the heavy work which is usually unnecessary.  */

static bool
detect_type_change_from_memory_writes (ipa_func_body_info *fbi, tree arg,
				       tree base, tree comp_type, gcall *call,
				       HOST_WIDE_INT offset)
{
  struct prop_type_change_info tci;
  ao_ref ao;

  gcc_checking_assert (DECL_P (arg)
		       || TREE_CODE (arg) == MEM_REF
		       || handled_component_p (arg));

  comp_type = TYPE_MAIN_VARIANT (comp_type);

  /* Const calls cannot call virtual methods through VMT and so type changes do
     not matter.  */
  if (!flag_devirtualize || !gimple_vuse (call)
      /* Be sure expected_type is polymorphic.  */
      || !comp_type
      || TREE_CODE (comp_type) != RECORD_TYPE
      || !TYPE_BINFO (TYPE_MAIN_VARIANT (comp_type))
      || !BINFO_VTABLE (TYPE_BINFO (TYPE_MAIN_VARIANT (comp_type))))
    return true;

  if (fbi->aa_walk_budget == 0)
    return false;

  ao_ref_init (&ao, arg);
  ao.base = base;
  ao.offset = offset;
  ao.size = POINTER_SIZE;
  ao.max_size = ao.size;

  tci.offset = offset;
  tci.object = get_base_address (arg);
  tci.type_maybe_changed = false;

  int walked
    = walk_aliased_vdefs (&ao, gimple_vuse (call), check_stmt_for_type_change,
			  &tci, NULL, NULL, fbi->aa_walk_budget);
  if (walked >= 0)
    fbi->aa_walk_budget -= walked;
  else
    fbi->aa_walk_budget = 0;

  if (walked >= 0 && !tci.type_maybe_changed)
    return false;

  return true;
}

/* Detect whether the dynamic type of ARG of COMP_TYPE may have changed.
   If it is, return true.  ARG is the object itself (not a pointer
   to it, unless dereferenced).  BASE is the base of the memory access as
   returned by get_ref_base_and_extent, as is the offset.  */

static bool
detect_type_change (ipa_func_body_info *fbi, tree arg, tree base,
		    tree comp_type, gcall *call,
		    HOST_WIDE_INT offset)
{
  if (!flag_devirtualize)
    return false;

  if (TREE_CODE	(base) == MEM_REF
      && !param_type_may_change_p (current_function_decl,
				   TREE_OPERAND (base, 0),
				   call))
    return false;
  return detect_type_change_from_memory_writes (fbi, arg, base, comp_type,
						call, offset);
}

/* Like detect_type_change but ARG is supposed to be a non-dereferenced pointer
   SSA name (its dereference will become the base and the offset is assumed to
   be zero).  */

static bool
detect_type_change_ssa (ipa_func_body_info *fbi, tree arg, tree comp_type,
			gcall *call)
{
  gcc_checking_assert (TREE_CODE (arg) == SSA_NAME);
  if (!flag_devirtualize
      || !POINTER_TYPE_P (TREE_TYPE (arg)))
    return false;

  if (!param_type_may_change_p (current_function_decl, arg, call))
    return false;

  arg = build2 (MEM_REF, ptr_type_node, arg,
		build_int_cst (ptr_type_node, 0));

  return detect_type_change_from_memory_writes (fbi, arg, arg, comp_type,
						call, 0);
}

/* Callback of walk_aliased_vdefs.  Flags that it has been invoked to the
   boolean variable pointed to by DATA.  */

static bool
mark_modified (ao_ref *ao ATTRIBUTE_UNUSED, tree vdef ATTRIBUTE_UNUSED,
		     void *data)
{
  bool *b = (bool *) data;
  *b = true;
  return true;
}

/* Find the nearest valid aa status for parameter specified by INDEX that
   dominates BB.  */

static struct ipa_param_aa_status *
find_dominating_aa_status (struct ipa_func_body_info *fbi, basic_block bb,
			   int index)
{
  while (true)
    {
      bb = get_immediate_dominator (CDI_DOMINATORS, bb);
      if (!bb)
	return NULL;
      struct ipa_bb_info *bi = ipa_get_bb_info (fbi, bb);
      if (!bi->param_aa_statuses.is_empty ()
	  && bi->param_aa_statuses[index].valid)
	return &bi->param_aa_statuses[index];
    }
}

/* Get AA status structure for the given BB and parameter with INDEX.  Allocate
   structures and/or initialize the result with a dominating description as
   necessary.  */

static struct ipa_param_aa_status *
parm_bb_aa_status_for_bb (struct ipa_func_body_info *fbi, basic_block bb,
			  int index)
{
  gcc_checking_assert (fbi);
  struct ipa_bb_info *bi = ipa_get_bb_info (fbi, bb);
  if (bi->param_aa_statuses.is_empty ())
    bi->param_aa_statuses.safe_grow_cleared (fbi->param_count, true);
  struct ipa_param_aa_status *paa = &bi->param_aa_statuses[index];
  if (!paa->valid)
    {
      gcc_checking_assert (!paa->parm_modified
			   && !paa->ref_modified
			   && !paa->pt_modified);
      struct ipa_param_aa_status *dom_paa;
      dom_paa = find_dominating_aa_status (fbi, bb, index);
      if (dom_paa)
	*paa = *dom_paa;
      else
	paa->valid = true;
    }

  return paa;
}

/* Return true if a load from a formal parameter PARM_LOAD is known to retrieve
   a value known not to be modified in this function before reaching the
   statement STMT.  FBI holds information about the function we have so far
   gathered but do not survive the summary building stage.  */

static bool
parm_preserved_before_stmt_p (struct ipa_func_body_info *fbi, int index,
			      gimple *stmt, tree parm_load)
{
  struct ipa_param_aa_status *paa;
  bool modified = false;
  ao_ref refd;

  tree base = get_base_address (parm_load);
  gcc_assert (TREE_CODE (base) == PARM_DECL);
  if (TREE_READONLY (base))
    return true;

  gcc_checking_assert (fbi);
  paa = parm_bb_aa_status_for_bb (fbi, gimple_bb (stmt), index);
  if (paa->parm_modified || fbi->aa_walk_budget == 0)
    return false;

  gcc_checking_assert (gimple_vuse (stmt) != NULL_TREE);
  ao_ref_init (&refd, parm_load);
  int walked = walk_aliased_vdefs (&refd, gimple_vuse (stmt), mark_modified,
				   &modified, NULL, NULL,
				   fbi->aa_walk_budget);
  if (walked < 0)
    {
      modified = true;
      fbi->aa_walk_budget = 0;
    }
  else
    fbi->aa_walk_budget -= walked;
  if (paa && modified)
    paa->parm_modified = true;
  return !modified;
}

/* If STMT is an assignment that loads a value from an parameter declaration,
   return the index of the parameter in ipa_node_params which has not been
   modified.  Otherwise return -1.  */

static int
load_from_unmodified_param (struct ipa_func_body_info *fbi,
			    vec<ipa_param_descriptor, va_gc> *descriptors,
			    gimple *stmt)
{
  int index;
  tree op1;

  if (!gimple_assign_single_p (stmt))
    return -1;

  op1 = gimple_assign_rhs1 (stmt);
  if (TREE_CODE (op1) != PARM_DECL)
    return -1;

  index = ipa_get_param_decl_index_1 (descriptors, op1);
  if (index < 0
      || !parm_preserved_before_stmt_p (fbi, index, stmt, op1))
    return -1;

  return index;
}

/* Return true if memory reference REF (which must be a load through parameter
   with INDEX) loads data that are known to be unmodified in this function
   before reaching statement STMT.  */

static bool
parm_ref_data_preserved_p (struct ipa_func_body_info *fbi,
			   int index, gimple *stmt, tree ref)
{
  struct ipa_param_aa_status *paa;
  bool modified = false;
  ao_ref refd;

  gcc_checking_assert (fbi);
  paa = parm_bb_aa_status_for_bb (fbi, gimple_bb (stmt), index);
  if (paa->ref_modified || fbi->aa_walk_budget == 0)
    return false;

  gcc_checking_assert (gimple_vuse (stmt));
  ao_ref_init (&refd, ref);
  int walked = walk_aliased_vdefs (&refd, gimple_vuse (stmt), mark_modified,
				   &modified, NULL, NULL,
				   fbi->aa_walk_budget);
  if (walked < 0)
    {
      modified = true;
      fbi->aa_walk_budget = 0;
    }
  else
    fbi->aa_walk_budget -= walked;
  if (modified)
    paa->ref_modified = true;
  return !modified;
}

/* Return true if the data pointed to by PARM (which is a parameter with INDEX)
   is known to be unmodified in this function before reaching call statement
   CALL into which it is passed.  FBI describes the function body.  */

static bool
parm_ref_data_pass_through_p (struct ipa_func_body_info *fbi, int index,
			      gimple *call, tree parm)
{
  bool modified = false;
  ao_ref refd;

  /* It's unnecessary to calculate anything about memory contents for a const
     function because it is not going to use it.  But do not cache the result
     either.  Also, no such calculations for non-pointers.  */
  if (!gimple_vuse (call)
      || !POINTER_TYPE_P (TREE_TYPE (parm)))
    return false;

  struct ipa_param_aa_status *paa = parm_bb_aa_status_for_bb (fbi,
							      gimple_bb (call),
							      index);
  if (paa->pt_modified || fbi->aa_walk_budget == 0)
    return false;

  ao_ref_init_from_ptr_and_size (&refd, parm, NULL_TREE);
  int walked = walk_aliased_vdefs (&refd, gimple_vuse (call), mark_modified,
				   &modified, NULL, NULL,
				   fbi->aa_walk_budget);
  if (walked < 0)
    {
      fbi->aa_walk_budget = 0;
      modified = true;
    }
  else
    fbi->aa_walk_budget -= walked;
  if (modified)
    paa->pt_modified = true;
  return !modified;
}

/* Return true if a pointer conversion from SRC_TYPE to DST_TYPE preserves
   mode, precision, and pointed-to address space.  */

static inline bool
ipa_safe_ptr_conversion_p (tree dst_type, tree src_type)
{
  return (POINTER_TYPE_P (dst_type)
	  && POINTER_TYPE_P (src_type)
	  && TYPE_MODE (dst_type) == TYPE_MODE (src_type)
	  && TYPE_PRECISION (dst_type) == TYPE_PRECISION (src_type)
	  && (TYPE_ADDR_SPACE (TREE_TYPE (dst_type))
	      == TYPE_ADDR_SPACE (TREE_TYPE (src_type))));
}

/* Strip SSA copies, pointer conversions, and unmodified-argument-returning
   calls from OP.  */

tree
ipa_strip_ptr_copies (tree op)
{
  tree cur = op;
  for (unsigned steps = 0;
       steps < 16 && cur && TREE_CODE (cur) == SSA_NAME
       && !SSA_NAME_IS_DEFAULT_DEF (cur);
       steps++)
    {
      gimple *def = SSA_NAME_DEF_STMT (cur);
      if (gassign *a = dyn_cast <gassign *> (def))
	{
	  enum tree_code rcode = gimple_assign_rhs_code (a);
	  tree rhs1 = gimple_assign_rhs1 (a);
	  if (TREE_CODE (rhs1) == SSA_NAME
	      && (rcode == SSA_NAME
		  || (CONVERT_EXPR_CODE_P (rcode)
		      && ipa_safe_ptr_conversion_p (TREE_TYPE (cur),
						    TREE_TYPE (rhs1)))))
	    cur = rhs1;
	  else
	    break;
	}
      else if (gcall *c = dyn_cast <gcall *> (def))
	{
	  unsigned int arg_no;
	  bool adjusted = false;
	  if (gimple_call_return_arg_index (c, &arg_no, nullptr, &adjusted)
	      && !adjusted)
	    {
	      tree arg = gimple_call_arg (c, arg_no);
	      if (TREE_CODE (arg) == SSA_NAME
		  && (!POINTER_TYPE_P (TREE_TYPE (cur))
		      || ipa_safe_ptr_conversion_p (TREE_TYPE (cur),
						    TREE_TYPE (arg))))
		{
		  cur = arg;
		  continue;
		}
	    }
	  break;
	}
      else
	break;
    }
  return cur;
}

/* Walk backwards from pointer SSA_NAME START_PTR through POINTER_PLUS_EXPR,
   SSA copies, pointer-to-pointer conversions, ADDR_EXPR (MEM_REF) address
   arithmetic, calls returning an argument via fnspec or known string/memory
   builtins, and PHIs, invoking LEAF_CB on each non-interior leaf reached.
   If ALLOW_NULL is true, null pointer operands are skipped (the caller is
   responsible for ensuring at least one valid origin is found when
   required).  If ALLOW_NULL is false, integer zero leaves are only forwarded
   when no offset adjustment (POINTER_PLUS_EXPR, nonzero MEM_REF offset, or
   offset-adjusting builtin call) has been crossed on the path.  If SAW_PHI_P
   is non-NULL, *SAW_PHI_P is set to true whenever a PHI node is traversed.
   If SAW_CALL_P is non-NULL, *SAW_CALL_P is set to true whenever such a call
   is traversed.  Return true if every reachable leaf is accepted by LEAF_CB
   within param_ipa_jump_function_lookups steps.  */

bool
ipa_walk_ptr_adjustments (tree start_ptr, bool allow_null,
			  ipa_ptr_leaf_fn leaf_cb, void *data,
			  bool *saw_phi_p, bool *saw_call_p)
{
  if (!start_ptr || TREE_CODE (start_ptr) != SSA_NAME)
    return false;

  struct work_item
  {
    tree ptr;
    bool adjusted;
  };
  auto_vec<work_item, 8> worklist;
  auto_vec<tree, 4> more_ptrs;
  hash_set<int_hash<unsigned, 0>> visited[2];
  visited[0].add (SSA_NAME_VERSION (start_ptr));
  worklist.quick_push ({ start_ptr, false });
  int steps = 0;

  auto push_more = [&] (gimple *stmt, tree expr, bool adj)
    {
      more_ptrs.truncate (0);
      if (!leaf_cb (stmt, expr, more_ptrs, data))
	return false;
      for (tree p : more_ptrs)
	if (TREE_CODE (p) == SSA_NAME
	    && !visited[adj ? 1 : 0].add (SSA_NAME_VERSION (p)))
	  worklist.safe_push ({ p, adj });
      return true;
    };

  while (!worklist.is_empty ())
    {
      work_item cur = worklist.pop ();
      tree ptr = cur.ptr;
      bool adjusted = cur.adjusted;
      if (SSA_NAME_IS_DEFAULT_DEF (ptr))
	{
	  if (!push_more (NULL, ptr, adjusted))
	    return false;
	  continue;
	}

      if (++steps > param_ipa_jump_function_lookups)
	return false;

      gimple *def = SSA_NAME_DEF_STMT (ptr);
      tree push_expr = NULL_TREE;
      gimple *leaf_stmt = NULL;
      bool next_adj = adjusted;

      if (gphi *phi = dyn_cast <gphi *> (def))
	{
	  if (saw_phi_p)
	    *saw_phi_p = true;
	  unsigned int n = gimple_phi_num_args (phi);
	  for (unsigned int i = 0; i < n; i++)
	    {
	      tree arg = gimple_phi_arg_def (phi, i);
	      if (allow_null && integer_zerop (arg))
		continue;
	      if (!allow_null && adjusted && integer_zerop (arg))
		return false;
	      if (TREE_CODE (arg) == SSA_NAME)
		{
		  if (!visited[adjusted ? 1 : 0].add (SSA_NAME_VERSION (arg)))
		    worklist.safe_push ({ arg, adjusted });
		}
	      else if (!push_more (phi, arg, adjusted))
		return false;
	    }
	  continue;
	}
      else if (is_gimple_assign (def))
	{
	  enum tree_code rhs_code = gimple_assign_rhs_code (def);
	  tree rhs1 = gimple_assign_rhs1 (def);
	  if (rhs_code == POINTER_PLUS_EXPR)
	    {
	      next_adj = true;
	      if (allow_null && integer_zerop (rhs1))
		continue;
	      if (!allow_null && integer_zerop (rhs1))
		return false;
	      push_expr = rhs1;
	      leaf_stmt = def;
	    }
	  else if (rhs_code == SSA_NAME
		   || (CONVERT_EXPR_CODE_P (rhs_code)
		       && ipa_safe_ptr_conversion_p (TREE_TYPE (ptr),
						     TREE_TYPE (rhs1))))
	    {
	      if (allow_null && integer_zerop (rhs1))
		continue;
	      if (!allow_null && adjusted && integer_zerop (rhs1))
		return false;
	      push_expr = rhs1;
	      leaf_stmt = def;
	    }
	  else if (rhs_code == ADDR_EXPR)
	    {
	      tree op = TREE_OPERAND (rhs1, 0);
	      tree inner = get_base_address (op);
	      if (inner && TREE_CODE (inner) == MEM_REF)
		{
		  tree next = TREE_OPERAND (inner, 0);
		  bool mem_adj = (adjusted || op != inner
				  || !integer_zerop (TREE_OPERAND (inner, 1)));
		  if (allow_null && integer_zerop (next))
		    continue;
		  if (!allow_null && mem_adj && integer_zerop (next))
		    return false;
		  if (TREE_CODE (next) == SSA_NAME)
		    {
		      if (!visited[mem_adj ? 1 : 0].add
			     (SSA_NAME_VERSION (next)))
			worklist.safe_push ({ next, mem_adj });
		      continue;
		    }
		}
	      push_expr = rhs1;
	      leaf_stmt = def;
	    }
	  else
	    {
	      push_expr = ptr;
	      leaf_stmt = def;
	    }
	}
      else if (gcall *call = dyn_cast <gcall *> (def))
	{
	  unsigned int arg_no = 0;
	  bool maybe_null = false;
	  bool call_adjusted = false;
	  if (gimple_call_return_arg_index (call, &arg_no, &maybe_null,
					    &call_adjusted))
	    {
	      tree arg = gimple_call_arg (call, arg_no);
	      if (ipa_safe_ptr_conversion_p (TREE_TYPE (ptr), TREE_TYPE (arg)))
		{
		  if (saw_call_p)
		    *saw_call_p = true;
		  if (maybe_null && !allow_null)
		    {
		      /* Adding an offset to a NULL return yields non-NULL.  */
		      if (adjusted)
			return false;
		      if (!push_more (call, build_zero_cst (TREE_TYPE (ptr)),
				      false))
			return false;
		    }
		  next_adj = adjusted || call_adjusted;
		  if (allow_null && integer_zerop (arg))
		    continue;
		  if (!allow_null && next_adj && integer_zerop (arg))
		    return false;
		  push_expr = arg;
		  leaf_stmt = call;
		}
	      else
		{
		  push_expr = ptr;
		  leaf_stmt = def;
		}
	    }
	  else
	    {
	      push_expr = ptr;
	      leaf_stmt = def;
	    }
	}
      else
	{
	  push_expr = ptr;
	  leaf_stmt = def;
	}

      if (push_expr)
	{
	  if (TREE_CODE (push_expr) == SSA_NAME && push_expr != ptr)
	    {
	      if (!visited[next_adj ? 1 : 0].add (SSA_NAME_VERSION (push_expr)))
		worklist.safe_push ({ push_expr, next_adj });
	    }
	  else if (!push_more (leaf_stmt, push_expr, next_adj))
	    return false;
	}
    }

  return true;
}

namespace {

struct ipa_unknown_off_parm_data
{
  struct ipa_func_body_info *fbi;
  vec<ipa_param_descriptor, va_gc> *descriptors;
  int found_index;
  tree parm_ptr;
  bool is_agg;
  HOST_WIDE_INT agg_offset;
  bool by_ref;
  bool *guaranteed_unmodified_p;
  bool agg_guaranteed_unmodified;
  bool allow_invariant_cst;
  bool allow_null;
  bool crossed_mem_adjust;
  tree found_cst;
  auto_vec<tree, 4> visited_vars;

  void init (struct ipa_func_body_info *fbi_,
	     vec<ipa_param_descriptor, va_gc> *descriptors_,
	     bool *guaranteed_unmodified_p_,
	     bool allow_invariant_cst_,
	     bool allow_null_)
  {
    fbi = fbi_;
    descriptors = descriptors_;
    found_index = -1;
    parm_ptr = NULL_TREE;
    is_agg = false;
    agg_offset = -1;
    by_ref = false;
    guaranteed_unmodified_p = guaranteed_unmodified_p_;
    agg_guaranteed_unmodified = true;
    allow_invariant_cst = allow_invariant_cst_;
    allow_null = allow_null_;
    crossed_mem_adjust = false;
    found_cst = NULL_TREE;
    visited_vars.truncate (0);
  }
};

bool ipa_unknown_off_parm_leaf (gimple *, tree, vec<tree> &, void *);

/* Record invariant constant base address EXPR in D, ensuring all reached
   paths agree on a single invariant base.  */

bool
record_invariant_cst_origin (ipa_unknown_off_parm_data *d, tree expr)
{
  if (!d->allow_invariant_cst
      || TREE_CODE (expr) != ADDR_EXPR
      || !is_gimple_ip_invariant (expr))
    return false;

  poly_int64 off;
  tree base = get_addr_base_and_unit_offset (TREE_OPERAND (expr, 0), &off);
  if (!base || (!CONSTANT_CLASS_P (base) && !DECL_P (base)))
    return false;

  tree cst = build_fold_addr_expr (base);
  if (!is_gimple_ip_invariant (cst))
    return false;
  if (d->found_index != -1)
    return false;
  if (d->found_cst && !values_equal_for_ipcp_p (d->found_cst, cst))
    return false;
  d->found_cst = cst;
  return true;
}

/* Record parameter origin INDEX (optionally aggregate slot) in D, ensuring
   all reached paths agree on the same origin.  */

bool
record_parm_origin (ipa_unknown_off_parm_data *d, int index, bool is_agg,
		    HOST_WIDE_INT agg_off, bool by_ref, bool agg_unmod,
		    tree ptr)
{
  if (d->found_cst || index < 0)
    return false;

  if (d->found_index != -1
      && (d->found_index != index
	  || d->is_agg != is_agg
	  || (is_agg
	      && (d->agg_offset != agg_off || d->by_ref != by_ref))))
    return false;

  if (d->found_index == -1)
    d->parm_ptr = ptr;
  else if (!ptr)
    d->parm_ptr = NULL_TREE;

  d->found_index = index;
  d->is_agg = is_agg;
  if (is_agg)
    {
      d->agg_offset = agg_off;
      d->by_ref = by_ref;
      if (d->guaranteed_unmodified_p)
	d->agg_guaranteed_unmodified &= agg_unmod;
    }
  return true;
}

/* Callback for walk_tree / walk_gimple_op to check whether tree V appears
   anywhere inside a GIMPLE expression or statement.  */

tree
find_var_wi_cb (tree *tp, int *walk_subtrees, void *data)
{
  struct walk_stmt_info *wi = (struct walk_stmt_info *) data;
  if (*tp == (tree) wi->info)
    return *tp;
  if (TYPE_P (*tp))
    *walk_subtrees = 0;
  return NULL_TREE;
}

/* Return true if EXPR mentions variable V anywhere inside it.  */

bool
expr_mentions_var_p (tree expr, tree v)
{
  if (!expr)
    return false;
  struct walk_stmt_info wi;
  memset (&wi, 0, sizeof (wi));
  wi.info = v;
  return walk_tree (&expr, find_var_wi_cb, &wi, NULL) != NULL_TREE;
}

/* Return true if statement S mentions variable V anywhere in its operands.  */

bool
stmt_mentions_var_p (gimple *s, tree v)
{
  struct walk_stmt_info wi;
  memset (&wi, 0, sizeof (wi));
  wi.info = v;
  return walk_gimple_op (s, find_var_wi_cb, &wi) != NULL_TREE;
}

/* Scan the current function for all references to addressable scalar pointer
   local variable or parameter V.  Accept only plain SSA loads, direct stores
   (null if d->allow_null, SSA_NAMEs into SSA_STORES, or invariant ADDR_EXPRs
   into CST_STORES), clobbers of V, and calls taking &V whose EAF flags show
   that V does not escape and is at most adjusted (or nullified when
   d->allow_null holds).  Return false if any unsafe access or escape is
   found.  */

bool
collect_local_ptr_var_stores (ipa_unknown_off_parm_data *d, tree v,
			      auto_vec<tree, 8> &ssa_stores,
			      auto_vec<tree, 4> &cst_stores)
{
  if (!v || (!VAR_P (v) && TREE_CODE (v) != PARM_DECL))
    return false;
  if (!d->fbi || !d->fbi->node)
    return false;

  tree fn_decl = d->fbi->node->decl;
  function *fn = DECL_STRUCT_FUNCTION (fn_decl);
  if (!fn || !fn->cfg)
    return false;

  if (!auto_var_in_fn_p (v, fn_decl)
      || DECL_NONLOCAL (v)
      || DECL_HAS_VALUE_EXPR_P (v)
      || (TREE_CODE (v) == PARM_DECL && DECL_BY_REFERENCE (v))
      || (VAR_P (v) && is_global_var (v))
      || !POINTER_TYPE_P (TREE_TYPE (v))
      || TREE_THIS_VOLATILE (v))
    return false;

  basic_block bb;
  FOR_EACH_BB_FN (bb, fn)
    {
      for (gphi_iterator gpi = gsi_start_phis (bb); !gsi_end_p (gpi);
	   gsi_next (&gpi))
	{
	  gphi *phi = gpi.phi ();
	  if (virtual_operand_p (gimple_phi_result (phi)))
	    continue;
	  for (unsigned i = 0; i < gimple_phi_num_args (phi); i++)
	    if (expr_mentions_var_p (gimple_phi_arg_def (phi, i), v))
	      return false;
	}

      for (gimple_stmt_iterator gsi = gsi_start_nondebug_bb (bb);
	   !gsi_end_p (gsi); gsi_next (&gsi))
	{
	  gimple *s = gsi_stmt (gsi);
	  if (!stmt_mentions_var_p (s, v))
	    continue;

	  if (gimple_clobber_p (s))
	    {
	      if (gimple_assign_lhs (s) == v
		  && !expr_mentions_var_p (gimple_assign_rhs1 (s), v))
		continue;
	      return false;
	    }

	  if (is_gimple_assign (s))
	    {
	      if (gimple_has_volatile_ops (s) || !gimple_assign_single_p (s))
		return false;
	      tree lhs = gimple_assign_lhs (s);
	      tree rhs = gimple_assign_rhs1 (s);
	      if (TREE_CODE (lhs) == SSA_NAME && rhs == v)
		continue;
	      if (lhs == v && !expr_mentions_var_p (rhs, v))
		{
		  if (integer_zerop (rhs))
		    {
		      if (!d->allow_null)
			return false;
		      continue;
		    }
		  if (TREE_CODE (rhs) == SSA_NAME)
		    {
		      ssa_stores.safe_push (rhs);
		      continue;
		    }
		  if (TREE_CODE (rhs) == ADDR_EXPR
		      && is_gimple_ip_invariant (rhs))
		    {
		      cst_stores.safe_push (rhs);
		      continue;
		    }
		}
	      return false;
	    }

	  if (gcall *call = dyn_cast <gcall *> (s))
	    {
	      if (expr_mentions_var_p (gimple_call_fn (call), v)
		  || expr_mentions_var_p (gimple_call_chain (call), v)
		  || expr_mentions_var_p (gimple_call_lhs (call), v))
		return false;

	      for (unsigned i = 0; i < gimple_call_num_args (call); i++)
		{
		  tree arg = gimple_call_arg (call, i);
		  if (!expr_mentions_var_p (arg, v))
		    continue;
		  if (TREE_CODE (arg) != ADDR_EXPR
		      || TREE_OPERAND (arg, 0) != v)
		    return false;

		  int flags = gimple_call_arg_flags (call, i);
		  int call_flags = gimple_call_flags (call);
		  if (call_flags & (ECF_CONST | ECF_NOVOPS))
		    flags |= implicit_const_eaf_flags;
		  if (call_flags & ECF_PURE)
		    flags |= implicit_pure_eaf_flags;

		  if (!(flags & EAF_UNUSED)
		      && (!((flags & EAF_NO_DIRECT_ESCAPE)
			    && (!gimple_call_lhs (call)
				|| (flags & EAF_NOT_RETURNED_DIRECTLY)))
			  || !((flags & EAF_NO_DIRECT_CLOBBER)
			       || ((flags & EAF_POINTER_ADJUST)
				   && d->allow_null))))
		    return false;
		}
	      continue;
	    }

	  return false;
	}
    }

  return true;
}

/* Analyze addressable pointer variable V using collect_local_ptr_var_stores
   and recursively walk every value stored into V via
   ipa_walk_ptr_adjustments.  */

bool
process_local_ptr_var (ipa_unknown_off_parm_data *d, tree v)
{
  if (d->visited_vars.contains (v))
    return true;
  if (d->visited_vars.length () >= 8)
    return false;

  auto_vec<tree, 8> ssa_stores;
  auto_vec<tree, 4> cst_stores;
  if (!collect_local_ptr_var_stores (d, v, ssa_stores, cst_stores))
    return false;

  if (VAR_P (v) && ssa_stores.is_empty () && cst_stores.is_empty ())
    return false;

  d->crossed_mem_adjust = true;
  d->visited_vars.safe_push (v);

  if (TREE_CODE (v) == PARM_DECL)
    {
      int p_idx = ipa_get_param_decl_index_1 (d->descriptors, v);
      if (!record_parm_origin (d, p_idx, false, -1, false, true, NULL_TREE))
	{
	  d->visited_vars.pop ();
	  return false;
	}
    }

  for (tree cst : cst_stores)
    if (!record_invariant_cst_origin (d, cst))
      {
	d->visited_vars.pop ();
	return false;
      }

  for (tree ssa : ssa_stores)
    {
      bool inner_saw_phi = false;
      if (!ipa_walk_ptr_adjustments (ssa, d->allow_null,
				     ipa_unknown_off_parm_leaf, d,
				     &inner_saw_phi))
	{
	  d->visited_vars.pop ();
	  return false;
	}
    }

  d->visited_vars.pop ();
  return true;
}

/* Leaf callback for ipa_walk_ptr_adjustments.  Accepts default definitions of
   PARM_DECLs, unmodified parameter or parameter-aggregate slot loads,
   non-escaping local pointer variables modified only by assignments or
   EAF_POINTER_ADJUST calls, and optionally interprocedural invariant base
   addresses when all reached paths agree.  */

bool
ipa_unknown_off_parm_leaf (gimple *stmt, tree expr, vec<tree> &, void *data)
{
  ipa_unknown_off_parm_data *d = (ipa_unknown_off_parm_data *) data;
  int index = -1;
  bool is_agg = false;
  HOST_WIDE_INT agg_off = -1;
  bool by_ref = false;
  bool agg_unmod = true;
  tree ptr = NULL_TREE;

  if (!stmt && TREE_CODE (expr) == SSA_NAME && SSA_NAME_IS_DEFAULT_DEF (expr))
    {
      tree parm = SSA_NAME_VAR (expr);
      if (!parm || TREE_CODE (parm) != PARM_DECL)
	return false;
      index = ipa_get_param_decl_index_1 (d->descriptors, parm);
      ptr = expr;
    }
  else if (TREE_CODE (expr) == ADDR_EXPR)
    return record_invariant_cst_origin (d, expr);
  else if (stmt && is_gimple_assign (stmt) && TREE_CODE (expr) == SSA_NAME)
    {
      index = load_from_unmodified_param (d->fbi, d->descriptors, stmt);
      if (index < 0 && d->fbi && gimple_assign_load_p (stmt))
	{
	  tree rhs = gimple_assign_rhs1 (stmt);
	  if (VAR_P (rhs) || TREE_CODE (rhs) == PARM_DECL)
	    return process_local_ptr_var (d, rhs);
	  for (tree t = rhs; handled_component_p (t); t = TREE_OPERAND (t, 0))
	    if (TREE_CODE (t) == VIEW_CONVERT_EXPR)
	      return false;
	  if (ipa_load_from_parm_agg (d->fbi, d->descriptors, stmt, rhs,
				      &index, &agg_off, NULL, &by_ref,
				      d->guaranteed_unmodified_p
				      ? &agg_unmod : NULL))
	    is_agg = true;
	  else
	    return false;
	}
      ptr = expr;
    }
  else
    return false;

  return record_parm_origin (d, index, is_agg, agg_off, by_ref, agg_unmod,
			     ptr);
}

} // anonymous namespace

/* Walk pointer START_PTR through adjustments, copies, conversions and PHIs
   to determine if all paths originate from a single parameter (or unmodified
   parameter aggregate slot) or a single interprocedural invariant base
   address.  Fill OUT and return true if such an origin is found.  */

static bool
analyze_unknown_offset_ptr_origin (struct ipa_func_body_info *fbi,
				   class ipa_node_params *info,
				   tree start_ptr,
				   ipa_unknown_off_parm_data *out)
{
  if (!start_ptr
      || !POINTER_TYPE_P (TREE_TYPE (start_ptr))
      || TREE_CODE (start_ptr) != SSA_NAME)
    return false;

  tree pointee_type = TREE_TYPE (TREE_TYPE (start_ptr));
  bool null_invalid_p
    = ((fbi && fbi->node
	? opt_for_fn (fbi->node->decl, flag_delete_null_pointer_checks)
	: flag_delete_null_pointer_checks)
       && !targetm.addr_space.zero_address_valid
	     (TYPE_ADDR_SPACE (pointee_type)));

  out->init (fbi, info->descriptors, NULL, true, null_invalid_p);
  bool saw_phi = false;
  if (!ipa_walk_ptr_adjustments (start_ptr, null_invalid_p,
				 ipa_unknown_off_parm_leaf, out, &saw_phi))
    return false;

  return out->found_index >= 0 || out->found_cst != NULL_TREE;
}

/* Analyze addressable scalar pointer variable VAR using
   process_local_ptr_var to determine if all paths through it originate from a
   single parameter (or unmodified parameter aggregate slot) or a single
   interprocedural invariant base address.  */

static bool
analyze_local_ptr_var_origin (struct ipa_func_body_info *fbi,
			      class ipa_node_params *info,
			      tree var,
			      ipa_unknown_off_parm_data *out)
{
  if (!var
      || (!VAR_P (var) && TREE_CODE (var) != PARM_DECL)
      || !POINTER_TYPE_P (TREE_TYPE (var)))
    return false;

  tree pointee_type = TREE_TYPE (TREE_TYPE (var));
  bool null_invalid_p
    = ((fbi && fbi->node
	? opt_for_fn (fbi->node->decl, flag_delete_null_pointer_checks)
	: flag_delete_null_pointer_checks)
       && !targetm.addr_space.zero_address_valid
	     (TYPE_ADDR_SPACE (pointee_type)));

  out->init (fbi, info->descriptors, NULL, true, null_invalid_p);
  if (!process_local_ptr_var (out, var))
    return false;

  return out->found_index >= 0 || out->found_cst != NULL_TREE;
}

/* Trace pointer SSA_NAME START_PTR at STMT backwards through pointer
   adjustments, copies, conversions, pointer-returning calls, and PHIs to
   verify that every reachable path originates from a single parameter (or
   unmodified parameter-aggregate slot).  If so, store the parameter index in
   *INDEX_P, the byte/bit slot offset (or -1 for the parameter itself) in
   *OFFSET_P, *BY_REF_P, and optionally whether the pointed-to memory is
   unmodified in *GUARANTEED_UNMODIFIED.  If ACCESS_REF is non-NULL and no PHI,
   call, or addressable-local adjustment was crossed, check preservation of
   only ACCESS_REF; otherwise check whole-object preservation via
   parm_ref_data_pass_through_p.  */

bool
ipa_ptr_origin_from_parm (struct ipa_func_body_info *fbi,
			  vec<ipa_param_descriptor, va_gc> *descriptors,
			  gimple *stmt, tree start_ptr, int *index_p,
			  HOST_WIDE_INT *offset_p, bool *by_ref_p,
			  bool *guaranteed_unmodified, tree access_ref)
{
  if (!start_ptr
      || TREE_CODE (start_ptr) != SSA_NAME
      || !POINTER_TYPE_P (TREE_TYPE (start_ptr)))
    return false;

  tree pointee_type = (access_ref ? TREE_TYPE (access_ref)
				  : TREE_TYPE (TREE_TYPE (start_ptr)));
  bool null_invalid_p
    = ((fbi && fbi->node
	? opt_for_fn (fbi->node->decl, flag_delete_null_pointer_checks)
	: flag_delete_null_pointer_checks)
       && !targetm.addr_space.zero_address_valid
	     (TYPE_ADDR_SPACE (pointee_type)));

  /* Integer zero operands cannot reach a valid dereference or whole-string
     scan when NULL_INVALID_P holds and can be skipped (FOUND_INDEX < 0 still
     ensures at least one parameter path exists).  */
  ipa_unknown_off_parm_data d;
  d.init (fbi, descriptors, guaranteed_unmodified, false, null_invalid_p);
  bool saw_phi = false;
  bool saw_call = false;
  if (!ipa_walk_ptr_adjustments (start_ptr, null_invalid_p,
				 ipa_unknown_off_parm_leaf, &d, &saw_phi,
				 &saw_call))
    return false;

  if (d.found_index < 0)
    return false;

  if (d.is_agg)
    {
      if (!d.agg_guaranteed_unmodified && !guaranteed_unmodified)
	return false;

      *index_p = d.found_index;
      *offset_p = d.agg_offset;
      *by_ref_p = d.by_ref;
      if (guaranteed_unmodified)
	*guaranteed_unmodified = d.agg_guaranteed_unmodified;
      return true;
    }

  /* When a PHI or pointer-returning call was crossed (for instance a pointer
     induction variable in a loop), or when no single element ACCESS_REF was
     provided (e.g. a string scan), check preservation of the whole pointed-to
     object via parm_ref_data_pass_through_p.  */
  bool data_preserved
    = (gimple_vuse (stmt)
       ? ((saw_phi || saw_call || d.crossed_mem_adjust || !access_ref)
	  ? (d.parm_ptr
	     && parm_ref_data_pass_through_p (fbi, d.found_index, stmt,
					      d.parm_ptr))
	  : parm_ref_data_preserved_p (fbi, d.found_index, stmt, access_ref))
       : false);
  if (!data_preserved && !guaranteed_unmodified)
    return false;

  *index_p = d.found_index;
  *offset_p = -1;
  *by_ref_p = true;
  if (guaranteed_unmodified)
    *guaranteed_unmodified = data_preserved;
  return true;
}

/* Fallback for ipa_load_from_parm_agg when OP is a 1-byte integral (char)
   load whose byte offset is unknown (for example due to a variable ARRAY_REF
   index or pointer arithmetic from a parameter).  Use get_base_address to
   strip component references down to a MEM_REF and trace back via
   ipa_ptr_origin_from_parm.  If all paths originate from the same parameter,
   record *OFFSET_P as -1 (or the slot offset for aggregate loads) and set
   *UNKNOWN_OFFSET_P to true.  */

static bool
ipa_load_from_parm_agg_unknown_offset (struct ipa_func_body_info *fbi,
				       vec<ipa_param_descriptor, va_gc>
					 *descriptors,
				       gimple *stmt, tree op, int *index_p,
				       HOST_WIDE_INT *offset_p,
				       poly_int64 *size_p, bool *by_ref_p,
				       bool *guaranteed_unmodified,
				       bool *unknown_offset_p)
{
  /* Currently we only work on STRING_CST when evaluating unknown-offset
     conditions, so we do not record other cases (such as by-value
     aggregates or general constructors).
     TODO: Support general constructors.  */
  tree type = TREE_TYPE (op);
  if (TREE_CODE (type) != INTEGER_TYPE
      || TYPE_PRECISION (type) != BITS_PER_UNIT)
    return false;

  tree base = get_base_address (op);
  if (!base || TREE_CODE (base) != MEM_REF)
    return false;

  if (!ipa_ptr_origin_from_parm (fbi, descriptors, stmt,
				 TREE_OPERAND (base, 0), index_p, offset_p,
				 by_ref_p, guaranteed_unmodified, op))
    return false;

  if (size_p)
    *size_p = BITS_PER_UNIT;
  *unknown_offset_p = true;
  return true;
}

/* Return true if we can prove that OP is a memory reference loading
   data from an aggregate passed as a parameter.

   The function works in two modes.  If GUARANTEED_UNMODIFIED is NULL, it return
   false if it cannot prove that the value has not been modified before the
   load in STMT.  If GUARANTEED_UNMODIFIED is not NULL, it will return true even
   if it cannot prove the value has not been modified, in that case it will
   store false to *GUARANTEED_UNMODIFIED, otherwise it will store true there.

   If UNKNOWN_OFFSET_P is non-NULL, also accept 1-byte integral (char) loads at
   unknown (variable) offsets through a parameter pointer; in that case store
   true to *UNKNOWN_OFFSET_P and -1 to *OFFSET_P.

   INFO and PARMS_AINFO describe parameters of the current function (but the
   latter can be NULL), STMT is the load statement.  If function returns true,
   *INDEX_P, *OFFSET_P and *BY_REF is filled with the parameter index, offset
   within the aggregate and whether it is a load from a value passed by
   reference respectively.

   Return false if the offset divided by BITS_PER_UNIT would not fit into an
   unsigned int.  */

bool
ipa_load_from_parm_agg (struct ipa_func_body_info *fbi,
			vec<ipa_param_descriptor, va_gc> *descriptors,
			gimple *stmt, tree op, int *index_p,
			HOST_WIDE_INT *offset_p, poly_int64 *size_p,
			bool *by_ref_p, bool *guaranteed_unmodified,
			bool *unknown_offset_p)
{
  int index;
  HOST_WIDE_INT size;
  bool reverse;

  if (unknown_offset_p)
    *unknown_offset_p = false;

  /* We can not propagate across volatile loads.  */
  if (TREE_THIS_VOLATILE (op))
    return false;

  tree base = get_ref_base_and_extent_hwi (op, offset_p, &size, &reverse);

  if (base && (*offset_p / BITS_PER_UNIT) <= UINT_MAX)
    {
      if (DECL_P (base))
	{
	  int index = ipa_get_param_decl_index_1 (descriptors, base);
	  if (index >= 0
	      && parm_preserved_before_stmt_p (fbi, index, stmt, op))
	    {
	      *index_p = index;
	      *by_ref_p = false;
	      if (size_p)
		*size_p = size;
	      if (guaranteed_unmodified)
		*guaranteed_unmodified = true;
	      return true;
	    }
	  return false;
	}

      if (TREE_CODE (base) == MEM_REF
	  && TREE_CODE (TREE_OPERAND (base, 0)) == SSA_NAME
	  && integer_zerop (TREE_OPERAND (base, 1)))
	{
	  tree base_ssa = ipa_strip_ptr_copies (TREE_OPERAND (base, 0));
	  if (SSA_NAME_IS_DEFAULT_DEF (base_ssa))
	    {
	      tree parm = SSA_NAME_VAR (base_ssa);
	      index = ipa_get_param_decl_index_1 (descriptors, parm);
	    }
	  else
	    {
	      /* This branch catches situations where a pointer parameter is
		 not a gimple register, for example:

		 void hip7(S*) (struct S * p)
		 {
		 void (*<T2e4>) (struct S *) D.1867;
		 struct S * p.1;

		 <bb 2>:
		 p.1_1 = p;
		 D.1867_2 = p.1_1->f;
		 D.1867_2 ();
		 gdp = &p;
	      */

	      gimple *def = SSA_NAME_DEF_STMT (base_ssa);
	      index = load_from_unmodified_param (fbi, descriptors, def);
	    }

	  if (index >= 0)
	    {
	      bool data_preserved = parm_ref_data_preserved_p (fbi, index, stmt,
							       op);
	      if (!data_preserved && !guaranteed_unmodified)
		return false;

	      *index_p = index;
	      *by_ref_p = true;
	      if (size_p)
		*size_p = size;
	      if (guaranteed_unmodified)
		*guaranteed_unmodified = data_preserved;
	      return true;
	    }
	}
    }

  if (!unknown_offset_p)
    return false;

  return ipa_load_from_parm_agg_unknown_offset (fbi, descriptors, stmt, op,
						index_p, offset_p, size_p,
						by_ref_p, guaranteed_unmodified,
						unknown_offset_p);
}

/* If STMT is an assignment that loads a value from a parameter declaration,
   or from an aggregate passed as the parameter either by value or reference,
   return the index of the parameter in ipa_node_params.  Otherwise return -1.

   FBI holds gathered information about the function.  INFO describes
   parameters of the function, STMT is the assignment statement.  If it is a
   memory load from an aggregate, *OFFSET_P is filled with offset within the
   aggregate, and *BY_REF_P specifies whether the aggregate is passed by
   reference.  */

static int
load_from_unmodified_param_or_agg (struct ipa_func_body_info *fbi,
				   class ipa_node_params *info,
				   gimple *stmt,
				   HOST_WIDE_INT *offset_p,
				   bool *by_ref_p)
{
  int index = load_from_unmodified_param (fbi, info->descriptors, stmt);
  poly_int64 size;

  /* Load value from a parameter declaration.  */
  if (index >= 0)
    {
      *offset_p = -1;
      return index;
    }

  if (!gimple_assign_load_p (stmt))
    return -1;

  tree rhs = gimple_assign_rhs1 (stmt);

  /* Skip memory reference containing VIEW_CONVERT_EXPR.  */
  for (tree t = rhs; handled_component_p (t); t = TREE_OPERAND (t, 0))
    if (TREE_CODE (t) == VIEW_CONVERT_EXPR)
      return -1;

  /* Skip memory reference containing bit-field.  */
  if (TREE_CODE (rhs) == BIT_FIELD_REF
      || contains_bitfld_component_ref_p (rhs))
    return -1;

  if (!ipa_load_from_parm_agg (fbi, info->descriptors, stmt, rhs, &index,
			       offset_p, &size, by_ref_p))
    return -1;

  gcc_assert (!maybe_ne (tree_to_poly_int64 (TYPE_SIZE (TREE_TYPE (rhs))),
			 size));
  if (!*by_ref_p)
    {
      tree param_type = ipa_get_type (info, index);

      if (!param_type || !AGGREGATE_TYPE_P (param_type))
	return -1;
    }
  else if (TREE_THIS_VOLATILE (rhs))
    return -1;

  return index;
}

/* Walk pointer adjustemnts from OP (such as POINTER_PLUS and ADDR_EXPR)
   to find original pointer.  Initialize RET to the pointer which results from
   the walk.
   If offset is known return true and initialize OFFSET_RET.  */

bool
unadjusted_ptr_and_unit_offset (tree op, tree *ret, poly_int64 *offset_ret)
{
  poly_int64 offset = 0;
  bool offset_known = true;
  int i;

  for (i = 0; i < param_ipa_jump_function_lookups; i++)
    {
      if (TREE_CODE (op) == ADDR_EXPR)
	{
	  poly_int64 extra_offset;
	  tree base = get_addr_base_and_unit_offset (TREE_OPERAND (op, 0),
						     &extra_offset);
	  if (!base)
	    {
	      base = get_base_address (TREE_OPERAND (op, 0));
	      if (TREE_CODE (base) != MEM_REF)
		break;
	      offset_known = false;
	    }
	  else
	    {
	      if (TREE_CODE (base) != MEM_REF)
		break;
	      offset += extra_offset;
	    }
	  op = TREE_OPERAND (base, 0);
	  if (mem_ref_offset (base).to_shwi (&extra_offset))
	    offset += extra_offset;
	  else
	    offset_known = false;
	}
      else if (TREE_CODE (op) == SSA_NAME
	       && !SSA_NAME_IS_DEFAULT_DEF (op))
	{
	  auto *pstmt = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (op));

	  if (pstmt && gimple_assign_single_p (pstmt))
	    op = gimple_assign_rhs1 (pstmt);
	  else if (pstmt
		   && gimple_assign_rhs_code (pstmt) == POINTER_PLUS_EXPR)
	    {
	      poly_int64 extra_offset = 0;
	      if (ptrdiff_tree_p (gimple_assign_rhs2 (pstmt),
		  &extra_offset))
		offset += extra_offset;
	      else
		offset_known = false;
	      op = gimple_assign_rhs1 (pstmt);
	    }
	  else
	    break;
	}
      else
	break;
    }
  *ret = op;
  *offset_ret = offset;
  return offset_known;
}

/* Given that an actual argument is an SSA_NAME (given in NAME) and is a result
   of an assignment statement STMT, try to determine whether we are actually
   handling any of the following cases and construct an appropriate jump
   function into JFUNC if so:

   1) The passed value is loaded from a formal parameter which is not a gimple
   register (most probably because it is addressable, the value has to be
   scalar) and we can guarantee the value has not changed.  This case can
   therefore be described by a simple pass-through jump function.  For example:

      foo (int a)
      {
        int a.0;

        a.0_2 = a;
        bar (a.0_2);

   2) The passed value can be described by a simple arithmetic pass-through
   jump function. E.g.

      foo (int a)
      {
        int D.2064;

        D.2064_4 = a.1(D) + 4;
        bar (D.2064_4);

   This case can also occur in combination of the previous one, e.g.:

      foo (int a, int z)
      {
        int a.0;
        int D.2064;

	a.0_3 = a;
	D.2064_4 = a.0_3 + 4;
	foo (D.2064_4);

   3) The passed value is an address of an object within another one (which
   also passed by reference).  Such situations are described by an ancestor
   jump function and describe situations such as:

     B::foo() (struct B * const this)
     {
       struct A * D.1845;

       D.1845_2 = &this_1(D)->D.1748;
       A::bar (D.1845_2);

   INFO is the structure describing individual parameters access different
   stages of IPA optimizations.  PARMS_AINFO contains the information that is
   only needed for intraprocedural analysis.  */

static void
compute_complex_assign_jump_func (struct ipa_func_body_info *fbi,
				  class ipa_node_params *info,
				  struct ipa_jump_func *jfunc,
				  gcall *call, gimple *stmt, tree name,
				  tree param_type)
{
  HOST_WIDE_INT offset, size;
  tree op1, tc_ssa, base, ssa;
  bool reverse;
  int index;

  op1 = gimple_assign_rhs1 (stmt);

  if (TREE_CODE (op1) == SSA_NAME)
    {
      if (SSA_NAME_IS_DEFAULT_DEF (op1))
	index = ipa_get_param_decl_index (info, SSA_NAME_VAR (op1));
      else
	index = load_from_unmodified_param (fbi, info->descriptors,
					    SSA_NAME_DEF_STMT (op1));
      tc_ssa = op1;
    }
  else
    {
      index = load_from_unmodified_param (fbi, info->descriptors, stmt);
      tc_ssa = gimple_assign_lhs (stmt);
    }

  if (index >= 0)
    {
      if (lto_variably_modified_type_p (TREE_TYPE (name)))
	return;

      switch (gimple_assign_rhs_class (stmt))
	{
	case GIMPLE_BINARY_RHS:
	  {
	    tree op2 = gimple_assign_rhs2 (stmt);
	    if (!is_gimple_ip_invariant (op2)
		|| ((TREE_CODE_CLASS (gimple_assign_rhs_code (stmt))
		     != tcc_comparison)
		    && !useless_type_conversion_p (TREE_TYPE (name),
						   TREE_TYPE (op1))))
	      return;

	    ipa_set_jf_arith_pass_through (jfunc, index, op2,
					   gimple_assign_rhs_code (stmt),
					   TREE_TYPE (name));
	    break;
	  }
	case GIMPLE_SINGLE_RHS:
	  {
	    bool agg_p = parm_ref_data_pass_through_p (fbi, index, call,
						       tc_ssa);
	    ipa_set_jf_simple_pass_through (jfunc, index, agg_p);
	    break;
	  }
	case GIMPLE_UNARY_RHS:
	  if (!CONVERT_EXPR_CODE_P (gimple_assign_rhs_code (stmt)))
	    ipa_set_jf_unary_pass_through (jfunc, index,
					   gimple_assign_rhs_code (stmt),
					   TREE_TYPE (name));
	default:;
	}
      return;
    }

  if (TREE_CODE (op1) != ADDR_EXPR)
    return;
  op1 = TREE_OPERAND (op1, 0);
  base = get_ref_base_and_extent_hwi (op1, &offset, &size, &reverse);
  offset_int mem_offset;
  if (!base
      || TREE_CODE (base) != MEM_REF
      || !mem_ref_offset (base).is_constant (&mem_offset))
    return;
  offset += mem_offset.to_short_addr () * BITS_PER_UNIT;
  ssa = ipa_strip_ptr_copies (TREE_OPERAND (base, 0));
  if (TREE_CODE (ssa) != SSA_NAME
      || !SSA_NAME_IS_DEFAULT_DEF (ssa)
      || offset < 0)
    return;

  /* Dynamic types are changed in constructors and destructors.  */
  index = ipa_get_param_decl_index (info, SSA_NAME_VAR (ssa));
  if (index >= 0 && param_type && POINTER_TYPE_P (param_type))
    ipa_set_ancestor_jf (jfunc, offset,  index,
			 parm_ref_data_pass_through_p (fbi, index, call, ssa),
			 false);
}

/* Extract the base, offset and MEM_REF expression from a statement ASSIGN if
   it looks like:

   iftmp.1_3 = &obj_2(D)->D.1762;

   The base of the MEM_REF must be a default definition SSA NAME of a
   parameter.  Return NULL_TREE if it looks otherwise.  If case of success, the
   whole MEM_REF expression is returned and the offset calculated from any
   handled components and the MEM_REF itself is stored into *OFFSET.  The whole
   RHS stripped off the ADDR_EXPR is stored into *OBJ_P.  */

static tree
get_ancestor_addr_info (gimple *assign, tree *obj_p, HOST_WIDE_INT *offset)
{
  HOST_WIDE_INT size;
  tree expr, parm, obj;
  bool reverse;

  if (!gimple_assign_single_p (assign))
    return NULL_TREE;
  expr = gimple_assign_rhs1 (assign);

  if (TREE_CODE (expr) != ADDR_EXPR)
    return NULL_TREE;
  expr = TREE_OPERAND (expr, 0);
  obj = expr;
  expr = get_ref_base_and_extent_hwi (expr, offset, &size, &reverse);

  offset_int mem_offset;
  if (!expr
      || TREE_CODE (expr) != MEM_REF
      || !mem_ref_offset (expr).is_constant (&mem_offset))
    return NULL_TREE;
  parm = TREE_OPERAND (expr, 0);
  if (TREE_CODE (parm) != SSA_NAME
      || !SSA_NAME_IS_DEFAULT_DEF (parm)
      || TREE_CODE (SSA_NAME_VAR (parm)) != PARM_DECL)
    return NULL_TREE;

  *offset += mem_offset.to_short_addr () * BITS_PER_UNIT;
  *obj_p = obj;
  return expr;
}


/* Given that an actual argument is an SSA_NAME that is a result of a phi
   statement PHI, try to find out whether NAME is in fact a
   multiple-inheritance typecast from a descendant into an ancestor of a formal
   parameter and thus can be described by an ancestor jump function and if so,
   write the appropriate function into JFUNC.

   Essentially we want to match the following pattern:

     if (obj_2(D) != 0B)
       goto <bb 3>;
     else
       goto <bb 4>;

   <bb 3>:
     iftmp.1_3 = &obj_2(D)->D.1762;

   <bb 4>:
     # iftmp.1_1 = PHI <iftmp.1_3(3), 0B(2)>
     D.1879_6 = middleman_1 (iftmp.1_1, i_5(D));
     return D.1879_6;  */

static void
compute_complex_ancestor_jump_func (struct ipa_func_body_info *fbi,
				    class ipa_node_params *info,
				    struct ipa_jump_func *jfunc,
				    gcall *call, gphi *phi)
{
  HOST_WIDE_INT offset;
  gimple *assign;
  basic_block phi_bb, assign_bb, cond_bb;
  tree tmp, parm, expr, obj;
  int index, i;

  if (gimple_phi_num_args (phi) != 2)
    return;

  if (integer_zerop (PHI_ARG_DEF (phi, 1)))
    tmp = PHI_ARG_DEF (phi, 0);
  else if (integer_zerop (PHI_ARG_DEF (phi, 0)))
    tmp = PHI_ARG_DEF (phi, 1);
  else
    return;
  if (TREE_CODE (tmp) != SSA_NAME
      || SSA_NAME_IS_DEFAULT_DEF (tmp)
      || !POINTER_TYPE_P (TREE_TYPE (tmp))
      || TREE_CODE (TREE_TYPE (TREE_TYPE (tmp))) != RECORD_TYPE)
    return;

  assign = SSA_NAME_DEF_STMT (tmp);
  assign_bb = gimple_bb (assign);
  if (!single_pred_p (assign_bb))
    return;
  expr = get_ancestor_addr_info (assign, &obj, &offset);
  if (!expr)
    return;
  parm = TREE_OPERAND (expr, 0);
  index = ipa_get_param_decl_index (info, SSA_NAME_VAR (parm));
  if (index < 0)
    return;

  cond_bb = single_pred (assign_bb);
  gcond *cond = safe_dyn_cast <gcond *> (*gsi_last_bb (cond_bb));
  if (!cond
      || gimple_cond_code (cond) != NE_EXPR
      || gimple_cond_lhs (cond) != parm
      || !integer_zerop (gimple_cond_rhs (cond)))
    return;

  phi_bb = gimple_bb (phi);
  for (i = 0; i < 2; i++)
    {
      basic_block pred = EDGE_PRED (phi_bb, i)->src;
      if (pred != assign_bb && pred != cond_bb)
	return;
    }

  ipa_set_ancestor_jf (jfunc, offset, index,
		       parm_ref_data_pass_through_p (fbi, index, call, parm),
		       true);
}

/* Inspect the given TYPE and return true iff it has the same structure (the
   same number of fields of the same types) as a C++ member pointer.  If
   METHOD_PTR and DELTA are non-NULL, store the trees representing the
   corresponding fields there.  */

static bool
type_like_member_ptr_p (tree type, tree *method_ptr, tree *delta)
{
  tree fld;

  if (TREE_CODE (type) != RECORD_TYPE)
    return false;

  fld = TYPE_FIELDS (type);
  if (!fld || !POINTER_TYPE_P (TREE_TYPE (fld))
      || TREE_CODE (TREE_TYPE (TREE_TYPE (fld))) != METHOD_TYPE
      || !tree_fits_uhwi_p (DECL_FIELD_OFFSET (fld)))
    return false;

  if (method_ptr)
    *method_ptr = fld;

  fld = DECL_CHAIN (fld);
  if (!fld || INTEGRAL_TYPE_P (fld)
      || !tree_fits_uhwi_p (DECL_FIELD_OFFSET (fld)))
    return false;
  if (delta)
    *delta = fld;

  if (DECL_CHAIN (fld))
    return false;

  return true;
}

/* If RHS is an SSA_NAME and it is defined by a simple copy assign statement,
   return the rhs of its defining statement, and this statement is stored in
   *RHS_STMT.  Otherwise return RHS as it is.  */

static inline tree
get_ssa_def_if_simple_copy (tree rhs, gimple **rhs_stmt)
{
  while (TREE_CODE (rhs) == SSA_NAME && !SSA_NAME_IS_DEFAULT_DEF (rhs))
    {
      gimple *def_stmt = SSA_NAME_DEF_STMT (rhs);

      if (gimple_assign_single_p (def_stmt))
	rhs = gimple_assign_rhs1 (def_stmt);
      else
	break;
      *rhs_stmt = def_stmt;
    }
  return rhs;
}

/* Simple linked list, describing contents of an aggregate before call.  */

struct ipa_known_agg_contents_list
{
  /* Offset and size of the described part of the aggregate.  */
  HOST_WIDE_INT offset, size;

  /* Type of the described part of the aggregate.  */
  tree type;

  /* Known constant value or jump function data describing contents.  */
  struct ipa_load_agg_data value;

  /* True if value.pass_through.operand represents an invariant base address
     with an unknown byte offset (IPA_JF_CONST_UNKNOWN_OFFSET).  */
  bool constant_unknown_offset;

  /* Pointer to the next structure in the list.  */
  struct ipa_known_agg_contents_list *next;
};

/* Add an aggregate content item into a linked list of
   ipa_known_agg_contents_list structure, in which all elements
   are sorted ascendingly by offset.  */

static inline void
add_to_agg_contents_list (struct ipa_known_agg_contents_list **plist,
			  struct ipa_known_agg_contents_list *item)
{
  struct ipa_known_agg_contents_list *list = *plist;

  for (; list; list = list->next)
    {
      if (list->offset >= item->offset)
	break;

      plist = &list->next;
    }

  item->next = list;
  *plist = item;
}

/* Check whether a given aggregate content is clobbered by certain element in
   a linked list of ipa_known_agg_contents_list.  */

static inline bool
clobber_by_agg_contents_list_p (struct ipa_known_agg_contents_list *list,
				struct ipa_known_agg_contents_list *item)
{
  for (; list; list = list->next)
    {
      if (list->offset >= item->offset)
	return list->offset < item->offset + item->size;

      if (list->offset + list->size > item->offset)
	return true;
    }

  return false;
}

/* Build aggregate jump function from LIST, assuming there are exactly
   VALUE_COUNT entries there and that offset of the passed argument
   is ARG_OFFSET and store it into JFUNC.  */

static void
build_agg_jump_func_from_list (struct ipa_known_agg_contents_list *list,
			       int value_count, HOST_WIDE_INT arg_offset,
			       struct ipa_jump_func *jfunc)
{
  vec_safe_reserve (jfunc->agg.items, value_count, true);
  for (; list; list = list->next)
    {
      struct ipa_agg_jf_item item;
      tree operand = list->value.pass_through.operand;

      if (list->value.pass_through.formal_id >= 0)
	{
	  /* Content value is derived from some formal parameter.  */
	  if (list->value.offset >= 0)
	    item.jftype = IPA_JF_LOAD_AGG;
	  else
	    item.jftype = IPA_JF_PASS_THROUGH;

	  item.value.load_agg = list->value;
	  if (operand)
	    item.value.pass_through.operand
	      = unshare_expr_without_location (operand);
	  else
	    {
	      enum tree_code op = list->value.pass_through.operation;
	      gcc_checking_assert (op == NOP_EXPR
				   || TREE_CODE_CLASS (op) == tcc_unary
				   || op == POINTER_PLUS_EXPR);
	    }
	}
      else if (list->constant_unknown_offset)
	{
	  /* Content value is an invariant base address with unknown offset.  */
	  gcc_checking_assert (operand);
	  item.jftype = IPA_JF_CONST_UNKNOWN_OFFSET;
	  item.value.constant_unknown_offset
	    = unshare_expr_without_location (operand);
	}
      else if (operand)
	{
	  /* Content value is known constant.  */
	  item.jftype = IPA_JF_CONST;
	  item.value.constant = unshare_expr_without_location (operand);
	}
      else
	continue;

      item.type = list->type;
      gcc_assert (tree_to_shwi (TYPE_SIZE (list->type)) == list->size);

      item.offset = list->offset - arg_offset;
      gcc_assert ((item.offset % BITS_PER_UNIT) == 0);

      jfunc->agg.items->quick_push (item);
    }
}

/* Given an assignment statement STMT, try to collect information into
   AGG_VALUE that will be used to construct jump function for RHS of the
   assignment, from which content value of an aggregate part comes.

   Besides constant and simple pass-through jump functions, also try to
   identify whether it matches the following pattern that can be described by
   a load-value-from-aggregate jump function, which is a derivative of simple
   pass-through jump function.

     foo (int *p)
     {
       ...

       *(q_5 + 4) = *(p_3(D) + 28) op 1;
       bar (q_5);
     }

   Here IPA_LOAD_AGG_DATA data structure is informative enough to describe
   constant, simple pass-through and load-vale-from-aggregate. If value
   is constant, it will be kept in field OPERAND, and field FORMAL_ID is
   set to -1. For simple pass-through and load-value-from-aggregate, field
   FORMAL_ID specifies the related formal parameter index, and field
   OFFSET can be used to distinguish them, -1 means simple pass-through,
   otherwise means load-value-from-aggregate.  */

static void
analyze_agg_content_value (struct ipa_func_body_info *fbi,
			   struct ipa_load_agg_data *agg_value,
			   gimple *stmt,
			   bool *constant_unknown_offset_p)
{
  gcc_checking_assert (constant_unknown_offset_p);
  gimple *orig_stmt = stmt;
  tree lhs = gimple_assign_lhs (stmt);
  tree rhs1 = gimple_assign_rhs1 (stmt);
  tree orig_lhs = lhs;
  tree orig_rhs1 = rhs1;
  enum tree_code code;
  int index = -1;

  /* Initialize jump function data for the aggregate part.  */
  memset (agg_value, 0, sizeof (*agg_value));
  agg_value->pass_through.operation = NOP_EXPR;
  agg_value->pass_through.formal_id = -1;
  agg_value->offset = -1;
  *constant_unknown_offset_p = false;

  if (AGGREGATE_TYPE_P (TREE_TYPE (lhs))  /* TODO: Support aggregate type.  */
      || TREE_THIS_VOLATILE (lhs)
      || TREE_CODE (lhs) == BIT_FIELD_REF
      || contains_bitfld_component_ref_p (lhs))
    return;

  /* Skip SSA copies.  */
  while (gimple_assign_rhs_class (stmt) == GIMPLE_SINGLE_RHS)
    {
      if (TREE_CODE (rhs1) != SSA_NAME || SSA_NAME_IS_DEFAULT_DEF (rhs1))
	break;

      stmt = SSA_NAME_DEF_STMT (rhs1);
      if (!is_gimple_assign (stmt))
	break;

      lhs = gimple_assign_lhs (stmt);
      rhs1 = gimple_assign_rhs1 (stmt);
    }

  if (gphi *phi = dyn_cast<gphi *> (stmt))
    {
      /* Also special case like the following (a is a formal parameter):

	   _12 = *a_11(D).dim[0].stride;
	   ...
	   # iftmp.22_9 = PHI <_12(2), 1(3)>
	   ...
	   parm.6.dim[0].stride = iftmp.22_9;
	   ...
	   __x_MOD_foo (&parm.6, b_31(D));

	 The aggregate function describing parm.6.dim[0].stride is encoded as a
	 PASS-THROUGH jump function with ASSERT_EXPR operation with operand 1
	 (the constant from the PHI node).  */

      if (gimple_phi_num_args (phi) != 2
	  || lto_variably_modified_type_p (TREE_TYPE (lhs)))
	goto try_unknown_offset;
      tree arg0 = gimple_phi_arg_def (phi, 0);
      tree arg1 = gimple_phi_arg_def (phi, 1);
      tree operand;

      if (is_gimple_ip_invariant (arg1))
	{
	  operand = arg1;
	  rhs1 = arg0;
	}
      else if (is_gimple_ip_invariant (arg0))
	{
	  operand = arg0;
	  rhs1 = arg1;
	}
      else
	goto try_unknown_offset;

      rhs1 = get_ssa_def_if_simple_copy (rhs1, &stmt);
      if (!is_gimple_assign (stmt))
	goto try_unknown_offset;

      code = ASSERT_EXPR;
      agg_value->pass_through.operand = operand;
      agg_value->pass_through.op_type = TREE_TYPE (lhs);
    }
  else if (is_gimple_assign (stmt))
    {
      code = gimple_assign_rhs_code (stmt);
      switch (gimple_assign_rhs_class (stmt))
	{
	case GIMPLE_SINGLE_RHS:
	  if (is_gimple_ip_invariant (rhs1))
	    {
	      agg_value->pass_through.operand = rhs1;
	      return;
	    }
	  code = NOP_EXPR;
	  break;

	case GIMPLE_UNARY_RHS:
	  /* NOTE: A GIMPLE_UNARY_RHS operation might not be tcc_unary
	     (truth_not_expr is example), GIMPLE_BINARY_RHS does not imply
	     tcc_binary, this subtleness is somewhat misleading.

	     Since tcc_unary is widely used in IPA-CP code to check an operation
	     with one operand, here we only allow tc_unary operation to avoid
	     possible problem.  Then we can use (opclass == tc_unary) or not to
	     distinguish unary and binary.  */
	  if (TREE_CODE_CLASS (code) != tcc_unary || CONVERT_EXPR_CODE_P (code)
	      || lto_variably_modified_type_p (TREE_TYPE (lhs)))
	    goto try_unknown_offset;

	  rhs1 = get_ssa_def_if_simple_copy (rhs1, &stmt);
	  agg_value->pass_through.op_type = TREE_TYPE (lhs);
	  break;

	case GIMPLE_BINARY_RHS:
	  {
	    gimple *rhs1_stmt = stmt;
	    gimple *rhs2_stmt = stmt;
	    tree rhs2 = gimple_assign_rhs2 (stmt);

	    if (lto_variably_modified_type_p (TREE_TYPE (lhs)))
	      goto try_unknown_offset;

	    rhs1 = get_ssa_def_if_simple_copy (rhs1, &rhs1_stmt);
	    rhs2 = get_ssa_def_if_simple_copy (rhs2, &rhs2_stmt);

	    if (is_gimple_ip_invariant (rhs2))
	      {
		agg_value->pass_through.operand = rhs2;
		agg_value->pass_through.op_type = TREE_TYPE (lhs);
		stmt = rhs1_stmt;
	      }
	    else if (is_gimple_ip_invariant (rhs1))
	      {
		if (TREE_CODE_CLASS (code) == tcc_comparison)
		  code = swap_tree_comparison (code);
		else if (!commutative_tree_code (code))
		  goto try_unknown_offset;

		agg_value->pass_through.operand = rhs1;
		agg_value->pass_through.op_type = TREE_TYPE (lhs);
		stmt = rhs2_stmt;
		rhs1 = rhs2;
	      }
	    else
	      goto try_unknown_offset;

	    if (TREE_CODE_CLASS (code) != tcc_comparison
		&& !useless_type_conversion_p (TREE_TYPE (lhs),
					       TREE_TYPE (rhs1)))
	      goto try_unknown_offset;
	  }
	  break;

	default:
	  goto try_unknown_offset;
	}
    }
  else
    goto try_unknown_offset;

  if (TREE_CODE (rhs1) != SSA_NAME)
    index = load_from_unmodified_param_or_agg (fbi, fbi->info, stmt,
					       &agg_value->offset,
					       &agg_value->by_ref);
  else if (SSA_NAME_IS_DEFAULT_DEF (rhs1))
    index = ipa_get_param_decl_index (fbi->info, SSA_NAME_VAR (rhs1));

  if (index >= 0)
    {
      if (agg_value->offset >= 0)
	agg_value->type = TREE_TYPE (rhs1);
      agg_value->pass_through.formal_id = index;
      agg_value->pass_through.operation = code;
      return;
    }

try_unknown_offset:
  memset (agg_value, 0, sizeof (*agg_value));
  agg_value->pass_through.operation = NOP_EXPR;
  agg_value->pass_through.formal_id = -1;
  agg_value->offset = -1;

  if (gimple_assign_single_p (orig_stmt)
      && POINTER_TYPE_P (TREE_TYPE (orig_lhs))
      && !lto_variably_modified_type_p (TREE_TYPE (orig_lhs))
      && TREE_CODE (orig_rhs1) == SSA_NAME)
    {
      ipa_unknown_off_parm_data d;
      if (analyze_unknown_offset_ptr_origin (fbi, fbi->info, orig_rhs1, &d))
	{
	  if (d.found_index >= 0)
	    {
	      agg_value->pass_through.formal_id = d.found_index;
	      agg_value->pass_through.operation = POINTER_PLUS_EXPR;
	      agg_value->pass_through.operand = NULL_TREE;
	      agg_value->pass_through.op_type = TREE_TYPE (orig_lhs);
	      if (d.is_agg)
		{
		  agg_value->offset = d.agg_offset;
		  agg_value->by_ref = d.by_ref;
		  agg_value->type = TREE_TYPE (d.parm_ptr);
		}
	    }
	  else if (d.found_cst)
	    {
	      agg_value->pass_through.operand = d.found_cst;
	      *constant_unknown_offset_p = true;
	    }
	}
    }
}

/* If STMT is a memory store to the object whose address is BASE, extract
   information (offset, size, and value) into CONTENT, and return true,
   otherwise we conservatively assume the whole object is modified with
   unknown content, and return false.  CHECK_REF means that access to object
   is expected to be in form of MEM_REF expression.  */

static bool
extract_mem_content (struct ipa_func_body_info *fbi,
		     gimple *stmt, tree base, bool check_ref,
		     struct ipa_known_agg_contents_list *content)
{
  HOST_WIDE_INT lhs_offset, lhs_size;
  bool reverse;

  gassign *a_stmt = dyn_cast<gassign *> (stmt);
  if (!a_stmt)
    return false;

  tree lhs = gimple_assign_lhs (a_stmt);
  tree lhs_base = get_ref_base_and_extent_hwi (lhs, &lhs_offset, &lhs_size,
					       &reverse);
  if (!lhs_base)
    return false;

  if (check_ref)
    {
      if (TREE_CODE (lhs_base) != MEM_REF
	  || TREE_OPERAND (lhs_base, 0) != base
	  || !integer_zerop (TREE_OPERAND (lhs_base, 1)))
	return false;
    }
  else if (lhs_base != base)
    return false;

  content->offset = lhs_offset;
  content->size = lhs_size;
  content->type = TREE_TYPE (lhs);
  content->constant_unknown_offset = false;
  content->next = NULL;

  analyze_agg_content_value (fbi, &content->value, a_stmt,
			     &content->constant_unknown_offset);
  return true;
}

/* Traverse statements from CALL backwards, scanning whether an aggregate given
   in ARG is filled in constants or values that are derived from caller's
   formal parameter in the way described by some kinds of jump functions.  FBI
   is the context of the caller function for interprocedural analysis.  ARG can
   either be an aggregate expression or a pointer to an aggregate.  ARG_TYPE is
   the type of the aggregate, JFUNC is the jump function for the aggregate.  */

static void
determine_known_aggregate_parts (struct ipa_func_body_info *fbi,
				 gcall *call, tree arg,
				 tree arg_type,
				 struct ipa_jump_func *jfunc)
{
  struct ipa_known_agg_contents_list *list = NULL, *all_list = NULL;
  bitmap visited = NULL;
  int item_count = 0, value_count = 0;
  HOST_WIDE_INT arg_offset, arg_size;
  tree arg_base;
  bool check_ref, by_ref;
  ao_ref r;
  int max_agg_items = opt_for_fn (fbi->node->decl, param_ipa_max_agg_items);

  if (max_agg_items == 0)
    return;

  /* The function operates in three stages.  First, we prepare check_ref, r,
     arg_base and arg_offset based on what is actually passed as an actual
     argument.  */

  if (POINTER_TYPE_P (arg_type))
    {
      by_ref = true;
      if (TREE_CODE (arg) == SSA_NAME)
	{
	  tree type_size;
          if (!tree_fits_uhwi_p (TYPE_SIZE (TREE_TYPE (arg_type)))
	      || !POINTER_TYPE_P (TREE_TYPE (arg)))
            return;
	  check_ref = true;
	  arg_base = arg;
	  arg_offset = 0;
	  type_size = TYPE_SIZE (TREE_TYPE (arg_type));
	  arg_size = tree_to_uhwi (type_size);
	  ao_ref_init_from_ptr_and_size (&r, arg_base, NULL_TREE);
	}
      else if (TREE_CODE (arg) == ADDR_EXPR)
	{
	  bool reverse;

	  arg = TREE_OPERAND (arg, 0);
	  arg_base = get_ref_base_and_extent_hwi (arg, &arg_offset,
						  &arg_size, &reverse);
	  if (!arg_base)
	    return;
	  if (DECL_P (arg_base))
	    {
	      check_ref = false;
	      ao_ref_init (&r, arg_base);
	    }
	  else
	    return;
	}
      else
	return;
    }
  else
    {
      bool reverse;

      gcc_checking_assert (AGGREGATE_TYPE_P (TREE_TYPE (arg)));

      by_ref = false;
      check_ref = false;
      arg_base = get_ref_base_and_extent_hwi (arg, &arg_offset,
					      &arg_size, &reverse);
      if (!arg_base)
	return;

      ao_ref_init (&r, arg);
    }

  /* Second stage traverses virtual SSA web backwards starting from the call
     statement, only looks at individual dominating virtual operand (its
     definition dominates the call), as long as it is confident that content
     of the aggregate is affected by definition of the virtual operand, it
     builds a sorted linked list of ipa_agg_jf_list describing that.  */

  for (tree dom_vuse = gimple_vuse (call);
       dom_vuse && fbi->aa_walk_budget > 0;)
    {
      gimple *stmt = SSA_NAME_DEF_STMT (dom_vuse);

      if (gphi *phi = dyn_cast <gphi *> (stmt))
	{
	  dom_vuse = get_continuation_for_phi (phi, &r, true,
					       fbi->aa_walk_budget,
					       &visited, NULL, NULL);
	  continue;
	}

      fbi->aa_walk_budget--;
      if (stmt_may_clobber_ref_p_1 (stmt, &r))
	{
	  struct ipa_known_agg_contents_list *content
			= XALLOCA (struct ipa_known_agg_contents_list);

	  if (!extract_mem_content (fbi, stmt, arg_base, check_ref, content))
	    break;

	  /* Now we get a dominating virtual operand, and need to check
	     whether its value is clobbered any other dominating one.  */
	  if ((content->value.pass_through.formal_id >= 0
	       || content->value.pass_through.operand)
	      && !clobber_by_agg_contents_list_p (all_list, content)
	      /* Since IPA-CP stores results with unsigned int offsets, we can
		 discard those which would not fit now before we stream them to
		 WPA.  */
	      && (content->offset + content->size - arg_offset
		  <= (HOST_WIDE_INT) UINT_MAX * BITS_PER_UNIT))
	    {
	      struct ipa_known_agg_contents_list *copy
			= XALLOCA (struct ipa_known_agg_contents_list);

	      /* Add to the list consisting of only dominating virtual
		 operands, whose definitions can finally reach the call.  */
	      add_to_agg_contents_list (&list, (*copy = *content, copy));

	      if (++value_count == max_agg_items)
		break;
	    }

	  /* Add to the list consisting of all dominating virtual operands.  */
	  add_to_agg_contents_list (&all_list, content);

	  if (++item_count == 2 * max_agg_items)
	    break;
	}
      dom_vuse = gimple_vuse (stmt);
   }

  if (visited)
    BITMAP_FREE (visited);

  /* If no concrete aggregate slot content was found when passing the address
     of an addressable scalar pointer local variable or parameter, check
     whether all stores and EAF_POINTER_ADJUST calls on it preserve a single
     base pointer with an unknown offset.  */
  if (!value_count
      && by_ref
      && !check_ref
      && arg_offset == 0
      && POINTER_TYPE_P (TREE_TYPE (arg_base))
      && !lto_variably_modified_type_p (TREE_TYPE (arg_base))
      && tree_fits_shwi_p (TYPE_SIZE (TREE_TYPE (arg_base)))
      && tree_to_shwi (TYPE_SIZE (TREE_TYPE (arg_base))) == arg_size)
    {
      ipa_unknown_off_parm_data d;
      if (analyze_local_ptr_var_origin (fbi, fbi->info, arg_base, &d))
	{
	  struct ipa_known_agg_contents_list *content
	    = XALLOCA (struct ipa_known_agg_contents_list);
	  memset (content, 0, sizeof (*content));
	  content->offset = 0;
	  content->size = arg_size;
	  content->type = TREE_TYPE (arg_base);
	  content->value.offset = -1;
	  content->value.pass_through.formal_id = -1;
	  content->value.pass_through.operation = NOP_EXPR;
	  if (d.found_index >= 0)
	    {
	      content->value.pass_through.formal_id = d.found_index;
	      content->value.pass_through.operation = POINTER_PLUS_EXPR;
	      content->value.pass_through.operand = NULL_TREE;
	      content->value.pass_through.op_type = TREE_TYPE (arg_base);
	      if (d.is_agg)
		{
		  content->value.offset = d.agg_offset;
		  content->value.by_ref = d.by_ref;
		  content->value.type = TREE_TYPE (d.parm_ptr);
		}
	    }
	  else if (d.found_cst)
	    {
	      content->value.pass_through.operand = d.found_cst;
	      content->constant_unknown_offset = true;
	    }
	  list = content;
	  value_count = 1;
	}
    }

  /* Third stage just goes over the list and creates an appropriate vector of
     ipa_agg_jf_item structures out of it, of course only if there are
     any meaningful items to begin with.  */

  if (value_count)
    {
      jfunc->agg.by_ref = by_ref;
      build_agg_jump_func_from_list (list, value_count, arg_offset, jfunc);
    }
}


/* Return the Ith param type of callee associated with call graph
   edge E.  */

tree
ipa_get_callee_param_type (struct cgraph_edge *e, int i)
{
  int n;
  /* An indirect edge has no call statement when the body of its caller isn't
     loaded, e.g. at WPA, which leaves nothing to take the type from.  */
  if (!e->callee && !e->call_stmt)
    return NULL;
  tree type = (e->callee
	       ? TREE_TYPE (e->callee->decl)
	       : gimple_call_fntype (e->call_stmt));
  tree t = TYPE_ARG_TYPES (type);

  for (n = 0; n < i; n++)
    {
      if (!t)
        break;
      t = TREE_CHAIN (t);
    }
  if (t && t != void_list_node)
    return TREE_VALUE (t);
  if (!e->callee)
    return NULL;
  t = DECL_ARGUMENTS (e->callee->decl);
  for (n = 0; n < i; n++)
    {
      if (!t)
	return NULL;
      t = TREE_CHAIN (t);
    }
  if (t)
    return TREE_TYPE (t);
  return NULL;
}

/* Return a pointer to an ipa_vr just like TMP, but either find it in
   ipa_vr_hash_table or allocate it in GC memory.  */

static ipa_vr *
ipa_get_value_range_1 (const vrange &tmp)
{
  inchash::hash hstate;
  inchash::add_vrange (tmp, hstate);
  hashval_t hash = hstate.end ();
  ipa_vr **slot = ipa_vr_hash_table->find_slot_with_hash (&tmp, hash, INSERT);
  if (*slot)
    return *slot;

  ipa_vr *vr = new (ggc_alloc<ipa_vr> ()) ipa_vr (tmp);
  *slot = vr;
  return vr;
}

/* Wrapper around ipa_get_value_range_1 which will remove any local pointer
   information from prange.  */

static ipa_vr *
ipa_get_value_range (const vrange &tmp)
{
  /* A points-to that names something only invariant within the caller --
     the address of one of its locals, say -- must not travel to the callee.
     Same restriction as ipa_record_return_value_range_1; see PR125857.
     Drop just the points-to rather than the whole range, as the bounds and
     the bitmask remain valid.  */
  if (is_a <prange> (tmp))
    {
      prange pr = as_a <prange> (tmp);
      if (pr.clear_function_local_addr ())
	{
	  if (dump_file && (dump_flags & TDF_DETAILS))
	    {
	      fprintf (dump_file, "Dropping function-local address from ");
	      tmp.dump (dump_file);
	      fprintf (dump_file, "\n");
	    }
	}
      return ipa_get_value_range_1 (pr);
    }
  return ipa_get_value_range_1 (tmp);
}

/* Assign to JF a pointer to a range just like TMP but either fetch a
   copy from ipa_vr_hash_table or allocate a new on in GC memory.  */

static void
ipa_set_jfunc_vr (ipa_jump_func *jf, const vrange &tmp)
{
  jf->m_vr = ipa_get_value_range (tmp);
}

static void
ipa_set_jfunc_vr (ipa_jump_func *jf, const ipa_vr &vr)
{
  value_range tmp;
  vr.get_vrange (tmp);
  ipa_set_jfunc_vr (jf, tmp);
}

/* Given VAL that conforms to is_gimple_ip_invariant, produce a VRANGE that
   represents it as a range.  CONTEXT_NODE is the call graph node representing
   the function for which optimization flags should be evaluated.  */

void
ipa_get_range_from_ip_invariant (vrange &r, tree val, cgraph_node *context_node)
{
  if (TREE_CODE (val) == ADDR_EXPR)
    {
      symtab_node *symbol;
      tree base = TREE_OPERAND (val, 0);
      if (!DECL_P (base))
	{
	  r.set_varying (TREE_TYPE (val));
	  return;
	}
      if (!decl_in_symtab_p (base))
	{
	  r.set_nonzero (TREE_TYPE (val));
	  return;
	}
      if (!(symbol = symtab_node::get (base)))
	{
	  r.set_varying (TREE_TYPE (val));
	  return;
	}

      bool delete_null_pointer_checks
	= opt_for_fn (context_node->decl, flag_delete_null_pointer_checks);
      if (symbol->nonzero_address (delete_null_pointer_checks))
	r.set_nonzero (TREE_TYPE (val));
      else
	r.set_varying (TREE_TYPE (val));
    }
  else
    r.set (val, val);
}

/* If T is an SSA_NAME that is the result of a simple type conversion statement
   from an integer type to another integer type which is known to be able to
   represent the values the operand of the conversion can hold, return the
   operand of that conversion, otherwise return T.  */

static tree
skip_a_safe_conversion_op (tree t)
{
  if (TREE_CODE (t) != SSA_NAME
      || SSA_NAME_IS_DEFAULT_DEF (t))
    return t;

  auto *def = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (t));
  if (!def
      || !CONVERT_EXPR_CODE_P (gimple_assign_rhs_code (def))
      || !INTEGRAL_TYPE_P (TREE_TYPE (t))
      || !INTEGRAL_TYPE_P (TREE_TYPE (gimple_assign_rhs1 (def))))
    return t;

  tree rhs1 = gimple_assign_rhs1 (def);
  if (TYPE_PRECISION (TREE_TYPE (t))
      >= TYPE_PRECISION (TREE_TYPE (rhs1)))
    return gimple_assign_rhs1 (def);

  value_range vr (TREE_TYPE (rhs1));
  if (!get_range_query (cfun)->range_of_expr (vr, rhs1, def)
      || vr.undefined_p ())
    return t;

  irange &ir = as_a <irange> (vr);
  if (range_fits_type_p (&ir, TYPE_PRECISION (TREE_TYPE (t)),
			 TYPE_SIGN (TREE_TYPE (t))))
      return gimple_assign_rhs1 (def);

  return t;
}

/* Compute jump function for all arguments of callsite CS and insert the
   information in the jump_functions array in the ipa_edge_args corresponding
   to this callsite.  */

static void
ipa_compute_jump_functions_for_edge (struct ipa_func_body_info *fbi,
				     struct cgraph_edge *cs)
{
  ipa_node_params *info = ipa_node_params_sum->get (cs->caller);
  ipa_edge_args *args = ipa_edge_args_sum->get_create (cs);
  gcall *call = cs->call_stmt;
  callback_info *ci = callback_info_sum->get (cs);
  int n, arg_num = callback_call_num_args_summary (call, ci);
  bool useful_context = false;

  if (arg_num == 0 || args->jump_functions)
    return;
  vec_safe_grow_cleared (args->jump_functions, arg_num, true);
  if (flag_devirtualize)
    vec_safe_grow_cleared (args->polymorphic_call_contexts, arg_num, true);

  if (ipa_func_spec_opts_forbid_analysis_p (cs->caller))
    return;

  auto_vec<cgraph_edge*> callback_edges;
  for (n = 0; n < arg_num; n++)
    {
      struct ipa_jump_func *jfunc = ipa_get_ith_jump_func (args, n);
      tree arg;
      if (cs->callback)
	{
	  gcc_assert (cs->callee->assume_function);
	  int remapped_idx = ci->arg_mapping[n];
	  if (remapped_idx == ARG_MAPPING_UNKNOWN_IDX)
	    continue;
	  arg = gimple_call_arg (call, remapped_idx);
	}
      else
	arg = gimple_call_arg (call, n);
      tree param_type = ipa_get_callee_param_type (cs, n);
      if (flag_devirtualize && POINTER_TYPE_P (TREE_TYPE (arg)))
	{
	  tree instance;
	  class ipa_polymorphic_call_context context (cs->caller->decl,
						       arg, cs->call_stmt,
						       &instance);
	  context.get_dynamic_type (instance, arg, NULL, cs->call_stmt,
				    &fbi->aa_walk_budget);
	  *ipa_get_ith_polymorhic_call_context (args, n) = context;
	  if (!context.useless_p ())
	    useful_context = true;
	}

      value_range vr (TREE_TYPE (arg));
      if (POINTER_TYPE_P (TREE_TYPE (arg)))
	{
	  if (!get_range_query (cfun)->range_of_expr (vr, arg, cs->call_stmt)
	      || vr.varying_p ()
	      || vr.undefined_p ())
	    {
	      if (tree_single_nonzero_p (arg))
		vr.set_nonzero (TREE_TYPE (arg));
	      else
		vr.set_varying (TREE_TYPE (arg));
	    }
	  gcc_assert (!vr.undefined_p ());
	  unsigned HOST_WIDE_INT bitpos;
	  unsigned align = BITS_PER_UNIT;

	  if (!vr.singleton_p ())
	    get_pointer_alignment_1 (arg, &align, &bitpos);

	  if (align > BITS_PER_UNIT
	      && opt_for_fn (cs->caller->decl, flag_ipa_bit_cp))
	    {
	      unsigned prec = TYPE_PRECISION (TREE_TYPE (arg));
	      wide_int mask
		= wi::bit_and_not (wi::mask (prec, false, prec),
				   wide_int::from (align / BITS_PER_UNIT - 1,
						   prec, UNSIGNED));
	      wide_int value = wide_int::from (bitpos / BITS_PER_UNIT, prec,
					       UNSIGNED);
	      irange_bitmask bm (value, mask);
	      vr.update_bitmask (bm);
	      ipa_set_jfunc_vr (jfunc, vr);
	    }
	  else if (!vr.varying_p ())
	    ipa_set_jfunc_vr (jfunc, vr);
	  else
	    gcc_assert (!jfunc->m_vr);
	}
      else
	{
	  if (param_type
	      && ipa_vr_supported_type_p (TREE_TYPE (arg))
	      && ipa_vr_supported_type_p (param_type)
	      && get_range_query (cfun)->range_of_expr (vr, arg, cs->call_stmt)
	      && !vr.undefined_p ())
	    {
	      value_range resvr (vr);
	      range_cast (resvr, param_type);
	      if (!resvr.undefined_p () && !resvr.varying_p ())
		ipa_set_jfunc_vr (jfunc, resvr);
	      else
		gcc_assert (!jfunc->m_vr);
	    }
	  else
	    gcc_assert (!jfunc->m_vr);
	}

      tree orig_arg = arg;
      tree orig_type = TREE_TYPE (orig_arg);
      bool stripped_int_conv = false;
      for (unsigned steps = 0; steps < 16 && TREE_CODE (arg) == SSA_NAME;
	   steps++)
	{
	  tree next = skip_a_safe_conversion_op (arg);
	  if (next != arg)
	    {
	      if (!stripped_int_conv
		  || (TYPE_SIGN (TREE_TYPE (next))
		      == TYPE_SIGN (TREE_TYPE (arg))
		      && TYPE_SIGN (TREE_TYPE (arg))
			 == TYPE_SIGN (orig_type)))
		{
		  stripped_int_conv = true;
		  arg = next;
		  continue;
		}
	      break;
	    }
	  if (SSA_NAME_IS_DEFAULT_DEF (arg))
	    break;
	  gimple *def = SSA_NAME_DEF_STMT (arg);
	  if (gassign *a = dyn_cast <gassign *> (def))
	    {
	      enum tree_code rcode = gimple_assign_rhs_code (a);
	      tree rhs1 = gimple_assign_rhs1 (a);
	      if (rcode == SSA_NAME
		  || (CONVERT_EXPR_CODE_P (rcode)
		      && ipa_safe_ptr_conversion_p (TREE_TYPE (arg),
						    TREE_TYPE (rhs1))))
		{
		  arg = rhs1;
		  continue;
		}
	    }
	  else if (gcall *def_call = dyn_cast <gcall *> (def))
	    {
	      unsigned int ret_arg;
	      bool adjusted = false;
	      if (gimple_call_return_arg_index (def_call, &ret_arg, nullptr,
						&adjusted)
		  && !adjusted)
		{
		  tree inner = gimple_call_arg (def_call, ret_arg);
		  if (useless_type_conversion_p (TREE_TYPE (arg),
						 TREE_TYPE (inner)))
		    {
		      arg = inner;
		      continue;
		    }
		}
	    }
	  break;
	}
      /* Do not turn an unwrapped SSA_NAME into an IPA_JF_CONST ADDR_EXPR of a
	 function or global/static variable (including subobjects):
	 ipa_set_jf_constant or adjust_references_in_caller would expect
	 cs->call_stmt to own the IPA_REF_ADDR reference.  */
      if (arg != orig_arg && TREE_CODE (arg) == ADDR_EXPR)
	{
	  tree base = get_base_address (TREE_OPERAND (arg, 0));
	  if (base
	      && (TREE_CODE (base) == FUNCTION_DECL
		  || (VAR_P (base) && is_global_var (base))))
	    arg = orig_arg;
	}
      if (is_gimple_ip_invariant (arg)
	  || (VAR_P (arg) && is_global_var (arg) && TREE_READONLY (arg)))
	{
	  ipa_set_jf_constant (jfunc, arg, cs);
	  if (arg == orig_arg && TREE_CODE (arg) == ADDR_EXPR)
	    {
	      tree pointee = TREE_OPERAND (arg, 0);
	      if (TREE_CODE (pointee) == FUNCTION_DECL && !cs->callback
		  && cs->callee)
		{
		  /* Argument is a pointer to a function. Look for a callback
		     attribute describing this argument.  */
		  tree callback_attr
		    = lookup_attribute ("callback_only",
					DECL_ATTRIBUTES (cs->callee->decl));
		  for (; callback_attr;
		       callback_attr
		       = lookup_attribute ("callback_only",
					   TREE_CHAIN (callback_attr)))
		    if (callback_get_fn_index (callback_attr) == n)
		      break;

		  /* If no callback attribute is found, check if the function is
		     a special case.  */
		  if (!callback_attr
		      && callback_is_special_cased (cs->callee->decl, call))
		    {
		      callback_attr
			= callback_special_case_attr (cs->callee->decl);
		      /* Check if the special attribute describes the correct
			 attribute, as a special cased function might have
			 multiple callbacks.  */
		      if (callback_get_fn_index (callback_attr) != n)
			callback_attr = NULL;
		    }

		  /* If a callback attribute describing this pointer is found,
		     create a callback edge to the pointee function to
		     allow for further optimizations.  */
		  if (callback_attr)
		    {
		      cgraph_node *kernel_node
			= cgraph_node::get_create (pointee);
		      cgraph_edge *cbe
			= cs->make_callback (kernel_node, n, callback_attr);
		      callback_edges.safe_push (cbe);
		    }
		}
	    }
	}
      else if (!is_gimple_reg_type (TREE_TYPE (arg))
	       && TREE_CODE (arg) == PARM_DECL)
	{
	  int index = ipa_get_param_decl_index (info, arg);

	  gcc_assert (index >=0);
	  /* Aggregate passed by value, check for pass-through, otherwise we
	     will attempt to fill in aggregate contents later in this
	     for cycle.  */
	  if (parm_preserved_before_stmt_p (fbi, index, call, arg))
	    {
	      ipa_set_jf_simple_pass_through (jfunc, index, false);
	      continue;
	    }
	}
      else if (TREE_CODE (arg) == SSA_NAME)
	{
	  if (SSA_NAME_IS_DEFAULT_DEF (arg))
	    {
	      int index = ipa_get_param_decl_index (info, SSA_NAME_VAR (arg));
	      if (index >= 0)
		{
		  bool agg_p;
		  agg_p = parm_ref_data_pass_through_p (fbi, index, call, arg);
		  ipa_set_jf_simple_pass_through (jfunc, index, agg_p);
		}
	    }
	  else
	    {
	      gimple *stmt = SSA_NAME_DEF_STMT (arg);
	      if (is_gimple_assign (stmt))
		compute_complex_assign_jump_func (fbi, info, jfunc,
						  call, stmt, arg, param_type);
	      else if (gimple_code (stmt) == GIMPLE_PHI)
		compute_complex_ancestor_jump_func (fbi, info, jfunc,
						    call,
						    as_a <gphi *> (stmt));

	      if (jfunc->type == IPA_JF_UNKNOWN
		  && POINTER_TYPE_P (TREE_TYPE (arg))
		  && (!param_type || POINTER_TYPE_P (param_type)))
		{
		  ipa_unknown_off_parm_data d;
		  if (analyze_unknown_offset_ptr_origin (fbi, info, arg, &d))
		    {
		      tree op_type = param_type ? param_type : TREE_TYPE (arg);
		      if (d.found_index >= 0 && !d.is_agg
			  && !lto_variably_modified_type_p (op_type))
			ipa_set_jf_arith_pass_through (jfunc, d.found_index,
						       NULL_TREE,
						       POINTER_PLUS_EXPR,
						       op_type);
		      else if (d.found_cst)
			ipa_set_jf_constant_unknown_offset (jfunc, d.found_cst);
		    }
		}
	    }
	}

      /* If ARG is pointer, we cannot use its type to determine the type of aggregate
	 passed (because type conversions are ignored in gimple).  Usually we can
	 safely get type from function declaration, but in case of K&R prototypes or
	 variadic functions we can try our luck with type of the pointer passed.
	 TODO: Since we look for actual initialization of the memory object, we may better
	 work out the type based on the memory stores we find.  */
      if (!param_type)
	param_type = TREE_TYPE (arg);

      if ((jfunc->type != IPA_JF_PASS_THROUGH
	      || !ipa_get_jf_pass_through_agg_preserved (jfunc))
	  && (jfunc->type != IPA_JF_ANCESTOR
	      || !ipa_get_jf_ancestor_agg_preserved (jfunc))
	  && (AGGREGATE_TYPE_P (TREE_TYPE (arg))
	      || POINTER_TYPE_P (param_type)))
	determine_known_aggregate_parts (fbi, call, arg, param_type, jfunc);
    }

  if (!callback_edges.is_empty ())
    {
      /* For every callback edge, fetch jump functions of arguments
	 passed to them and copy them over to their respective summaries.
	 This avoids recalculating them for every callback edge, since their
	 arguments are just passed through.  */
      unsigned j;
      for (j = 0; j < callback_edges.length (); j++)
	{
	  cgraph_edge *callback_edge = callback_edges[j];
	  ipa_edge_args *cb_summary
	    = ipa_edge_args_sum->get_create (callback_edge);
	  callback_info *ci = callback_info_sum->get (callback_edge);
	  auto_vec<int> &arg_mapping = ci->arg_mapping;
	  unsigned i;
	  for (i = 0; i < arg_mapping.length (); i++)
	    {
	      if (arg_mapping[i] == ARG_MAPPING_UNKNOWN_IDX)
		continue;
	      class ipa_jump_func *src
		= ipa_get_ith_jump_func (args, arg_mapping[i]);
	      class ipa_jump_func *dst = ipa_get_ith_jump_func (cb_summary, i);
	      ipa_duplicate_jump_function (cs, callback_edge, src, dst);
	    }
	}
    }

  if (!useful_context)
    vec_free (args->polymorphic_call_contexts);
}

/* Compute jump functions for all edges - both direct and indirect - outgoing
   from BB.  */

static void
ipa_compute_jump_functions_for_bb (struct ipa_func_body_info *fbi, basic_block bb)
{
  struct ipa_bb_info *bi = ipa_get_bb_info (fbi, bb);
  int i;
  struct cgraph_edge *cs;

  FOR_EACH_VEC_ELT_REVERSE (bi->cg_edges, i, cs)
    {
      struct cgraph_node *callee = cs->callee;

      if (callee)
	{
	  callee = callee->ultimate_alias_target ();
	  /* We do not need to bother analyzing calls to unknown functions
	     unless they may become known during lto/whopr.  */
	  if (!callee->definition && !flag_lto
	      && !gimple_call_fnspec (cs->call_stmt).known_p ()
	      && !callback_edge_callee_has_attr (cs))
	    continue;
	}
      ipa_compute_jump_functions_for_edge (fbi, cs);
    }
}

/* If REF is a memory access that loads a function pointer (but not a method
   pointer) from a RECORD_TYPE, return true and store the type of the RECORD to
   *REC_TYPE and the byte offset of the field to *FLD_OFFSET.  Otherwise return
   false.  OHS es the "other hand side" which is used to check type
   compatibility with field in question, when possible.  */

static bool
is_func_ptr_from_record (tree ref, tree *rec_type, unsigned *fld_offset,
			 tree ohs)
{
  if (!POINTER_TYPE_P (TREE_TYPE (ref))
      || TREE_CODE (TREE_TYPE (TREE_TYPE (ref))) != FUNCTION_TYPE)
    return false;

  if (TREE_CODE (ref) == COMPONENT_REF
      && TREE_CODE (TREE_TYPE (TREE_OPERAND (ref, 0))) == RECORD_TYPE)
    {
      gcc_assert (POINTER_TYPE_P (TREE_TYPE (ohs)));
      ohs = TREE_TYPE (TREE_TYPE (ohs));
      tree ftype = TREE_TYPE (TREE_OPERAND (ref, 1));
      if (!POINTER_TYPE_P (ftype))
	return false;
      ftype = TREE_TYPE (ftype);
      if (!types_compatible_p (ohs, ftype))
	return false;

      tree tree_off = bit_position (TREE_OPERAND (ref, 1));
      if (!tree_fits_shwi_p (tree_off))
	return false;
      HOST_WIDE_INT bit_offset = tree_to_shwi (tree_off);
      if (bit_offset % BITS_PER_UNIT)
	return false;
      HOST_WIDE_INT unit_offset = bit_offset / BITS_PER_UNIT;
      if (unit_offset > UINT_MAX)
	return false;
      *rec_type = TYPE_MAIN_VARIANT (TREE_TYPE (TREE_OPERAND (ref, 0)));
      *fld_offset = unit_offset;
      return true;
    }
  else if (TREE_CODE (ref) == MEM_REF
	   && POINTER_TYPE_P (TREE_TYPE (TREE_OPERAND (ref, 0)))
	   && (TREE_CODE (TREE_TYPE (TREE_TYPE (TREE_OPERAND (ref, 0))))
	       == RECORD_TYPE)
	   && tree_fits_shwi_p (TREE_OPERAND (ref, 1)))
    {
      HOST_WIDE_INT unit_offset = tree_to_shwi (TREE_OPERAND (ref, 1));
      if (unit_offset > UINT_MAX)
	return false;
      *rec_type
	= TYPE_MAIN_VARIANT (TREE_TYPE (TREE_TYPE (TREE_OPERAND (ref, 0))));
      *fld_offset = unit_offset;
      return true;
    }
  return false;
}

/* If STMT looks like a statement loading a value from a member pointer formal
   parameter, return that parameter and store the offset of the field to
   *OFFSET_P, if it is non-NULL.  Otherwise return NULL (but *OFFSET_P still
   might be clobbered).  If USE_DELTA, then we look for a use of the delta
   field rather than the pfn.  */

static tree
ipa_get_stmt_member_ptr_load_param (gimple *stmt, bool use_delta,
				    HOST_WIDE_INT *offset_p)
{
  tree rhs, fld, ptr_field, delta_field;
  tree ref_field = NULL_TREE;
  tree ref_offset = NULL_TREE;

  if (!gimple_assign_single_p (stmt))
    return NULL_TREE;

  rhs = gimple_assign_rhs1 (stmt);
  if (TREE_CODE (rhs) == COMPONENT_REF)
    {
      ref_field = TREE_OPERAND (rhs, 1);
      rhs = TREE_OPERAND (rhs, 0);
    }

  if (TREE_CODE (rhs) == MEM_REF)
    {
      ref_offset = TREE_OPERAND (rhs, 1);
      if (ref_field && integer_nonzerop (ref_offset))
	return NULL_TREE;
    }
  else if (!ref_field)
    return NULL_TREE;

  if (TREE_CODE (rhs) == MEM_REF
      && TREE_CODE (TREE_OPERAND (rhs, 0)) == SSA_NAME
      && SSA_NAME_IS_DEFAULT_DEF (TREE_OPERAND (rhs, 0)))
    {
      rhs = TREE_OPERAND (rhs, 0);
      if (TREE_CODE (SSA_NAME_VAR (rhs)) != PARM_DECL
	  || !type_like_member_ptr_p (TREE_TYPE (TREE_TYPE (rhs)), &ptr_field,
				      &delta_field))
	return NULL_TREE;
    }
  else
    {
      if (TREE_CODE (rhs) == MEM_REF
	  && TREE_CODE (TREE_OPERAND (rhs, 0)) == ADDR_EXPR)
	rhs = TREE_OPERAND (TREE_OPERAND (rhs, 0), 0);
      if (TREE_CODE (rhs) != PARM_DECL
	  || !type_like_member_ptr_p (TREE_TYPE (rhs), &ptr_field,
				      &delta_field))
	return NULL_TREE;
    }

  if (use_delta)
    fld = delta_field;
  else
    fld = ptr_field;

  if (ref_field)
    {
      if (ref_field != fld)
	return NULL_TREE;
    }
  else if (!tree_int_cst_equal (byte_position (fld), ref_offset))
    return NULL_TREE;

  if (offset_p)
    *offset_p = int_bit_position (fld);
  return rhs;
}

/* Returns true iff T is an SSA_NAME defined by a statement.  */

static bool
ipa_is_ssa_with_stmt_def (tree t)
{
  if (TREE_CODE (t) == SSA_NAME
      && !SSA_NAME_IS_DEFAULT_DEF (t))
    return true;
  else
    return false;
}

/* Analyze the CALL and examine uses of formal parameters of the caller NODE
   (described by INFO).  PARMS_AINFO is a pointer to a vector containing
   intermediate information about each formal parameter.  Currently it checks
   whether the call calls a pointer that is a formal parameter and if so, the
   parameter is marked with the called flag and an indirect call graph edge
   describing the call is created.  This is very simple for ordinary pointers
   represented in SSA but not-so-nice when it comes to member pointers.  The
   ugly part of this function does nothing more than trying to match the
   pattern of such a call.  Look up the documentation of macro
   TARGET_PTRMEMFUNC_VBIT_LOCATION for details.  An example of such a pattern
   is the gimple dump below, the call is on the last line:

     <bb 2>:
       f$__delta_5 = f.__delta;
       f$__pfn_24 = f.__pfn;

   or
     <bb 2>:
       f$__delta_5 = MEM[(struct  *)&f];
       f$__pfn_24 = MEM[(struct  *)&f + 4B];

   and a few lines below:

     <bb 5>
       D.2496_3 = (int) f$__pfn_24;
       D.2497_4 = D.2496_3 & 1;
       if (D.2497_4 != 0)
         goto <bb 3>;
       else
         goto <bb 4>;

     <bb 6>:
       D.2500_7 = (unsigned int) f$__delta_5;
       D.2501_8 = &S + D.2500_7;
       D.2502_9 = (int (*__vtbl_ptr_type) (void) * *) D.2501_8;
       D.2503_10 = *D.2502_9;
       D.2504_12 = f$__pfn_24 + -1;
       D.2505_13 = (unsigned int) D.2504_12;
       D.2506_14 = D.2503_10 + D.2505_13;
       D.2507_15 = *D.2506_14;
       iftmp.11_16 = (String:: *) D.2507_15;

     <bb 7>:
       # iftmp.11_1 = PHI <iftmp.11_16(3), f$__pfn_24(2)>
       D.2500_19 = (unsigned int) f$__delta_5;
       D.2508_20 = &S + D.2500_19;
       D.2493_21 = iftmp.11_1 (D.2508_20, 4);

   Such patterns are results of simple calls to a member pointer:

     int doprinting (int (MyString::* f)(int) const)
     {
       MyString S ("somestring");

       return (S.*f)(4);
     }

   Moreover, the function also looks for called pointers loaded from aggregates
   passed by value or reference.  */

static void
ipa_analyze_indirect_call_uses (struct ipa_func_body_info *fbi, gcall *call,
				tree target)
{
  class ipa_node_params *info = fbi->info;
  HOST_WIDE_INT offset;
  bool by_ref;

  if (SSA_NAME_IS_DEFAULT_DEF (target))
    {
      tree var = SSA_NAME_VAR (target);
      int index = ipa_get_param_decl_index (info, var);
      if (index >= 0)
	{
	  cgraph_edge *cs = fbi->node->get_edge (call);
	  cgraph_simple_indirect_info *sii =
	    as_a <cgraph_simple_indirect_info *> (cs->indirect_info);
	  sii->param_index = index;
	  gcc_assert (!sii->agg_contents && !sii->member_ptr);
	  ipa_set_param_used_by_indirect_call (info, index, true);
	}
      return;
    }

  int index;
  gimple *def = SSA_NAME_DEF_STMT (target);
  bool guaranteed_unmodified;
  if (gimple_assign_single_p (def))
    {
      cgraph_edge *cs = fbi->node->get_edge (call);
      cgraph_simple_indirect_info *sii =
	as_a <cgraph_simple_indirect_info *> (cs->indirect_info);
      tree rectype;
      unsigned fldoff;
      if (is_func_ptr_from_record (gimple_assign_rhs1 (def), &rectype, &fldoff,
				   target))
	{
	  sii->fnptr_loaded_from_record = 1;
	  sii->fld_offset = fldoff;
	  sii->rec_type = rectype;
	}
      if (ipa_load_from_parm_agg (fbi, info->descriptors, def,
				  gimple_assign_rhs1 (def), &index, &offset,
				  NULL, &by_ref, &guaranteed_unmodified))
	{
	  sii->param_index = index;
	  sii->offset = offset;
	  sii->agg_contents = 1;
	  sii->by_ref = by_ref;
	  sii->guaranteed_unmodified = guaranteed_unmodified;
	  ipa_set_param_used_by_indirect_call (info, index, true);
	  return;
	}
    }

  /* Now we need to try to match the complex pattern of calling a member
     pointer. */
  if (gimple_code (def) != GIMPLE_PHI
      || gimple_phi_num_args (def) != 2
      || !POINTER_TYPE_P (TREE_TYPE (target))
      || TREE_CODE (TREE_TYPE (TREE_TYPE (target))) != METHOD_TYPE)
    return;

  /* First, we need to check whether one of these is a load from a member
     pointer that is a parameter to this function. */
  tree n1 = PHI_ARG_DEF (def, 0);
  tree n2 = PHI_ARG_DEF (def, 1);
  if (!ipa_is_ssa_with_stmt_def (n1) || !ipa_is_ssa_with_stmt_def (n2))
    return;
  gimple *d1 = SSA_NAME_DEF_STMT (n1);
  gimple *d2 = SSA_NAME_DEF_STMT (n2);

  tree rec;
  basic_block bb, virt_bb;
  basic_block join = gimple_bb (def);
  if ((rec = ipa_get_stmt_member_ptr_load_param (d1, false, &offset)))
    {
      if (ipa_get_stmt_member_ptr_load_param (d2, false, NULL))
	return;

      bb = EDGE_PRED (join, 0)->src;
      virt_bb = gimple_bb (d2);
    }
  else if ((rec = ipa_get_stmt_member_ptr_load_param (d2, false, &offset)))
    {
      bb = EDGE_PRED (join, 1)->src;
      virt_bb = gimple_bb (d1);
    }
  else
    return;

  /* Second, we need to check that the basic blocks are laid out in the way
     corresponding to the pattern. */

  if (!single_pred_p (virt_bb) || !single_succ_p (virt_bb)
      || single_succ (virt_bb) != join)
    return;


  if (single_pred (virt_bb) != bb)
    {
      /* In cases when the distinction between a normal and a virtual
	 function is encoded in the delta field, the load of the
	 actual non-virtual function pointer can be in its own BB.  */

      if (!single_pred_p (bb) || !single_succ_p (bb))
	return;
      bb = single_pred (bb);
      if (bb != single_pred (virt_bb))
	return;
    }

  /* Third, let's see that the branching is done depending on the least
     significant bit of the pfn. */

  gcond *branch = safe_dyn_cast <gcond *> (*gsi_last_bb (bb));
  if (!branch)
    return;

  if ((gimple_cond_code (branch) != NE_EXPR
       && gimple_cond_code (branch) != EQ_EXPR)
      || !integer_zerop (gimple_cond_rhs (branch)))
    return;

  tree cond = gimple_cond_lhs (branch);
  if (!ipa_is_ssa_with_stmt_def (cond))
    return;

  def = SSA_NAME_DEF_STMT (cond);
  if (!is_gimple_assign (def)
      || gimple_assign_rhs_code (def) != BIT_AND_EXPR
      || !integer_onep (gimple_assign_rhs2 (def)))
    return;

  cond = gimple_assign_rhs1 (def);
  if (!ipa_is_ssa_with_stmt_def (cond))
    return;

  def = SSA_NAME_DEF_STMT (cond);

  if (is_gimple_assign (def)
      && CONVERT_EXPR_CODE_P (gimple_assign_rhs_code (def)))
    {
      cond = gimple_assign_rhs1 (def);
      if (!ipa_is_ssa_with_stmt_def (cond))
	return;
      def = SSA_NAME_DEF_STMT (cond);
    }

  tree rec2;
  rec2 = ipa_get_stmt_member_ptr_load_param (def,
					     (TARGET_PTRMEMFUNC_VBIT_LOCATION
					      == ptrmemfunc_vbit_in_delta),
					     NULL);
  if (rec != rec2)
    return;

  if (TREE_CODE (rec) == SSA_NAME)
    {
      index = ipa_get_param_decl_index (info, SSA_NAME_VAR (rec));
      if (index < 0
	  || !parm_ref_data_preserved_p (fbi, index, call,
					 gimple_assign_rhs1 (def)))
	return;
      by_ref = true;
    }
  else
    {
      index = ipa_get_param_decl_index (info, rec);
      if (index < 0
	  || !parm_preserved_before_stmt_p (fbi, index, call, rec))
	return;
      by_ref = false;
    }

  cgraph_edge *cs = fbi->node->get_edge (call);
  cgraph_simple_indirect_info *sii =
    as_a <cgraph_simple_indirect_info *> (cs->indirect_info);
  sii->param_index = index;
  sii->offset = offset;
  sii->agg_contents = 1;
  sii->member_ptr = 1;
  sii->by_ref = by_ref;
  sii->guaranteed_unmodified = 1;
  ipa_set_param_used_by_indirect_call (info, index, true);
  return;
}

/* Analyze a CALL to an OBJ_TYPE_REF which is passed in TARGET and if the
   object referenced in the expression is a formal parameter of the caller
   FBI->node (described by FBI->info), create a call note for the
   statement.  */

static void
ipa_analyze_virtual_call_uses (struct ipa_func_body_info *fbi,
			       gcall *call, tree target)
{
  tree obj = OBJ_TYPE_REF_OBJECT (target);
  int index;
  HOST_WIDE_INT anc_offset;

  if (!flag_devirtualize)
    return;

  if (TREE_CODE (obj) != SSA_NAME)
    return;

  class ipa_node_params *info = fbi->info;
  if (SSA_NAME_IS_DEFAULT_DEF (obj))
    {
      if (TREE_CODE (SSA_NAME_VAR (obj)) != PARM_DECL)
	return;

      anc_offset = 0;
      index = ipa_get_param_decl_index (info, SSA_NAME_VAR (obj));
      gcc_assert (index >= 0);
      if (detect_type_change_ssa (fbi, obj, obj_type_ref_class (target),
				  call))
	return;
    }
  else
    {
      gimple *stmt = SSA_NAME_DEF_STMT (obj);
      tree expr;

      expr = get_ancestor_addr_info (stmt, &obj, &anc_offset);
      if (!expr)
	return;
      index = ipa_get_param_decl_index (info,
					SSA_NAME_VAR (TREE_OPERAND (expr, 0)));
      gcc_assert (index >= 0);
      if (detect_type_change (fbi, obj, expr, obj_type_ref_class (target),
			      call, anc_offset))
	return;
    }

  cgraph_edge *cs = fbi->node->get_edge (call);
  cgraph_polymorphic_indirect_info *pii =
    as_a <cgraph_polymorphic_indirect_info *> (cs->indirect_info);
  pii->param_index = index;
  pii->offset = anc_offset;
  gcc_assert (pii->otr_token == tree_to_shwi (OBJ_TYPE_REF_TOKEN (target)));
  gcc_assert (pii->otr_type == obj_type_ref_class (target));
  ipa_set_param_used_by_indirect_call (info, index, true);
  ipa_set_param_used_by_polymorphic_call (info, index, true);
}

/* Analyze a call statement CALL whether and how it utilizes formal parameters
   of the caller (described by INFO).  PARMS_AINFO is a pointer to a vector
   containing intermediate information about each formal parameter.  */

static void
ipa_analyze_call_uses (struct ipa_func_body_info *fbi, gcall *call)
{
  tree target = gimple_call_fn (call);

  /* Internal .ASSUME call.  Create a callback edge to its body, calculate its
     jump functions and return.  This is done here as the main creation route in
     ipa_compute_jump_functions_for_edge doesn't analyze call statements.  */
  if (callback_ifn_assume_call_p (call))
    {
      tree callee_decl = TREE_OPERAND (gimple_call_arg (call, 0), 0);
      cgraph_node *target = cgraph_node::get_create (callee_decl);
      cgraph_edge *cbei
	= cgraph_edge::make_callback_internal (fbi->node, target, call);
      ipa_compute_jump_functions_for_edge (fbi, cbei);
      return;
    }

  if (!target
      || (TREE_CODE (target) != SSA_NAME
          && !virtual_method_call_p (target)))
    return;

  struct cgraph_edge *cs = fbi->node->get_edge (call);
  /* If we previously turned the call into a direct call, there is
     no need to analyze.  */
  if (cs && !cs->indirect_unknown_callee)
    return;

  cgraph_polymorphic_indirect_info *pii;
  if (flag_devirtualize
      && (pii
	  = dyn_cast <cgraph_polymorphic_indirect_info *> (cs->indirect_info)))
    {
      tree instance;
      tree target = gimple_call_fn (call);
      ipa_polymorphic_call_context context (current_function_decl,
					    target, call, &instance);

      gcc_checking_assert (pii->otr_type == obj_type_ref_class (target));
      gcc_checking_assert (pii->otr_token
			   == tree_to_shwi (OBJ_TYPE_REF_TOKEN (target)));

      pii->vptr_changed
	= !context.get_dynamic_type (instance,
				     OBJ_TYPE_REF_OBJECT (target),
				     obj_type_ref_class (target), call,
				     &fbi->aa_walk_budget);
      pii->context = context;
    }

  if (TREE_CODE (target) == SSA_NAME)
    ipa_analyze_indirect_call_uses (fbi, call, target);
  else if (virtual_method_call_p (target))
    ipa_analyze_virtual_call_uses (fbi, call, target);
}

/* Store that that there was a store of FN to a record of type REC_TYPE and
   FLD_OFFSET.  */

static void
note_fnptr_in_record (tree rec_type, unsigned fld_offset, tree fn)
{
  gcc_assert (TREE_CODE (fn) == FUNCTION_DECL);
  gcc_assert (TREE_CODE (rec_type) == RECORD_TYPE);
  gcc_checking_assert (TYPE_MAIN_VARIANT (rec_type) == rec_type);
  if (!noted_fnptrs_in_records)
    noted_fnptrs_in_records = hash_table<noted_fnptr_hasher>::create_ggc (37);

  noted_fnptr_store repr;
  repr.rec_type = rec_type;
  repr.fld_offset = fld_offset;

  noted_fnptr_store **slot = noted_fnptrs_in_records->find_slot (&repr,
								NO_INSERT);
  if (slot)
    {
      if ((*slot)->fn && (*slot)->fn != fn)
	(*slot)->fn = nullptr;
      return;
    }

  slot = noted_fnptrs_in_records->find_slot (&repr, INSERT);
  *slot = ggc_cleared_alloc<noted_fnptr_store> ();
  (*slot)->rec_type = rec_type;
  (*slot)->fn = fn;
  (*slot)->fld_offset = fld_offset;

  return;
}

/* Dump contents of noted_fnptrs_in_records to F in humad readable form.  */

void DEBUG_FUNCTION
ipa_dump_noted_record_fnptrs (FILE *f)
{
  if (!noted_fnptrs_in_records)
    {
      fprintf (f, "No noted function pointers stored in records.\n\n");
      return;
    }

  fprintf (f, "Noted function pointers stored in records:\n");
  for (auto iter = noted_fnptrs_in_records->begin ();
       iter != noted_fnptrs_in_records->end ();
       ++iter)
    {
      const noted_fnptr_store *elem = *iter;
      fprintf (f, "  Type:");
      print_generic_expr (f, elem->rec_type);
      fprintf (f, ", offset %ul, function: ", elem->fld_offset);
      print_generic_expr (f, elem->fn);
      fprintf (f, "\n");
    }
  fprintf (f, "\n");
}

/* Dump contents of noted_fnptrs_in_records to stderr in humad readable
   form.  */

void DEBUG_FUNCTION
ipa_debug_noted_record_fnptrs (void)
{
  ipa_dump_noted_record_fnptrs (stderr);
}


/* If we have noticed a single function pointer stored into a record of type
   REC_TYPE at the given FLD_OFFSET (measured in bytes), return its
   declaration.  Otherwise return NULL_TREE.  */

tree
ipa_single_noted_fnptr_in_record (tree rec_type, unsigned fld_offset)
{
  if (!noted_fnptrs_in_records)
    return NULL_TREE;

  gcc_checking_assert (TYPE_MAIN_VARIANT (rec_type) == rec_type);

  noted_fnptr_store repr;
  repr.rec_type = rec_type;
  repr.fld_offset = fld_offset;

  noted_fnptr_store **slot = noted_fnptrs_in_records->find_slot (&repr,
								NO_INSERT);
  if (!slot)
    return NULL_TREE;
  return (*slot)->fn;
}

/* Free the hash table storing the information about function pointers stored
   to a particular position in record typed structures.  */

void
ipa_free_noted_fnptr_calls ()
{
  if (noted_fnptrs_in_records)
    {
      noted_fnptrs_in_records->empty ();
      noted_fnptrs_in_records = nullptr;
    }
}

/* Analyze the call statement STMT with respect to formal parameters (described
   in INFO) of caller given by FBI->NODE.  Also note any stores of function
   pointers to record typed memory.   */

static void
ipa_analyze_stmt_uses (struct ipa_func_body_info *fbi, gimple *stmt)
{
  if (is_gimple_call (stmt))
    ipa_analyze_call_uses (fbi, as_a <gcall *> (stmt));
  else if (gimple_assign_single_p (stmt)
	   && TREE_CODE (gimple_assign_rhs1 (stmt)) == ADDR_EXPR
	   && (TREE_CODE (TREE_OPERAND (gimple_assign_rhs1 (stmt), 0))
	       == FUNCTION_DECL))
    {
      tree rec_type;
      unsigned fld_offset;
      if (is_func_ptr_from_record (gimple_assign_lhs (stmt), &rec_type,
				   &fld_offset, gimple_assign_rhs1 (stmt)))
	note_fnptr_in_record (rec_type, fld_offset,
			      TREE_OPERAND (gimple_assign_rhs1 (stmt), 0));
    }
}

/* Callback of walk_stmt_load_store_addr_ops for the visit_load.
   If OP is a parameter declaration, mark it as used in the info structure
   passed in DATA.  */

static bool
visit_ref_for_mod_analysis (gimple *, tree op, tree, void *data)
{
  class ipa_node_params *info = (class ipa_node_params *) data;

  op = get_base_address (op);
  if (op
      && TREE_CODE (op) == PARM_DECL)
    {
      int index = ipa_get_param_decl_index (info, op);
      gcc_assert (index >= 0);
      ipa_set_param_used (info, index, true);
    }

  return false;
}

/* Scan the statements in BB and inspect the uses of formal parameters.  Store
   the findings in various structures of the associated ipa_node_params
   structure, such as parameter flags, notes etc.  FBI holds various data about
   the function being analyzed.  */

static void
ipa_analyze_params_uses_in_bb (struct ipa_func_body_info *fbi, basic_block bb)
{
  gimple_stmt_iterator gsi;
  for (gsi = gsi_start_bb (bb); !gsi_end_p (gsi); gsi_next (&gsi))
    {
      gimple *stmt = gsi_stmt (gsi);

      if (is_gimple_debug (stmt))
	continue;

      ipa_analyze_stmt_uses (fbi, stmt);
      walk_stmt_load_store_addr_ops (stmt, fbi->info,
				     visit_ref_for_mod_analysis,
				     visit_ref_for_mod_analysis,
				     visit_ref_for_mod_analysis);
    }
  for (gsi = gsi_start_phis (bb); !gsi_end_p (gsi); gsi_next (&gsi))
    walk_stmt_load_store_addr_ops (gsi_stmt (gsi), fbi->info,
				   visit_ref_for_mod_analysis,
				   visit_ref_for_mod_analysis,
				   visit_ref_for_mod_analysis);
}

/* Return true EXPR is a load from a dereference of SSA_NAME NAME.  */

static bool
load_from_dereferenced_name (tree expr, tree name)
{
  tree base = get_base_address (expr);
  return (TREE_CODE (base) == MEM_REF
	  && TREE_OPERAND (base, 0) == name);
}

/* Calculate controlled uses of parameters of NODE.  */

static void
ipa_analyze_controlled_uses (struct cgraph_node *node)
{
  ipa_node_params *info = ipa_node_params_sum->get (node);

  for (int i = 0; i < ipa_get_param_count (info); i++)
    {
      tree parm = ipa_get_param (info, i);
      int call_uses = 0;
      bool load_dereferenced = false;

      /* For SSA regs see if parameter is used.  For non-SSA we compute
	 the flag during modification analysis.  */
      if (is_gimple_reg (parm))
	{
	  tree ddef = ssa_default_def (DECL_STRUCT_FUNCTION (node->decl),
				       parm);
	  if (ddef && !has_zero_uses (ddef))
	    {
	      imm_use_iterator imm_iter;
	      gimple *stmt;

	      ipa_set_param_used (info, i, true);
	      FOR_EACH_IMM_USE_STMT (stmt, imm_iter, ddef)
		{
		  if (is_gimple_debug (stmt))
		    continue;

		  int all_stmt_uses = 0;
		  use_operand_p use_p;
		  FOR_EACH_IMM_USE_ON_STMT (use_p, imm_iter)
		    all_stmt_uses++;

		  if (is_gimple_call (stmt))
		    {
		      if (gimple_call_internal_p (stmt))
			{
			  call_uses = IPA_UNDESCRIBED_USE;
			  break;
			}
		      gcall *call_stmt = as_a <gcall *> (stmt);
		      tree lhs = gimple_call_lhs (call_stmt);
		      unsigned int ret_arg;
		      /* If the call returns DDEF (possibly adjusted, e.g. by
			 strchr or stpcpy) and the result is used, jump
			 functions may describe the result as a (possibly
			 arithmetic) pass-through of the parameter, so the
			 uses can no longer be tracked.  */
		      if (lhs
			  && (TREE_CODE (lhs) != SSA_NAME
			      || !has_zero_uses (lhs))
			  && gimple_call_return_arg_index (call_stmt, &ret_arg)
			  && gimple_call_arg (call_stmt, ret_arg) == ddef)
			{
			  call_uses = IPA_UNDESCRIBED_USE;
			  break;
			}
		      int recognized_stmt_uses;
		      if (gimple_call_fn (stmt) == ddef)
			recognized_stmt_uses = 1;
		      else
			recognized_stmt_uses = 0;
		      unsigned arg_count = gimple_call_num_args (stmt);
		      for (unsigned i = 0; i < arg_count; i++)
			{
			  tree arg = gimple_call_arg (stmt, i);
			  if (arg == ddef)
			    recognized_stmt_uses++;
			  else if (load_from_dereferenced_name (arg, ddef))
			    {
			      load_dereferenced = true;
			      recognized_stmt_uses++;
			    }
			}

		      if (recognized_stmt_uses != all_stmt_uses)
			{
			  call_uses = IPA_UNDESCRIBED_USE;
			  break;
			}
		      if (call_uses >= 0)
			call_uses += all_stmt_uses;
		    }
		  else if (gimple_assign_single_p (stmt))
		    {
		      tree rhs = gimple_assign_rhs1 (stmt);
		      if (all_stmt_uses != 1
			  || !load_from_dereferenced_name (rhs, ddef))
			{
			  call_uses = IPA_UNDESCRIBED_USE;
			  break;
			}
		      load_dereferenced = true;
		    }
		  else
		    {
		      call_uses = IPA_UNDESCRIBED_USE;
		      break;
		    }
		}
	    }
	  else
	    call_uses = 0;
	}
      else
	call_uses = IPA_UNDESCRIBED_USE;
      ipa_set_controlled_uses (info, i, call_uses);
      ipa_set_param_load_dereferenced (info, i, load_dereferenced);
    }
}

/* Free stuff in BI.  */

static void
free_ipa_bb_info (struct ipa_bb_info *bi)
{
  bi->cg_edges.release ();
  bi->param_aa_statuses.release ();
}

/* Dominator walker driving the analysis.  */

class analysis_dom_walker : public dom_walker
{
public:
  analysis_dom_walker (struct ipa_func_body_info *fbi)
    : dom_walker (CDI_DOMINATORS), m_fbi (fbi) {}

  edge before_dom_children (basic_block) final override;

private:
  struct ipa_func_body_info *m_fbi;
};

edge
analysis_dom_walker::before_dom_children (basic_block bb)
{
  ipa_analyze_params_uses_in_bb (m_fbi, bb);
  ipa_compute_jump_functions_for_bb (m_fbi, bb);
  return NULL;
}

/* Release body info FBI.  */

void
ipa_release_body_info (struct ipa_func_body_info *fbi)
{
  int i;
  struct ipa_bb_info *bi;

  FOR_EACH_VEC_ELT (fbi->bb_infos, i, bi)
    free_ipa_bb_info (bi);
  fbi->bb_infos.release ();
}

/* Initialize the array describing properties of formal parameters
   of NODE, analyze their uses and compute jump functions associated
   with actual arguments of calls from within NODE.  */

void
ipa_analyze_node (struct cgraph_node *node)
{
  struct ipa_func_body_info fbi;
  class ipa_node_params *info;

  ipa_check_create_node_params ();
  ipa_check_create_edge_args ();
  callback_info_sum_t::check_create_info_sum ();
  info = ipa_node_params_sum->get_create (node);

  if (info->analysis_done)
    return;
  info->analysis_done = 1;

  if (ipa_func_spec_opts_forbid_analysis_p (node)
      || (count_formal_params (node->decl)
	  >= (1 << IPA_PROP_ARG_INDEX_LIMIT_BITS)))
    {
      gcc_assert (!ipa_get_param_count (info));
      return;
    }

  struct function *func = DECL_STRUCT_FUNCTION (node->decl);
  push_cfun (func);
  calculate_dominance_info (CDI_DOMINATORS);
  ipa_initialize_node_params (node);
  ipa_analyze_controlled_uses (node);

  fbi.node = node;
  fbi.info = info;
  fbi.bb_infos = vNULL;
  fbi.bb_infos.safe_grow_cleared (last_basic_block_for_fn (cfun), true);
  fbi.param_count = ipa_get_param_count (info);
  fbi.aa_walk_budget = opt_for_fn (node->decl, param_ipa_max_aa_steps);

  for (struct cgraph_edge *cs = node->callees; cs; cs = cs->next_callee)
    {
      ipa_bb_info *bi = ipa_get_bb_info (&fbi, gimple_bb (cs->call_stmt));
      bi->cg_edges.safe_push (cs);
    }

  for (struct cgraph_edge *cs = node->indirect_calls; cs; cs = cs->next_callee)
    {
      ipa_bb_info *bi = ipa_get_bb_info (&fbi, gimple_bb (cs->call_stmt));
      bi->cg_edges.safe_push (cs);
    }

  enable_ranger (cfun, false);
  analysis_dom_walker (&fbi).walk (ENTRY_BLOCK_PTR_FOR_FN (cfun));
  disable_ranger (cfun);

  ipa_release_body_info (&fbi);
  free_dominance_info (CDI_DOMINATORS);
  pop_cfun ();
}

/* Analyze NODE and note any function pointers in record-typed static
   initializers.

   TODO: The current implementation does not traverse the initializers to scan
   records nested inside other types.  It should catch the most basic way of
   writing "virtual functions" in C but can be extended, of course.
*/

void
ipa_analyze_var_static_initializer (varpool_node *node)
{
  tree decl = node->decl;
  tree rec_type = TREE_TYPE (decl);
  if (TREE_CODE (rec_type) != RECORD_TYPE
      || TREE_CODE (DECL_INITIAL (decl)) != CONSTRUCTOR)
    return;
  rec_type = TYPE_MAIN_VARIANT (rec_type);

  unsigned ix;
  tree index, val;
  FOR_EACH_CONSTRUCTOR_ELT (CONSTRUCTOR_ELTS (DECL_INITIAL (decl)), ix, index,
			    val)
    {
      if (TREE_CODE (val) != ADDR_EXPR
	  || TREE_CODE (TREE_OPERAND (val, 0)) != FUNCTION_DECL
	  /* ObjC can produce constructor elements with NULL indices.  */
	  || !index)
	continue;
      HOST_WIDE_INT elt_offset = int_bit_position (index);
      if ((elt_offset % BITS_PER_UNIT) != 0)
	continue;
      elt_offset = elt_offset / BITS_PER_UNIT;
      if (elt_offset > UINT_MAX)
	continue;
      note_fnptr_in_record (rec_type, elt_offset, TREE_OPERAND (val, 0));
    }
}

/* Return true if jump function SRC (for formal parameter DST_FID of
   OLD_ROOT_INFO) is known in NEW_ROOT_INFO to evaluate to an address of
   readonly memory.  */

static bool
jfunc_points_to_readonly_memory_p (ipa_node_params *new_root_info,
				   ipa_node_params *old_root_info,
				   ipa_jump_func *src, int dst_fid)
{
  tree type = ipa_get_type (old_root_info, dst_fid);
  tree val = ipa_value_from_jfunc (new_root_info, src, type);
  return val && ipa_points_to_readonly_memory_p (val);
}

/* Update the jump functions associated with call graph edge E when the call
   graph edge CS is being inlined, assuming that E->caller is already (possibly
   indirectly) inlined into CS->callee and that E has not been inlined.  */

static void
update_jump_functions_after_inlining (struct cgraph_edge *cs,
				      struct cgraph_edge *e)
{
  ipa_edge_args *top = ipa_edge_args_sum->get (cs);
  ipa_edge_args *args = ipa_edge_args_sum->get (e);
  if (!args)
    return;
  ipa_node_params *old_inline_root_info = ipa_node_params_sum->get (cs->callee);
  ipa_node_params *new_inline_root_info
    = ipa_node_params_sum->get (cs->caller->inlined_to
				? cs->caller->inlined_to : cs->caller);
  int count = ipa_get_cs_argument_count (args);
  int i;

  for (i = 0; i < count; i++)
    {
      struct ipa_jump_func *dst = ipa_get_ith_jump_func (args, i);
      class ipa_polymorphic_call_context *dst_ctx
	= ipa_get_ith_polymorhic_call_context (args, i);

      if (dst->agg.items)
	{
	  struct ipa_agg_jf_item *item;
	  int j;

	  FOR_EACH_VEC_ELT (*dst->agg.items, j, item)
	    {
	      int dst_fid;
	      struct ipa_jump_func *src;

	      if (item->jftype != IPA_JF_PASS_THROUGH
		  && item->jftype != IPA_JF_LOAD_AGG)
		continue;

	      dst_fid = item->value.pass_through.formal_id;
	      if (!top || dst_fid >= ipa_get_cs_argument_count (top))
		{
		  item->jftype = IPA_JF_UNKNOWN;
		  continue;
		}

	      item->value.pass_through.formal_id = -1;
	      src = ipa_get_ith_jump_func (top, dst_fid);
	      if (src->type == IPA_JF_CONST)
		{
		  if (item->jftype == IPA_JF_PASS_THROUGH)
		    {
		      if (item->value.pass_through.operation == NOP_EXPR)
			{
			  item->jftype = IPA_JF_CONST;
			  item->value.constant = src->value.constant.value;
			  continue;
			}
		      if (item->value.pass_through.operation
			    == POINTER_PLUS_EXPR
			  && !item->value.pass_through.operand)
			{
			  tree cst = ipa_base_value_from_jfunc
				       (new_inline_root_info, src, item->type);
			  if (cst)
			    {
			      item->jftype = IPA_JF_CONST_UNKNOWN_OFFSET;
			      item->value.constant_unknown_offset
				= unshare_expr_without_location (cst);
			      continue;
			    }
			}
		      tree cst = ipa_get_jf_arith_result
				   (item->value.pass_through.operation,
				    src->value.constant.value,
				    item->value.pass_through.operand,
				    item->value.pass_through.op_type);
		      cst = ipacp_value_safe_for_type (item->type, cst);
		      if (cst)
			{
			  item->jftype = IPA_JF_CONST;
			  item->value.constant
			    = unshare_expr_without_location (cst);
			  continue;
			}
		    }
		  else if (item->jftype == IPA_JF_LOAD_AGG)
		    {
		      tree val = ipa_find_agg_cst_from_init
				   (src->value.constant.value,
				    item->value.load_agg.offset,
				    item->value.load_agg.by_ref,
				    item->value.load_agg.type);
		      if (val
			  && useless_type_conversion_p
			       (item->value.load_agg.type, TREE_TYPE (val)))
			{
			  if (item->value.load_agg.pass_through.operation
			      == POINTER_PLUS_EXPR
			      && !item->value.load_agg.pass_through.operand)
			    {
			      tree stripped = val;
			      STRIP_NOPS (stripped);
			      if (TREE_CODE (stripped) == ADDR_EXPR)
				{
				  poly_int64 off;
				  tree base = get_addr_base_and_unit_offset
				    (TREE_OPERAND (stripped, 0), &off);
				  if (base
				      && (CONSTANT_CLASS_P (base)
					  || DECL_P (base)))
				    {
				      tree base_addr
					= build_fold_addr_expr (base);
				      tree cst = ipacp_value_safe_for_type
					(item->type, base_addr);
				      if (cst)
					{
					  item->jftype
					    = IPA_JF_CONST_UNKNOWN_OFFSET;
					  item->value.constant_unknown_offset
					    = unshare_expr_without_location
						(cst);
					  continue;
					}
				    }
				}
			    }
			  tree cst
			    = ipa_get_jf_arith_result
				(item->value.load_agg.pass_through.operation,
				 val,
				 item->value.load_agg.pass_through.operand,
				 item->value.load_agg.pass_through.op_type);
			  cst = ipacp_value_safe_for_type (item->type, cst);
			  if (cst)
			    {
			      item->jftype = IPA_JF_CONST;
			      item->value.constant
				= unshare_expr_without_location (cst);
			      continue;
			    }
			}
		    }
		}
	      else if (src->type == IPA_JF_CONST_UNKNOWN_OFFSET)
		{
		  if (item->jftype == IPA_JF_PASS_THROUGH
		      && (item->value.pass_through.operation == NOP_EXPR
			  || item->value.pass_through.operation
			     == POINTER_PLUS_EXPR))
		    {
		      tree cst = ipa_base_value_from_jfunc
				   (new_inline_root_info, src, item->type);
		      if (cst)
			{
			  item->jftype = IPA_JF_CONST_UNKNOWN_OFFSET;
			  item->value.constant_unknown_offset
			    = unshare_expr_without_location (cst);
			  continue;
			}
		    }
		}
	      else if (src->type == IPA_JF_PASS_THROUGH
		       && (src->value.pass_through.operation == NOP_EXPR
			   || (item->jftype == IPA_JF_PASS_THROUGH
			       && item->value.pass_through.operation
				  == POINTER_PLUS_EXPR
			       && !item->value.pass_through.operand
			       && src->value.pass_through.operation
				  == POINTER_PLUS_EXPR)
			   || (item->jftype == IPA_JF_PASS_THROUGH
			       && item->value.pass_through.operation == NOP_EXPR
			       && ipa_jf_pass_through_unknown_offset_p (src))))
		{
		  if (item->jftype == IPA_JF_PASS_THROUGH
		      || !item->value.load_agg.by_ref
		      || src->value.pass_through.agg_preserved
		      || jfunc_points_to_readonly_memory_p
			   (new_inline_root_info, old_inline_root_info,
			    src, dst_fid))
		    {
		      item->value.pass_through.formal_id
			= src->value.pass_through.formal_id;
		      if (item->jftype == IPA_JF_PASS_THROUGH
			  && item->value.pass_through.operation == NOP_EXPR
			  && ipa_jf_pass_through_unknown_offset_p (src))
			{
			  item->value.pass_through.operation
			    = POINTER_PLUS_EXPR;
			  item->value.pass_through.operand = NULL_TREE;
			  item->value.pass_through.op_type
			    = src->value.pass_through.op_type;
			}
		    }
		}
	      else if (src->type == IPA_JF_ANCESTOR)
		{
		  if (item->jftype == IPA_JF_PASS_THROUGH)
		    {
		      if (!src->value.ancestor.offset
			  || (item->value.pass_through.operation
			      == POINTER_PLUS_EXPR
			      && !item->value.pass_through.operand))
			item->value.pass_through.formal_id
				= src->value.ancestor.formal_id;
		    }
		  else if (src->value.ancestor.agg_preserved
			   || jfunc_points_to_readonly_memory_p
				(new_inline_root_info, old_inline_root_info,
				 src, dst_fid))
		    {
		      gcc_checking_assert (item->value.load_agg.by_ref);

		      if (item->value.load_agg.offset >= 0
			  && src->value.ancestor.offset >= 0
			  && item->value.load_agg.offset
			     <= HOST_WIDE_INT_MAX - src->value.ancestor.offset)
			{
			  item->value.pass_through.formal_id
			    = src->value.ancestor.formal_id;
			  item->value.load_agg.offset
			    += src->value.ancestor.offset;
			}
		    }
		}

	      if (item->value.pass_through.formal_id < 0)
		item->jftype = IPA_JF_UNKNOWN;
	    }
	}

      if (dst->type == IPA_JF_ANCESTOR)
	{
	  struct ipa_jump_func *src;
	  int dst_fid = dst->value.ancestor.formal_id;

	  /* Variable number of arguments can cause havoc if we try to access
	     one that does not exist in the inlined edge.  So make sure we
	     don't.  */
	  if (!top || dst_fid >= ipa_get_cs_argument_count (top))
	    {
	      ipa_set_jf_unknown (dst);
	      continue;
	    }

	  class ipa_polymorphic_call_context *src_ctx
	    = ipa_get_ith_polymorhic_call_context (top, dst_fid);
	  src = ipa_get_ith_jump_func (top, dst_fid);

	  if (src_ctx && !src_ctx->useless_p ())
	    {
	      class ipa_polymorphic_call_context ctx = *src_ctx;

	      /* TODO: Make type preserved safe WRT contexts.  */
	      if (!ipa_get_jf_ancestor_type_preserved (dst))
		ctx.possible_dynamic_type_change (e->in_polymorphic_cdtor);
	      ctx.offset_by (dst->value.ancestor.offset);
	      if (!ctx.useless_p ())
		{
		  if (!dst_ctx)
		    {
		      vec_safe_grow_cleared (args->polymorphic_call_contexts,
					     count, true);
		      dst_ctx = ipa_get_ith_polymorhic_call_context (args, i);
		    }

		  dst_ctx->combine_with (ctx);
		}
	    }

	  /* Parameter and argument in ancestor jump function must be pointer
	     type, which means access to aggregate must be by-reference.  */
	  gcc_assert (!src->agg.items || src->agg.by_ref);

	  if (src->agg.items && dst->value.ancestor.agg_preserved)
	    {
	      struct ipa_agg_jf_item *item;
	      int j;

	      /* Currently we do not produce clobber aggregate jump functions,
		 replace with merging when we do.  */
	      gcc_assert (!dst->agg.items);

	      dst->agg.items = vec_safe_copy (src->agg.items);
	      dst->agg.by_ref = src->agg.by_ref;
	      FOR_EACH_VEC_SAFE_ELT (dst->agg.items, j, item)
		item->offset -= dst->value.ancestor.offset;
	    }

	  if (src->type == IPA_JF_CONST)
	    {
	      tree parm_type = ipa_get_callee_param_type (e, i);
	      tree cst = ipa_get_jf_ancestor_result (dst,
						     ipa_get_jf_constant (src));
	      if (cst && parm_type)
		cst = ipacp_value_safe_for_type (parm_type, cst);
	      if (cst)
		{
		  dst->type = IPA_JF_CONST;
		  dst->value.constant.value
		    = unshare_expr_without_location (cst);
		  ipa_zap_jf_refdesc (dst);
		}
	      else
		ipa_set_jf_unknown (dst);
	    }
	  else if (src->type == IPA_JF_PASS_THROUGH
		   && src->value.pass_through.operation == NOP_EXPR)
	    {
	      dst->value.ancestor.formal_id = src->value.pass_through.formal_id;
	      dst->value.ancestor.agg_preserved &=
		src->value.pass_through.agg_preserved;
	    }
	  else if (src->type == IPA_JF_CONST_UNKNOWN_OFFSET)
	    {
	      tree parm_type = ipa_get_callee_param_type (e, i);
	      tree cst = ipa_get_jf_constant_unknown_offset (src);
	      if (cst && parm_type)
		cst = ipacp_value_safe_for_type (parm_type, cst);
	      if (cst)
		ipa_set_jf_constant_unknown_offset (dst, cst);
	      else
		ipa_set_jf_unknown (dst);
	    }
	  else if (ipa_jf_pass_through_unknown_offset_p (src))
	    {
	      tree op_type = ipa_get_jf_pass_through_op_type (src);
	      int fid = ipa_get_jf_pass_through_formal_id (src);
	      ipa_set_jf_arith_pass_through (dst, fid, NULL_TREE,
					     POINTER_PLUS_EXPR, op_type);
	    }
	  else if (src->type == IPA_JF_ANCESTOR)
	    {
	      dst->value.ancestor.formal_id = src->value.ancestor.formal_id;
	      dst->value.ancestor.offset += src->value.ancestor.offset;
	      dst->value.ancestor.agg_preserved &=
		src->value.ancestor.agg_preserved;
	      dst->value.ancestor.keep_null |= src->value.ancestor.keep_null;
	    }
	  else
	    ipa_set_jf_unknown (dst);
	}
      else if (dst->type == IPA_JF_PASS_THROUGH)
	{
	  struct ipa_jump_func *src;
	  /* We must check range due to calls with variable number of arguments
	     and we cannot combine jump functions with operations.  */
	  if (dst->value.pass_through.operation == NOP_EXPR
	      && (top && dst->value.pass_through.formal_id
		  < ipa_get_cs_argument_count (top)))
	    {
	      int dst_fid = dst->value.pass_through.formal_id;
	      src = ipa_get_ith_jump_func (top, dst_fid);
	      bool dst_agg_p = ipa_get_jf_pass_through_agg_preserved (dst);
	      class ipa_polymorphic_call_context *src_ctx
		= ipa_get_ith_polymorhic_call_context (top, dst_fid);

	      if (src_ctx && !src_ctx->useless_p ())
		{
		  class ipa_polymorphic_call_context ctx = *src_ctx;

		  /* TODO: Make type preserved safe WRT contexts.  */
		  if (!ipa_get_jf_pass_through_type_preserved (dst))
		    ctx.possible_dynamic_type_change (e->in_polymorphic_cdtor);
		  if (!ctx.useless_p ())
		    {
		      if (!dst_ctx)
			{
			  vec_safe_grow_cleared (args->polymorphic_call_contexts,
						 count, true);
			  dst_ctx = ipa_get_ith_polymorhic_call_context (args, i);
			}
		      dst_ctx->combine_with (ctx);
		    }
		}
	      switch (src->type)
		{
		case IPA_JF_UNKNOWN:
		  ipa_set_jf_unknown (dst);
		  break;
		case IPA_JF_CONST:
		  ipa_convert_prop_cst_jf (dst, src,
					   ipa_get_type (old_inline_root_info,
							 dst_fid));
		  break;
		case IPA_JF_CONST_UNKNOWN_OFFSET:
		  {
		    tree parm_type
		      = ipa_get_type (old_inline_root_info, dst_fid);
		    tree new_val = ipacp_value_safe_for_type
		      (parm_type, ipa_get_jf_constant_unknown_offset (src));
		    if (new_val)
		      ipa_set_jf_constant_unknown_offset (dst, new_val);
		    else
		      ipa_set_jf_unknown (dst);
		    break;
		  }

		case IPA_JF_PASS_THROUGH:
		  {
		    int formal_id = ipa_get_jf_pass_through_formal_id (src);
		    enum tree_code operation;
		    operation = ipa_get_jf_pass_through_operation (src);

		    tree old_ir_ptype = ipa_get_type (old_inline_root_info,
						      dst_fid);
		    tree new_ir_ptype = ipa_get_type (new_inline_root_info,
						      formal_id);
		    if (!useless_type_conversion_p (old_ir_ptype, new_ir_ptype))
		      {
			/* Jump-function construction now permits type-casts
			   from an integer to another if the latter can hold
			   all values or has at least the same precision.
			   However, as we're combining multiple pass-through
			   functions together, we are losing information about
			   signedness and thus if conversions should sign or
			   zero extend.  Therefore we must prevent combining
			   such jump-function if signednesses do not match.  */
			if (!INTEGRAL_TYPE_P (old_ir_ptype)
			    || !INTEGRAL_TYPE_P (new_ir_ptype)
			    || (TYPE_UNSIGNED (new_ir_ptype)
				!= TYPE_UNSIGNED (old_ir_ptype)))
			  {
			    ipa_set_jf_unknown (dst);
			    continue;
			  }
		      }

		    if (operation == NOP_EXPR)
		      {
			bool agg_p;
			agg_p = dst_agg_p
			  && ipa_get_jf_pass_through_agg_preserved (src);
			ipa_set_jf_simple_pass_through (dst, formal_id, agg_p);
		      }
		    else if (TREE_CODE_CLASS (operation) == tcc_unary)
		      {
			tree op_t = ipa_get_jf_pass_through_op_type (src);
			ipa_set_jf_unary_pass_through (dst, formal_id, operation,
						       op_t);
		      }
		    else
		      {
			tree operand = ipa_get_jf_pass_through_operand (src);
			tree op_t = ipa_get_jf_pass_through_op_type (src);
			ipa_set_jf_arith_pass_through (dst, formal_id, operand,
						       operation, op_t);
		      }
		    break;
		  }
		case IPA_JF_ANCESTOR:
		  {
		    bool agg_p;
		    agg_p = dst_agg_p
		      && ipa_get_jf_ancestor_agg_preserved (src);
		    ipa_set_ancestor_jf (dst,
					 ipa_get_jf_ancestor_offset (src),
					 ipa_get_jf_ancestor_formal_id (src),
					 agg_p,
					 ipa_get_jf_ancestor_keep_null (src));
		    break;
		  }
		default:
		  gcc_unreachable ();
		}

	      if (src->m_vr && src->m_vr->known_p ())
		{
		  value_range svr (src->m_vr->type ());
		  if (!dst->m_vr || !dst->m_vr->known_p ())
		    ipa_set_jfunc_vr (dst, *src->m_vr);
		  else if (ipa_vr_operation_and_type_effects (svr, *src->m_vr,
							   NOP_EXPR,
							   dst->m_vr->type (),
							   src->m_vr->type ()))
		    {
		      value_range dvr;
		      dst->m_vr->get_vrange (dvr);
		      dvr.intersect (svr);
		      if (!dvr.undefined_p ())
			ipa_set_jfunc_vr (dst, dvr);
		    }
		}

	      if (src->agg.items
		  && (dst_agg_p || !src->agg.by_ref))
		{
		  /* Currently we do not produce clobber aggregate jump
		     functions, replace with merging when we do.  */
		  gcc_assert (!dst->agg.items);

		  dst->agg.by_ref = src->agg.by_ref;
		  dst->agg.items = vec_safe_copy (src->agg.items);
		}
	    }
	  else if (ipa_jf_pass_through_unknown_offset_p (dst)
		   && top
		   && (dst->value.pass_through.formal_id
		       < ipa_get_cs_argument_count (top)))
	    {
	      int dst_fid = dst->value.pass_through.formal_id;
	      src = ipa_get_ith_jump_func (top, dst_fid);
	      tree op_type = ipa_get_jf_pass_through_op_type (dst);

	      switch (src->type)
		{
		case IPA_JF_CONST:
		case IPA_JF_CONST_UNKNOWN_OFFSET:
		  {
		    tree cst = ipa_base_value_from_jfunc (new_inline_root_info,
							  src, op_type);
		    if (cst)
		      ipa_set_jf_constant_unknown_offset (dst, cst);
		    else
		      ipa_set_jf_unknown (dst);
		    break;
		  }
		case IPA_JF_PASS_THROUGH:
		  if (src->value.pass_through.operation == NOP_EXPR
		      || src->value.pass_through.operation == POINTER_PLUS_EXPR)
		    ipa_set_jf_arith_pass_through
		      (dst, ipa_get_jf_pass_through_formal_id (src),
		       NULL_TREE, POINTER_PLUS_EXPR, op_type);
		  else
		    ipa_set_jf_unknown (dst);
		  break;
		case IPA_JF_ANCESTOR:
		  ipa_set_jf_arith_pass_through
		    (dst, ipa_get_jf_ancestor_formal_id (src),
		     NULL_TREE, POINTER_PLUS_EXPR, op_type);
		  break;
		default:
		  ipa_set_jf_unknown (dst);
		  break;
		}
	    }
	  else
	    ipa_set_jf_unknown (dst);
	}
    }
}

/* If TARGET is an addr_expr of a function declaration, make it the
   (SPECULATIVE)destination of an indirect edge IE and return the edge.
   Otherwise, return NULL.  */

struct cgraph_edge *
ipa_make_edge_direct_to_target (struct cgraph_edge *ie, tree target,
				bool speculative)
{
  struct cgraph_node *callee;
  bool unreachable = false;

  if (TREE_CODE (target) == ADDR_EXPR)
    target = TREE_OPERAND (target, 0);
  if (TREE_CODE (target) != FUNCTION_DECL)
    {
      target = canonicalize_constructor_val (target, NULL);
      if (!target || TREE_CODE (target) != FUNCTION_DECL)
	{
	  cgraph_simple_indirect_info *sii
	    = dyn_cast <cgraph_simple_indirect_info *> (ie->indirect_info);
	  /* Member pointer call that goes through a VMT lookup.  */
	  if ((sii && sii->member_ptr)
	      /* Or if target is not an invariant expression and we do not
		 know if it will evaluate to function at runtime.
		 This can happen when folding through &VAR, where &VAR
		 is IP invariant, but VAR itself is not.

		 TODO: It seems that we may try to fold the expression and see
		 if VAR is readonly.  */
	      || !is_gimple_ip_invariant (target))
	    {
	      if (dump_enabled_p ())
		{
		  dump_printf_loc (MSG_OPTIMIZED_LOCATIONS, ie->call_stmt,
				   "discovered direct call non-invariant %s\n",
				   ie->caller->dump_name ());
		}
	      return NULL;
	    }


          if (dump_enabled_p ())
	    {
	      dump_printf_loc (MSG_OPTIMIZED_LOCATIONS, ie->call_stmt,
			       "discovered direct call to non-function in %s, "
			       "making it __builtin_unreachable\n",
			       ie->caller->dump_name ());
	    }

	  target = builtin_decl_unreachable ();
	  callee = cgraph_node::get_create (target);
	  unreachable = true;
	}
      else
	callee = cgraph_node::get (target);
    }
  else
    callee = cgraph_node::get (target);

  /* Because may-edges are not explicitly represented and vtable may be external,
     we may create the first reference to the object in the unit.  */
  if (!callee || callee->inlined_to)
    {

      /* We are better to ensure we can refer to it.
	 In the case of static functions we are out of luck, since we already
	 removed its body.  In the case of public functions we may or may
	 not introduce the reference.  */
      if (!canonicalize_constructor_val (target, NULL)
	  || !TREE_PUBLIC (target))
	{
	  if (dump_file)
	    fprintf (dump_file, "ipa-prop: Discovered call to a known target "
		     "(%s -> %s) but cannot refer to it.  Giving up.\n",
		     ie->caller->dump_name (),
		     ie->callee->dump_name ());
	  return NULL;
	}
      callee = cgraph_node::get_create (target);
    }

  /* If the edge is already speculated.  */
  if (speculative && ie->speculative)
    {
      if (dump_file)
	{
	  cgraph_edge *e2 = ie->speculative_call_for_target (callee);
	  if (!e2)
	    {
	      if (dump_file)
		fprintf (dump_file, "ipa-prop: Discovered call to a "
			 "speculative target (%s -> %s) but the call is "
			 "already speculated to different target.  "
			 "Giving up.\n",
			 ie->caller->dump_name (), callee->dump_name ());
	    }
	  else
	    {
	      if (dump_file)
		fprintf (dump_file,
			 "ipa-prop: Discovered call to a speculative target "
			 "(%s -> %s) this agree with previous speculation.\n",
			 ie->caller->dump_name (), callee->dump_name ());
	    }
	}
      return NULL;
    }

  if (!dbg_cnt (devirt))
    return NULL;

  ipa_check_create_node_params ();

  /* We cannot make edges to inline clones.  It is bug that someone removed
     the cgraph node too early.  */
  gcc_assert (!callee->inlined_to);

  if (dump_file && !unreachable)
    {
      fprintf (dump_file, "ipa-prop: Discovered %s call to a %s target "
	       "(%s -> %s), for stmt ",
	       is_a <cgraph_polymorphic_indirect_info *> (ie->indirect_info)
	       ? "a virtual" : "an indirect",
	       speculative ? "speculative" : "known",
	       ie->caller->dump_name (),
	       callee->dump_name ());
      if (ie->call_stmt)
	print_gimple_stmt (dump_file, ie->call_stmt, 2, TDF_SLIM);
      else
	fprintf (dump_file, "with uid %i\n", ie->lto_stmt_uid);
     }
  if (dump_enabled_p ())
    {
      dump_printf_loc (MSG_OPTIMIZED_LOCATIONS, ie->call_stmt,
		       "converting indirect call in %s to direct call to %s\n",
		       ie->caller->dump_name (), callee->dump_name ());
    }
  if (!speculative)
    {
      struct cgraph_edge *orig = ie;
      ie = cgraph_edge::make_direct (ie, callee);
      /* If we resolved speculative edge the cost is already up to date
	 for direct call (adjusted by inline_edge_duplication_hook).  */
      if (ie == orig)
	{
	  ipa_call_summary *es = ipa_call_summaries->get (ie);
	  es->call_stmt_size -= (eni_size_weights.indirect_call_cost
				 - eni_size_weights.call_cost);
	  es->call_stmt_time -= (eni_time_weights.indirect_call_cost
				 - eni_time_weights.call_cost);
	}
    }
  else
    {
      if (!callee->can_be_discarded_p ())
	{
	  cgraph_node *alias;
	  alias = dyn_cast<cgraph_node *> (callee->noninterposable_alias ());
	  if (alias)
	    callee = alias;
	}
      /* make_speculative will update ie's cost to direct call cost. */
      ie = ie->make_speculative
	     (callee, ie->count.apply_scale (8, 10));
    }

  return ie;
}

/* Attempt to locate an interprocedural constant at a given REQ_OFFSET in
   CONSTRUCTOR and return it.  Return NULL if the search fails for some
   reason.  */

static tree
find_constructor_constant_at_offset (tree constructor, HOST_WIDE_INT req_offset)
{
  tree type = TREE_TYPE (constructor);
  if (TREE_CODE (type) != ARRAY_TYPE
      && TREE_CODE (type) != RECORD_TYPE)
    return NULL;

  unsigned ix;
  tree index, val;
  FOR_EACH_CONSTRUCTOR_ELT (CONSTRUCTOR_ELTS (constructor), ix, index, val)
    {
      HOST_WIDE_INT elt_offset;
      if (TREE_CODE (type) == ARRAY_TYPE)
       {
         offset_int off;
         tree unit_size = TYPE_SIZE_UNIT (TREE_TYPE (type));
         gcc_assert (TREE_CODE (unit_size) == INTEGER_CST);

         if (index)
           {
	     if (TREE_CODE (index) == RANGE_EXPR)
	       off = wi::to_offset (TREE_OPERAND (index, 0));
	     else
	       off = wi::to_offset (index);
             if (TYPE_DOMAIN (type) && TYPE_MIN_VALUE (TYPE_DOMAIN (type)))
               {
                 tree low_bound = TYPE_MIN_VALUE (TYPE_DOMAIN (type));
                 gcc_assert (TREE_CODE (unit_size) == INTEGER_CST);
                 off = wi::sext (off - wi::to_offset (low_bound),
                                 TYPE_PRECISION (TREE_TYPE (index)));
               }
             off *= wi::to_offset (unit_size);
	     /* ???  Handle more than just the first index of a
	        RANGE_EXPR.  */
           }
         else
           off = wi::to_offset (unit_size) * ix;

         off = wi::lshift (off, LOG2_BITS_PER_UNIT);
         if (!wi::fits_shwi_p (off) || wi::neg_p (off))
           continue;
         elt_offset = off.to_shwi ();
       }
      else if (TREE_CODE (type) == RECORD_TYPE)
       {
         gcc_checking_assert (index && TREE_CODE (index) == FIELD_DECL);
         if (DECL_BIT_FIELD (index))
           continue;
         elt_offset = int_bit_position (index);
       }
      else
       gcc_unreachable ();

      if (elt_offset > req_offset)
	return NULL;

      if (TREE_CODE (val) == CONSTRUCTOR)
	return find_constructor_constant_at_offset (val,
						    req_offset - elt_offset);

      if (elt_offset == req_offset
	  && is_gimple_reg_type (TREE_TYPE (val))
	  && is_gimple_ip_invariant (val))
	return val;
    }
  return NULL;
}

/* Check whether SCALAR could be used to look up an aggregate interprocedural
   invariant from a static constructor and if so, return it.  Otherwise return
   NULL. */

tree
ipa_find_agg_cst_from_init (tree scalar, HOST_WIDE_INT offset, bool by_ref, tree type)
{
  if (!scalar || scalar == error_mark_node)
    return NULL_TREE;

  if (by_ref)
    {
      if (TREE_CODE (scalar) != ADDR_EXPR)
	return NULL_TREE;
      scalar = TREE_OPERAND (scalar, 0);
    }

  poly_int64 byte_offset = 0;
  scalar = get_addr_base_and_unit_offset (scalar, &byte_offset);
  if (!scalar)
    return NULL_TREE;

  if (!CONSTANT_CLASS_P (scalar)
      && TREE_CODE (scalar) != CONST_DECL
      && !(VAR_P (scalar) && TREE_READONLY (scalar)))
    return NULL_TREE;

  poly_offset_int bit_off
    = poly_offset_int (byte_offset) * BITS_PER_UNIT + offset;
  poly_int64 const_bit_off;
  if (!bit_off.to_shwi (&const_bit_off)
      || !const_bit_off.is_constant (&offset)
      || offset < 0)
    return NULL_TREE;

  if (type && is_gimple_reg_type (type))
    {
      if (!TYPE_SIZE (type) || !tree_fits_uhwi_p (TYPE_SIZE (type)))
	return NULL_TREE;
      unsigned HOST_WIDE_INT size = tree_to_uhwi (TYPE_SIZE (type));
      if (size == 0)
	return NULL_TREE;

      tree ctor = NULL_TREE;
      tree from_decl = NULL_TREE;
      if (VAR_P (scalar) || TREE_CODE (scalar) == CONST_DECL)
	{
	  ctor = ctor_for_folding (scalar);
	  if (ctor == error_mark_node)
	    return NULL_TREE;
	  from_decl = scalar;
	}
      else
	ctor = scalar;

      tree res = (ctor
		  ? fold_ctor_reference (type, ctor, offset, size, from_decl)
		  : build_zero_cst (type));
      if (res && is_gimple_ip_invariant (res))
	return res;
      return NULL_TREE;
    }

  if (VAR_P (scalar) || TREE_CODE (scalar) == CONST_DECL)
    {
      tree ctor = ctor_for_folding (scalar);
      if (!ctor || ctor == error_mark_node)
	return NULL_TREE;
      if (TREE_CODE (ctor) == CONSTRUCTOR)
	return find_constructor_constant_at_offset (ctor, offset);
      if (offset == 0
	  && is_gimple_reg_type (TREE_TYPE (ctor))
	  && is_gimple_ip_invariant (ctor))
	return ctor;
    }
  return NULL_TREE;
}

/* Retrieve value from AGG_JFUNC for the given OFFSET or return NULL if there
   is none.  BY_REF specifies whether the value has to be passed by reference
   or by value.  */

static tree
ipa_find_agg_cst_from_jfunc_items (struct ipa_agg_jump_function *agg_jfunc,
				   ipa_node_params *src_info,
				   cgraph_node *src_node,
				   HOST_WIDE_INT offset, bool by_ref)
{
  if (by_ref != agg_jfunc->by_ref)
    return NULL_TREE;

  for (const ipa_agg_jf_item &item : agg_jfunc->items)
    if (item.offset == offset)
      return ipa_agg_value_from_jfunc (src_info, src_node, &item);

  return NULL_TREE;
}

/* Remove a reference to SYMBOL from the list of references of a node given by
   reference description RDESC.  Return true if the reference has been
   successfully found and removed.  */

static bool
remove_described_reference (symtab_node *symbol, struct ipa_cst_ref_desc *rdesc)
{
  struct ipa_ref *to_del;
  struct cgraph_edge *origin;

  origin = rdesc->cs;
  if (!origin)
    return false;
  to_del = origin->caller->find_reference (symbol, origin->call_stmt,
					   origin->lto_stmt_uid, IPA_REF_ADDR);
  if (!to_del)
    return false;

  to_del->remove_reference ();
  if (dump_file)
    fprintf (dump_file, "ipa-prop: Removed a reference from %s to %s.\n",
	     origin->caller->dump_name (), symbol->dump_name ());
  return true;
}

/* If JFUNC has a reference description with refcount different from
   IPA_UNDESCRIBED_USE, return the reference description, otherwise return
   NULL.  JFUNC must be a constant jump function.  */

static struct ipa_cst_ref_desc *
jfunc_rdesc_usable (struct ipa_jump_func *jfunc)
{
  struct ipa_cst_ref_desc *rdesc = ipa_get_jf_constant_rdesc (jfunc);
  if (rdesc && rdesc->refcount != IPA_UNDESCRIBED_USE)
    return rdesc;
  else
    return NULL;
}

/* If the value of constant jump function JFUNC is an address of a function
   declaration, return the associated call graph node.  Otherwise return
   NULL.  */

static symtab_node *
symtab_node_for_jfunc (struct ipa_jump_func *jfunc)
{
  gcc_checking_assert (jfunc->type == IPA_JF_CONST);
  tree cst = ipa_get_jf_constant (jfunc);
  if (TREE_CODE (cst) != ADDR_EXPR
      || (TREE_CODE (TREE_OPERAND (cst, 0)) != FUNCTION_DECL
	  && TREE_CODE (TREE_OPERAND (cst, 0)) != VAR_DECL))
    return NULL;

  return symtab_node::get (TREE_OPERAND (cst, 0));
}


/* If JFUNC is a constant jump function with a usable rdesc, decrement its
   refcount and if it hits zero, remove reference to SYMBOL from the caller of
   the edge specified in the rdesc.  Return false if either the symbol or the
   reference could not be found, otherwise return true.  */

static bool
try_decrement_rdesc_refcount (struct ipa_jump_func *jfunc)
{
  struct ipa_cst_ref_desc *rdesc;
  if (jfunc->type == IPA_JF_CONST
      && (rdesc = jfunc_rdesc_usable (jfunc))
      && --rdesc->refcount == 0)
    {
      symtab_node *symbol = symtab_node_for_jfunc (jfunc);
      if (!symbol)
	return false;

      return remove_described_reference (symbol, rdesc);
    }
  return true;
}

/* Try to find a destination for indirect edge IE that corresponds to a simple
   call or a call of a member function pointer and where the destination is a
   pointer formal parameter described by jump function JFUNC.  TARGET_TYPE is
   the type of the parameter to which the result of JFUNC is passed.  If it can
   be determined, return the newly direct edge, otherwise return NULL.
   NEW_ROOT and NEW_ROOT_INFO is the node and its info that JFUNC lattices are
   relative to.  */

static struct cgraph_edge *
try_make_edge_direct_simple_call (struct cgraph_edge *ie,
				  struct ipa_jump_func *jfunc, tree target_type,
				  struct cgraph_node *new_root,
				  class ipa_node_params *new_root_info)
{
  tree target = NULL_TREE;
  cgraph_simple_indirect_info *sii
    = as_a <cgraph_simple_indirect_info *> (ie->indirect_info);
  bool agg_contents = sii->agg_contents;
  tree scalar = ipa_value_from_jfunc (new_root_info, jfunc, target_type);
  if (agg_contents)
    {
      if (scalar)
	target = ipa_find_agg_cst_from_init (scalar, sii->offset, sii->by_ref);
      if (!target
	  && (sii->guaranteed_unmodified
	      || (sii->by_ref && ipa_points_to_readonly_memory_p (scalar))))
	target = ipa_find_agg_cst_from_jfunc_items (&jfunc->agg, new_root_info,
						    new_root, sii->offset,
						    sii->by_ref);
      if (!target && !jfunc->agg.items && new_root_info)
	{
	  if (jfunc->type == IPA_JF_PASS_THROUGH
	      && ipa_get_jf_pass_through_operation (jfunc) == NOP_EXPR)
	    {
	      int src_idx = ipa_get_jf_pass_through_formal_id (jfunc);
	      bool maybe_modified
		= (!sii->guaranteed_unmodified
		   || (sii->by_ref
		       && !ipa_get_jf_pass_through_agg_preserved (jfunc)));
	      target = ipa_agg_value_for_param (new_root_info, new_root,
						src_idx, sii->offset,
						sii->by_ref, maybe_modified);
	    }
	  else if (jfunc->type == IPA_JF_ANCESTOR && sii->by_ref)
	    {
	      offset_int src_off
		= offset_int (sii->offset) + ipa_get_jf_ancestor_offset (jfunc);
	      if (wi::fits_shwi_p (src_off))
		{
		  int src_idx = ipa_get_jf_ancestor_formal_id (jfunc);
		  bool maybe_modified
		    = (!sii->guaranteed_unmodified
		       || !ipa_get_jf_ancestor_agg_preserved (jfunc));
		  target = ipa_agg_value_for_param (new_root_info, new_root,
						    src_idx,
						    src_off.to_shwi (),
						    true, maybe_modified);
		}
	    }
	  /* Do not pass undersized or non-function aggregate constants to
	     ipa_make_edge_direct_to_target, which would redirect the call
	     to __builtin_unreachable.  */
	  if (target
	      && !(TREE_CODE (target) == ADDR_EXPR
		   && TREE_CODE (TREE_OPERAND (target, 0)) == FUNCTION_DECL))
	    target = NULL_TREE;
	}
    }
  else
    target = scalar;
  if (!target)
    return NULL;
  cgraph_edge *cs = ipa_make_edge_direct_to_target (ie, target);

  if (cs && !agg_contents)
    {
      bool ok;
      gcc_checking_assert (cs->callee
			   && (cs != ie
			       || jfunc->type != IPA_JF_CONST
			       || !symtab_node_for_jfunc (jfunc)
			       || cs->callee == symtab_node_for_jfunc (jfunc)));
      ok = try_decrement_rdesc_refcount (jfunc);
      gcc_checking_assert (ok);
    }

  return cs;
}

/* Return the target to be used in cases of impossible devirtualization.  IE
   and target (the latter can be NULL) are dumped when dumping is enabled.  */

tree
ipa_impossible_devirt_target (struct cgraph_edge *ie, tree target)
{
  if (dump_file)
    {
      if (target)
	fprintf (dump_file,
		 "Type inconsistent devirtualization: %s->%s\n",
		 ie->caller->dump_name (),
		 IDENTIFIER_POINTER (DECL_ASSEMBLER_NAME (target)));
      else
	fprintf (dump_file,
		 "No devirtualization target in %s\n",
		 ie->caller->dump_name ());
    }
  tree new_target = builtin_decl_unreachable ();
  cgraph_node::get_create (new_target);
  return new_target;
}

/* Try to find a destination for indirect edge IE that corresponds to a virtual
   call based on a formal parameter which is described by jump function JFUNC
   and if it can be determined, make it direct and return the direct edge.
   Otherwise, return NULL.  CTX describes the polymorphic context that the
   parameter the call is based on brings along with it.  NEW_ROOT and
   NEW_ROOT_INFO is the node and its info that JFUNC lattices are relative
   to.  */

static struct cgraph_edge *
try_make_edge_direct_virtual_call (struct cgraph_edge *ie,
				   struct ipa_jump_func *jfunc,
				   class ipa_polymorphic_call_context ctx,
				   struct cgraph_node *new_root,
				   class ipa_node_params *new_root_info)
{
  tree target = NULL;
  bool speculative = false;

  if (!opt_for_fn (ie->caller->decl, flag_devirtualize))
    return NULL;
  cgraph_polymorphic_indirect_info *pii
    = as_a <cgraph_polymorphic_indirect_info *> (ie->indirect_info);
  if (!pii->usable_p ())
    return nullptr;

  /* Try to do lookup via known virtual table pointer value.  */
  if (!pii->vptr_changed
      || opt_for_fn (ie->caller->decl, flag_devirtualize_speculatively))
    {
      tree vtable;
      unsigned HOST_WIDE_INT offset;
      tree t = NULL_TREE;
      if (jfunc->type == IPA_JF_CONST)
	t = ipa_find_agg_cst_from_init (ipa_get_jf_constant (jfunc),
					pii->offset, true);
      if (!t)
	t = ipa_find_agg_cst_from_jfunc_items (&jfunc->agg, new_root_info,
					       new_root, pii->offset, true);
      if (t && vtable_pointer_value_to_vtable (t, &vtable, &offset))
	{
	  bool can_refer;
	  t = gimple_get_virt_method_for_vtable (pii->otr_token, vtable, offset,
						 &can_refer);
	  if (can_refer)
	    {
	      if (!t
		  || fndecl_built_in_p (t, BUILT_IN_UNREACHABLE,
					   BUILT_IN_UNREACHABLE_TRAP)
		  || !possible_polymorphic_call_target_p
		       (ie, cgraph_node::get (t)))
		{
		  /* Do not speculate builtin_unreachable, it is stupid!  */
		  if (!pii->vptr_changed)
		    target = ipa_impossible_devirt_target (ie, target);
		  else
		    target = NULL;
		}
	      else
		{
		  target = t;
		  speculative = pii->vptr_changed;
		}
	    }
	}
    }

  ipa_polymorphic_call_context ie_context (ie);
  vec <cgraph_node *>targets;
  bool final;

  ctx.offset_by (pii->offset);
  if (pii->vptr_changed)
    ctx.possible_dynamic_type_change (ie->in_polymorphic_cdtor,
				      pii->otr_type);
  ctx.combine_with (ie_context, pii->otr_type);
  bool complete_hierarchy_p
    = ((flag_wpa || flag_whole_program)
       && opt_for_fn (ie->caller->decl, flag_complete_class_hierarchy));
  targets = possible_polymorphic_call_targets (pii->otr_type, pii->otr_token,
					       ctx, complete_hierarchy_p,
					       &final);
  if (final && targets.length () <= 1)
    {
      speculative = false;
      if (targets.length () == 1)
	target = targets[0]->decl;
      else
	target = ipa_impossible_devirt_target (ie, NULL_TREE);
    }
  else if (!target && opt_for_fn (ie->caller->decl,
				  flag_devirtualize_speculatively)
	   && !ie->speculative && ie->maybe_hot_p ())
    {
      cgraph_node *n;
      n = try_speculative_devirtualization (pii->otr_type, pii->otr_token,
					    pii->context, complete_hierarchy_p);
      if (n)
	{
	  target = n->decl;
	  speculative = true;
	}
    }

  if (target)
    {
      if (!possible_polymorphic_call_target_p
	  (ie, cgraph_node::get_create (target)))
	{
	  if (speculative)
	    return NULL;
	  target = ipa_impossible_devirt_target (ie, target);
	}
      return ipa_make_edge_direct_to_target (ie, target, speculative);
    }
  else
    return NULL;
}

/* Update the param called notes associated with NODE when CS is being inlined,
   assuming NODE is (potentially indirectly) inlined into CS->callee.
   Moreover, if the callee is discovered to be constant, create a new cgraph
   edge for it.  Newly discovered indirect edges will be added to *NEW_EDGES,
   unless NEW_EDGES is NULL.  Return true iff a new edge(s) were created.  */

static bool
update_indirect_edges_after_inlining (struct cgraph_edge *cs,
				      struct cgraph_node *node,
				      vec<cgraph_edge *> *new_edges)
{
  bool res = false;

  ipa_check_create_edge_args ();
  class ipa_edge_args *top = ipa_edge_args_sum->get (cs);
  cgraph_node *new_root
    = cs->caller->inlined_to ? cs->caller->inlined_to : cs->caller;
  ipa_node_params *new_root_info = ipa_node_params_sum->get (new_root);
  ipa_node_params *inlined_node_info
    = ipa_node_params_sum->get (cs->callee->function_symbol ());

  cgraph_edge *next_ie;
  for (cgraph_edge *ie = node->indirect_calls; ie; ie = next_ie)
    {
      next_ie = ie->next_callee;

      if (!top
	  || ie->indirect_info->param_index < 0
	  || ie->indirect_info->param_index >= ipa_get_cs_argument_count (top))
	{
	  ie->indirect_info->param_index = -1;
	  continue;
	}

      int param_index = ie->indirect_info->param_index;
      cgraph_polymorphic_indirect_info *pii
	= dyn_cast <cgraph_polymorphic_indirect_info *> (ie->indirect_info);
      cgraph_simple_indirect_info *sii
	= dyn_cast <cgraph_simple_indirect_info *> (ie->indirect_info);
      struct ipa_jump_func *jfunc = ipa_get_ith_jump_func (top, param_index);

      auto_vec<cgraph_node *, 4> spec_targets;
      if (ie->speculative)
	for (cgraph_edge *direct = ie->first_speculative_call_target ();
	     direct;
	     direct = direct->next_speculative_call_target ())
	  spec_targets.safe_push (direct->callee);

      cgraph_edge *new_direct_edge;
      if (!opt_for_fn (node->decl, flag_indirect_inlining))
	new_direct_edge = NULL;
      else if (pii)
	{
          ipa_polymorphic_call_context ctx;
	  ctx = ipa_context_from_jfunc (new_root_info, cs, param_index, jfunc);
	  new_direct_edge = try_make_edge_direct_virtual_call (ie, jfunc, ctx,
							       new_root,
							       new_root_info);
	}
      else if (sii)
	{
	  tree target_type =  ipa_get_type (inlined_node_info, param_index);
	  new_direct_edge = try_make_edge_direct_simple_call (ie, jfunc,
							      target_type,
							      new_root,
							      new_root_info);
	}
      else
	gcc_unreachable ();

      /* If speculation was removed, then we need to do nothing.  */
      if (new_direct_edge && new_direct_edge != ie
	  && spec_targets.contains (new_direct_edge->callee))
	{
	  new_direct_edge->indirect_inlining_edge = 1;
	  res = true;
	  if (!new_direct_edge->speculative)
	    continue;
	}
      else if (new_direct_edge)
	{
	  new_direct_edge->indirect_inlining_edge = 1;
	  if (new_edges)
	    {
	      new_edges->safe_push (new_direct_edge);
	      res = true;
	    }
	  /* If speculative edge was introduced we still need to update
	     call info of the indirect edge.  */
	  if (!new_direct_edge->speculative)
	    continue;
	}
      if (jfunc->type == IPA_JF_PASS_THROUGH
          && ipa_get_jf_pass_through_operation (jfunc) == NOP_EXPR)
	{
	  if (!pii
	      && sii->agg_contents
	      && !sii->by_ref
	      && !ipa_get_jf_pass_through_agg_preserved (jfunc))
	    ie->indirect_info->param_index = -1;
	  else
	    {
	      param_index = ipa_get_jf_pass_through_formal_id (jfunc);
	      ie->indirect_info->param_index = param_index;
	      ipa_set_param_used_by_indirect_call (new_root_info, param_index,
						   true);
	      if (pii)
		{
		  if (!ipa_get_jf_pass_through_type_preserved (jfunc))
		    pii->vptr_changed = true;
		  ipa_set_param_used_by_polymorphic_call (new_root_info,
							  param_index, true);
		}
	      else if (sii->agg_contents
		       && !ipa_get_jf_pass_through_agg_preserved (jfunc))
		sii->guaranteed_unmodified = false;
	    }
	}
      else if (jfunc->type == IPA_JF_ANCESTOR)
	{
	  if (!pii
	      && sii->agg_contents
	      && !sii->by_ref
	      && !ipa_get_jf_ancestor_agg_preserved (jfunc))
	    ie->indirect_info->param_index = -1;
	  else
	    {
	      param_index = ipa_get_jf_ancestor_formal_id (jfunc);
	      ie->indirect_info->param_index = param_index;
	      ipa_set_param_used_by_indirect_call (new_root_info, param_index,
						   true);
	      if (pii)
		{
		  pii->offset += ipa_get_jf_ancestor_offset (jfunc);
		  if (!ipa_get_jf_ancestor_type_preserved (jfunc))
		    pii->vptr_changed = true;
		  ipa_set_param_used_by_polymorphic_call (new_root_info,
							  param_index, true);
		}
	      else
		{
		  sii->offset += ipa_get_jf_ancestor_offset (jfunc);
		  if (sii->agg_contents
		      && !ipa_get_jf_ancestor_agg_preserved (jfunc))
		    sii->guaranteed_unmodified = false;
		}
	    }
	}
      else
	/* Either we can find a destination for this edge now or never. */
	ie->indirect_info->param_index = -1;
    }

  return res;
}

/* Recursively traverse subtree of NODE (including node) made of inlined
   cgraph_edges when CS has been inlined and invoke
   update_indirect_edges_after_inlining on all nodes and
   update_jump_functions_after_inlining on all non-inlined edges that lead out
   of this subtree.  Newly discovered indirect edges will be added to
   *NEW_EDGES, unless NEW_EDGES is NULL.  Return true iff a new edge(s) were
   created.  */

static bool
propagate_info_to_inlined_callees (struct cgraph_edge *cs,
				   struct cgraph_node *node,
				   vec<cgraph_edge *> *new_edges)
{
  struct cgraph_edge *e;
  bool res;

  res = update_indirect_edges_after_inlining (cs, node, new_edges);

  for (e = node->callees; e; e = e->next_callee)
    if (!e->inline_failed)
      res |= propagate_info_to_inlined_callees (cs, e->callee, new_edges);
    else
      update_jump_functions_after_inlining (cs, e);
  for (e = node->indirect_calls; e; e = e->next_callee)
    update_jump_functions_after_inlining (cs, e);

  return res;
}

/* Combine two controlled uses counts as done during inlining.  */

static int
combine_controlled_uses_counters (int c, int d)
{
  if (c == IPA_UNDESCRIBED_USE || d == IPA_UNDESCRIBED_USE)
    return IPA_UNDESCRIBED_USE;
  else
    return c + d - 1;
}

/* Propagate number of controlled users from CS->callee to the new root of the
   tree of inlined nodes.  */

static void
propagate_controlled_uses (struct cgraph_edge *cs)
{
  ipa_edge_args *args = ipa_edge_args_sum->get (cs);
  if (!args)
    return;
  struct cgraph_node *new_root = cs->caller->inlined_to
    ? cs->caller->inlined_to : cs->caller;
  ipa_node_params *new_root_info = ipa_node_params_sum->get (new_root);
  ipa_node_params *old_root_info = ipa_node_params_sum->get (cs->callee);
  int count, i;

  if (!old_root_info)
    return;

  count = MIN (ipa_get_cs_argument_count (args),
	       ipa_get_param_count (old_root_info));
  for (i = 0; i < count; i++)
    {
      struct ipa_jump_func *jf = ipa_get_ith_jump_func (args, i);
      struct ipa_cst_ref_desc *rdesc;

      if (jf->type == IPA_JF_PASS_THROUGH
	  && !ipa_get_jf_pass_through_refdesc_decremented (jf))
	{
	  int src_idx, c, d;
	  src_idx = ipa_get_jf_pass_through_formal_id (jf);
	  c = ipa_get_controlled_uses (new_root_info, src_idx);
	  d = ipa_get_controlled_uses (old_root_info, i);

	  gcc_checking_assert (ipa_get_jf_pass_through_operation (jf)
			       == NOP_EXPR || c == IPA_UNDESCRIBED_USE);
	  c = combine_controlled_uses_counters (c, d);
	  ipa_set_controlled_uses (new_root_info, src_idx, c);
	  bool lderef = true;
	  if (c != IPA_UNDESCRIBED_USE)
	    {
	      lderef = (ipa_get_param_load_dereferenced (new_root_info, src_idx)
			|| ipa_get_param_load_dereferenced (old_root_info, i));
	      ipa_set_param_load_dereferenced (new_root_info, src_idx, lderef);
	    }

	  if (c == 0 && !lderef && new_root_info->ipcp_orig_node)
	    {
	      struct cgraph_node *n;
	      struct ipa_ref *ref;
	      tree t = new_root_info->known_csts[src_idx];

	      if (t && TREE_CODE (t) == ADDR_EXPR
		  && TREE_CODE (TREE_OPERAND (t, 0)) == FUNCTION_DECL
		  && (n = cgraph_node::get (TREE_OPERAND (t, 0)))
		  && (ref = new_root->find_reference (n, NULL, 0,
						      IPA_REF_ADDR)))
		{
		  if (dump_file)
		    fprintf (dump_file, "ipa-prop: Removing cloning-created "
			     "reference from %s to %s.\n",
			     new_root->dump_name (),
			     n->dump_name ());
		  ref->remove_reference ();
		}
	    }
	}
      else if (jf->type == IPA_JF_CONST
	       && (rdesc = jfunc_rdesc_usable (jf)))
	{
	  int d = ipa_get_controlled_uses (old_root_info, i);
	  int c = rdesc->refcount;
	  tree cst = ipa_get_jf_constant (jf);
	  rdesc->refcount = combine_controlled_uses_counters (c, d);
	  if (rdesc->refcount != IPA_UNDESCRIBED_USE
	      && ipa_get_param_load_dereferenced (old_root_info, i)
	      && TREE_CODE (cst) == ADDR_EXPR
	      && VAR_P (TREE_OPERAND (cst, 0)))
	    {
	      symtab_node *n = symtab_node::get (TREE_OPERAND (cst, 0));
	      new_root->create_reference (n, IPA_REF_LOAD, NULL);
	      if (dump_file)
		fprintf (dump_file, "ipa-prop: Address IPA constant will reach "
			 "a load so adding LOAD reference from %s to %s.\n",
			 new_root->dump_name (), n->dump_name ());
	    }
	  if (rdesc->refcount == 0)
	    {
	      gcc_checking_assert (TREE_CODE (cst) == ADDR_EXPR
				   && ((TREE_CODE (TREE_OPERAND (cst, 0))
					== FUNCTION_DECL)
				       || VAR_P (TREE_OPERAND (cst, 0))));

	      symtab_node *n = symtab_node::get (TREE_OPERAND (cst, 0));
	      if (n)
		{
		  remove_described_reference (n, rdesc);
		  cgraph_node *clone = cs->caller;
		  while (clone->inlined_to
			 && clone->ipcp_clone
			 && clone != rdesc->cs->caller)
		    {
		      struct ipa_ref *ref;
		      ref = clone->find_reference (n, NULL, 0, IPA_REF_ADDR);
		      if (ref)
			{
			  if (dump_file)
			    fprintf (dump_file, "ipa-prop: Removing "
				     "cloning-created reference "
				     "from %s to %s.\n",
				     clone->dump_name (),
				     n->dump_name ());
			  ref->remove_reference ();
			}
		      clone = clone->callers->caller;
		    }
		}
	    }
	}
    }

  for (i = ipa_get_param_count (old_root_info);
       i < ipa_get_cs_argument_count (args);
       i++)
    {
      struct ipa_jump_func *jf = ipa_get_ith_jump_func (args, i);

      if (jf->type == IPA_JF_CONST)
	{
	  struct ipa_cst_ref_desc *rdesc = jfunc_rdesc_usable (jf);
	  if (rdesc)
	    rdesc->refcount = IPA_UNDESCRIBED_USE;
	}
      else if (jf->type == IPA_JF_PASS_THROUGH)
	ipa_set_controlled_uses (new_root_info,
				 jf->value.pass_through.formal_id,
				 IPA_UNDESCRIBED_USE);
    }
}

/* Update jump functions and call note functions on inlining the call site CS.
   CS is expected to lead to a node already cloned by
   cgraph_clone_inline_nodes.  Newly discovered indirect edges will be added to
   *NEW_EDGES, unless NEW_EDGES is NULL.  Return true iff a new edge(s) were +
   created.  */

bool
ipa_propagate_indirect_call_infos (struct cgraph_edge *cs,
				   vec<cgraph_edge *> *new_edges)
{
  bool changed;
  /* Do nothing if the preparation phase has not been carried out yet
     (i.e. during early inlining).  */
  if (!ipa_node_params_sum)
    return false;
  gcc_assert (ipa_edge_args_sum);

  propagate_controlled_uses (cs);
  changed = propagate_info_to_inlined_callees (cs, cs->callee, new_edges);
  ipa_node_params_sum->remove (cs->callee);

  ipa_edge_args *args = ipa_edge_args_sum->get (cs);
  if (args)
    {
      bool ok = true;
      if (args->jump_functions)
	{
	  struct ipa_jump_func *jf;
	  int i;
	  FOR_EACH_VEC_ELT (*args->jump_functions, i, jf)
	    if (jf->type == IPA_JF_CONST
		&& ipa_get_jf_constant_rdesc (jf))
	      {
		ok = false;
		break;
	      }
	}
      if (ok)
        ipa_edge_args_sum->remove (cs);
    }
  if (ipcp_transformation_sum)
    ipcp_transformation_sum->remove (cs->callee);

  return changed;
}

/* Ensure that array of edge arguments infos is big enough to accommodate a
   structure for all edges and reallocates it if not.  Also, allocate
   associated hash tables is they do not already exist.  */

void
ipa_check_create_edge_args (void)
{
  if (!ipa_edge_args_sum)
    ipa_edge_args_sum
      = (new (ggc_alloc_no_dtor<ipa_edge_args_sum_t> ())
	 ipa_edge_args_sum_t (symtab, true));
  if (!ipa_vr_hash_table)
    ipa_vr_hash_table = hash_table<ipa_vr_ggc_hash_traits>::create_ggc (37);
}

/* Free all ipa_edge structures.  */

void
ipa_free_all_edge_args (void)
{
  if (!ipa_edge_args_sum)
    return;

  ggc_delete (ipa_edge_args_sum);
  ipa_edge_args_sum = NULL;
}

/* Free all ipa_node_params structures.  */

void
ipa_free_all_node_params (void)
{
  if (ipa_node_params_sum)
    ggc_delete (ipa_node_params_sum);
  ipa_node_params_sum = NULL;
}

/* Initialize IPA CP transformation summary and also allocate any necessary hash
   tables if they do not already exist.  */

void
ipcp_transformation_initialize (void)
{
  if (!ipa_vr_hash_table)
    ipa_vr_hash_table = hash_table<ipa_vr_ggc_hash_traits>::create_ggc (37);
  if (ipcp_transformation_sum == NULL)
    {
      ipcp_transformation_sum = ipcp_transformation_t::create_ggc (symtab);
      ipcp_transformation_sum->disable_insertion_hook ();
    }
}

/* Release the IPA CP transformation summary.  */

void
ipcp_free_transformation_sum (void)
{
  if (!ipcp_transformation_sum)
    return;

  ipcp_transformation_sum->~function_summary<ipcp_transformation *> ();
  ggc_free (ipcp_transformation_sum);
  ipcp_transformation_sum = NULL;
}

/* Set the aggregate replacements of NODE to be AGGVALS.  */

void
ipa_set_node_agg_value_chain (struct cgraph_node *node,
			      vec<ipa_argagg_value, va_gc> *aggs)
{
  ipcp_transformation_initialize ();
  ipcp_transformation *s = ipcp_transformation_sum->get_create (node);
  s->m_agg_values = aggs;
}

/* Hook that is called by cgraph.cc when an edge is removed.  Adjust reference
   count data structures accordingly.  */

void
ipa_edge_args_sum_t::remove (cgraph_edge *cs, ipa_edge_args *args)
{
  if (args->jump_functions)
    {
      struct ipa_jump_func *jf;
      int i;
      FOR_EACH_VEC_ELT (*args->jump_functions, i, jf)
	{
	  struct ipa_cst_ref_desc *rdesc;
	  try_decrement_rdesc_refcount (jf);
	  if (jf->type == IPA_JF_CONST
	      && (rdesc = ipa_get_jf_constant_rdesc (jf))
	      && rdesc->cs == cs)
	    rdesc->cs = NULL;
	}
    }
}

/* Copy information from SRC_JF to DST_JF which correstpond to call graph edges
   SRC and DST.  */

static void
ipa_duplicate_jump_function (cgraph_edge *src, cgraph_edge *dst,
			     ipa_jump_func *src_jf, ipa_jump_func *dst_jf)
{
  dst_jf->agg.items = vec_safe_copy (src_jf->agg.items);
  dst_jf->agg.by_ref = src_jf->agg.by_ref;

  /* We can avoid calling ipa_set_jfunc_vr since it would only look up the
     place in the hash_table where the source m_vr resides.  */
  dst_jf->m_vr = src_jf->m_vr;

  if (src_jf->type == IPA_JF_CONST)
    {
      ipa_set_jf_cst_copy (dst_jf, src_jf);
      struct ipa_cst_ref_desc *src_rdesc = jfunc_rdesc_usable (src_jf);

      if (!src_rdesc)
	dst_jf->value.constant.rdesc = NULL;
      else if (src->caller == dst->caller)
	{
	  /* Creation of a speculative edge.  If the source edge is the one
	     grabbing a reference, we must create a new (duplicate)
	     reference description.  Otherwise they refer to the same
	     description corresponding to a reference taken in a function
	     src->caller is inlined to.  In that case we just must
	     increment the refcount.  */
	  if (src_rdesc->cs == src)
	    {
	      symtab_node *n = symtab_node_for_jfunc (src_jf);
	      gcc_checking_assert (n);
	      ipa_ref *ref
		= src->caller->find_reference (n, src->call_stmt,
					       src->lto_stmt_uid,
					       IPA_REF_ADDR);
	      gcc_checking_assert (ref);
	      dst->caller->clone_reference (ref, ref->stmt);

	      ipa_cst_ref_desc *dst_rdesc = ipa_refdesc_pool.allocate ();
	      dst_rdesc->cs = dst;
	      dst_rdesc->refcount = src_rdesc->refcount;
	      dst_rdesc->next_duplicate = NULL;
	      dst_jf->value.constant.rdesc = dst_rdesc;
	    }
	  else
	    {
	      src_rdesc->refcount++;
	      dst_jf->value.constant.rdesc = src_rdesc;
	    }
	}
      else if (src_rdesc->cs == src)
	{
	  struct ipa_cst_ref_desc *dst_rdesc = ipa_refdesc_pool.allocate ();
	  dst_rdesc->cs = dst;
	  dst_rdesc->refcount = src_rdesc->refcount;
	  dst_rdesc->next_duplicate = src_rdesc->next_duplicate;
	  src_rdesc->next_duplicate = dst_rdesc;
	  dst_jf->value.constant.rdesc = dst_rdesc;
	}
      else
	{
	  struct ipa_cst_ref_desc *dst_rdesc;
	  /* This can happen during inlining, when a JFUNC can refer to a
	     reference taken in a function up in the tree of inline clones.
	     We need to find the duplicate that refers to our tree of
	     inline clones.  */

	  gcc_assert (dst->caller->inlined_to);
	  for (dst_rdesc = src_rdesc->next_duplicate;
	       dst_rdesc;
	       dst_rdesc = dst_rdesc->next_duplicate)
	    {
	      struct cgraph_node *top;
	      top = dst_rdesc->cs->caller->inlined_to
		? dst_rdesc->cs->caller->inlined_to
		: dst_rdesc->cs->caller;
	      if (dst->caller->inlined_to == top)
		break;
	    }
	  gcc_assert (dst_rdesc);
	  dst_jf->value.constant.rdesc = dst_rdesc;
	}
    }
  else if (src_jf->type == IPA_JF_CONST_UNKNOWN_OFFSET)
    ipa_set_jf_constant_unknown_offset (dst_jf,
					src_jf->value.constant_unknown_offset);
  else if (src_jf->type == IPA_JF_PASS_THROUGH)
    {
      dst_jf->type = IPA_JF_PASS_THROUGH;
      dst_jf->value.pass_through = src_jf->value.pass_through;
      if (src->caller == dst->caller)
	{
	  struct cgraph_node *inline_root = dst->caller->inlined_to
	    ? dst->caller->inlined_to : dst->caller;
	  ipa_node_params *root_info = ipa_node_params_sum->get (inline_root);
	  int idx = ipa_get_jf_pass_through_formal_id (dst_jf);

	  int c = ipa_get_controlled_uses (root_info, idx);
	  if (c != IPA_UNDESCRIBED_USE)
	    {
	      c++;
	      ipa_set_controlled_uses (root_info, idx, c);
	    }
	}
    }
  else if (src_jf->type == IPA_JF_ANCESTOR)
    {
      dst_jf->type = IPA_JF_ANCESTOR;
      dst_jf->value.ancestor = src_jf->value.ancestor;
    }
  else
    gcc_assert (src_jf->type == IPA_JF_UNKNOWN);
}

/* Method invoked when an edge is duplicated.  Copy ipa_edge_args and adjust
   reference count data structures accordingly.  */

void
ipa_edge_args_sum_t::duplicate (cgraph_edge *src, cgraph_edge *dst,
				ipa_edge_args *old_args, ipa_edge_args *new_args)
{
  unsigned int i;

  if (old_args->polymorphic_call_contexts)
    new_args->polymorphic_call_contexts
      = vec_safe_copy (old_args->polymorphic_call_contexts);

  if (!vec_safe_length (old_args->jump_functions))
    {
      new_args->jump_functions = NULL;
      return;
    }

  if (src->has_callback && dst->callback)
    {
      gcc_assert (src->caller == dst->caller);
      tree attr = callback_fetch_attr_by_edge (dst, src);
      unsigned arg_count = callback_num_args (attr);
      vec_safe_grow_cleared (new_args->jump_functions, arg_count, true);
      /* Duplication of jump functions is handled separately for callback
	 pairs.  */
      return;
    }

  vec_safe_grow_cleared (new_args->jump_functions,
			 old_args->jump_functions->length (), true);

  for (i = 0; i < vec_safe_length (old_args->jump_functions); i++)
    {
      struct ipa_jump_func *src_jf = ipa_get_ith_jump_func (old_args, i);
      struct ipa_jump_func *dst_jf = ipa_get_ith_jump_func (new_args, i);

      ipa_duplicate_jump_function (src, dst, src_jf, dst_jf);
    }
}

/* Analyze newly added function into callgraph.  */

static void
ipa_add_new_function (cgraph_node *node, void *data ATTRIBUTE_UNUSED)
{
  if (node->has_gimple_body_p ())
    ipa_analyze_node (node);
}

/* Hook that is called by summary when a node is duplicated.  */

void
ipa_node_params_t::duplicate(cgraph_node *, cgraph_node *,
			     ipa_node_params *old_info,
			     ipa_node_params *new_info)
{
  new_info->descriptors = vec_safe_copy (old_info->descriptors);
  gcc_assert (new_info->lattices.is_empty ());
  new_info->ipcp_orig_node = old_info->ipcp_orig_node;
  new_info->is_all_contexts_clone = old_info->is_all_contexts_clone;
  new_info->known_csts = old_info->known_csts.copy ();
  new_info->known_contexts = old_info->known_contexts.copy ();

  new_info->analysis_done = old_info->analysis_done;
  new_info->node_enqueued = old_info->node_enqueued;
  new_info->versionable = old_info->versionable;
}

/* Duplication of ipcp transformation summaries.  */

void
ipcp_transformation_t::duplicate(cgraph_node *, cgraph_node *dst,
			         ipcp_transformation *src_trans,
			         ipcp_transformation *dst_trans)
{
  /* Avoid redundant work of duplicating vectors we will never use.  */
  if (dst->inlined_to)
    return;
  dst_trans->m_agg_values = vec_safe_copy (src_trans->m_agg_values);
  dst_trans->m_vr = vec_safe_copy (src_trans->m_vr);
}

/* Register our cgraph hooks if they are not already there.  */

void
ipa_register_cgraph_hooks (void)
{
  ipa_check_create_node_params ();
  ipa_check_create_edge_args ();
  callback_info_sum_t::check_create_info_sum ();

  function_insertion_hook_holder =
      symtab->add_cgraph_insertion_hook (&ipa_add_new_function, NULL);
}

/* Unregister our cgraph hooks if they are not already there.  */

static void
ipa_unregister_cgraph_hooks (void)
{
  if (function_insertion_hook_holder)
    symtab->remove_cgraph_insertion_hook (function_insertion_hook_holder);
  function_insertion_hook_holder = NULL;
}

/* Free all ipa_node_params and all ipa_edge_args structures if they are no
   longer needed after ipa-cp.  */

void
ipa_free_all_structures_after_ipa_cp (void)
{
  if (!optimize && !in_lto_p)
    {
      ipa_free_all_edge_args ();
      ipa_free_all_node_params ();
      ipcp_sources_pool.release ();
      ipcp_cst_values_pool.release ();
      vec_free (ipcp_cst_values_gc_roots);
      ipcp_poly_ctx_values_pool.release ();
      ipcp_agg_lattice_pool.release ();
      ipa_unregister_cgraph_hooks ();
      ipa_refdesc_pool.release ();
    }
}

/* Free all ipa_node_params and all ipa_edge_args structures if they are no
   longer needed after indirect inlining.  */

void
ipa_free_all_structures_after_iinln (void)
{
  ipa_free_all_edge_args ();
  ipa_free_all_node_params ();
  ipa_unregister_cgraph_hooks ();
  ipcp_sources_pool.release ();
  ipcp_cst_values_pool.release ();
  vec_free (ipcp_cst_values_gc_roots);
  ipcp_poly_ctx_values_pool.release ();
  ipcp_agg_lattice_pool.release ();
  ipa_refdesc_pool.release ();
}

/* Print ipa_tree_map data structures of all functions in the
   callgraph to F.  */

void
ipa_print_node_params (FILE *f, struct cgraph_node *node)
{
  int i, count;
  class ipa_node_params *info;

  if (!node->definition)
    return;
  info = ipa_node_params_sum->get (node);
  fprintf (f, "  function  %s parameter descriptors:\n", node->dump_name ());
  if (!info)
    {
      fprintf (f, " no params return\n");
      return;
    }
  count = ipa_get_param_count (info);
  for (i = 0; i < count; i++)
    {
      int c;

      fprintf (f, "    ");
      ipa_dump_param (f, info, i);
      if (ipa_is_param_used (info, i))
	fprintf (f, " used");
      if (ipa_is_param_used_by_ipa_predicates (info, i))
	fprintf (f, " used_by_ipa_predicates");
      if (ipa_is_param_used_by_indirect_call (info, i))
	fprintf (f, " used_by_indirect_call");
      if (ipa_is_param_used_by_polymorphic_call (info, i))
	fprintf (f, " used_by_polymorphic_call");
      c = ipa_get_controlled_uses (info, i);
      if (c == IPA_UNDESCRIBED_USE)
	fprintf (f, " undescribed_use");
      else
	fprintf (f, "  controlled_uses=%i %s", c,
		 ipa_get_param_load_dereferenced (info, i)
		 ? "(load_dereferenced)" : "");
      fprintf (f, "\n");
    }
}

/* Print ipa_tree_map data structures of all functions in the
   callgraph to F.  */

void
ipa_print_all_params (FILE * f)
{
  struct cgraph_node *node;

  fprintf (f, "\nFunction parameters:\n");
  FOR_EACH_FUNCTION (node)
    ipa_print_node_params (f, node);
}

/* Stream out jump function JUMP_FUNC to OB.  */

static void
ipa_write_jump_function (struct output_block *ob,
			 struct ipa_jump_func *jump_func)
{
  struct ipa_agg_jf_item *item;
  struct bitpack_d bp;
  int i, count;
  int flag = 0;

  /* ADDR_EXPRs are very common IP invariants; save some streamer data
     as well as WPA memory by handling them specially.  */
  if ((jump_func->type == IPA_JF_CONST
       && TREE_CODE (jump_func->value.constant.value) == ADDR_EXPR)
      || (jump_func->type == IPA_JF_CONST_UNKNOWN_OFFSET
	  && TREE_CODE (jump_func->value.constant_unknown_offset) == ADDR_EXPR))
    flag = 1;

  streamer_write_uhwi (ob, jump_func->type * 2 + flag);
  switch (jump_func->type)
    {
    case IPA_JF_UNKNOWN:
      break;
    case IPA_JF_CONST:
      gcc_assert (
	  EXPR_LOCATION (jump_func->value.constant.value) == UNKNOWN_LOCATION);
      stream_write_tree (ob,
			 flag
			 ? TREE_OPERAND (jump_func->value.constant.value, 0)
			 : jump_func->value.constant.value, true);
      break;
    case IPA_JF_CONST_UNKNOWN_OFFSET:
      {
	tree cst = jump_func->value.constant_unknown_offset;
	gcc_assert (EXPR_LOCATION (cst) == UNKNOWN_LOCATION);
	stream_write_tree (ob, flag ? TREE_OPERAND (cst, 0) : cst, true);
	break;
      }
    case IPA_JF_PASS_THROUGH:
      streamer_write_uhwi (ob, jump_func->value.pass_through.operation);
      if (jump_func->value.pass_through.operation == NOP_EXPR)
	{
	  streamer_write_uhwi (ob, jump_func->value.pass_through.formal_id);
	  bp = bitpack_create (ob->main_stream);
	  bp_pack_value (&bp, jump_func->value.pass_through.agg_preserved, 1);
	  gcc_assert (!jump_func->value.pass_through.refdesc_decremented);
	  streamer_write_bitpack (&bp);
	}
      else if (TREE_CODE_CLASS (jump_func->value.pass_through.operation)
	       == tcc_unary)
	{
	  stream_write_tree (ob, jump_func->value.pass_through.op_type, true);
	  streamer_write_uhwi (ob, jump_func->value.pass_through.formal_id);
	}
      else
	{
	  gcc_checking_assert (jump_func->value.pass_through.operand
			       || jump_func->value.pass_through.operation
				  == POINTER_PLUS_EXPR);
	  stream_write_tree (ob, jump_func->value.pass_through.op_type, true);
	  stream_write_tree (ob, jump_func->value.pass_through.operand, true);
	  streamer_write_uhwi (ob, jump_func->value.pass_through.formal_id);
	}
      break;
    case IPA_JF_ANCESTOR:
      streamer_write_uhwi (ob, jump_func->value.ancestor.offset);
      streamer_write_uhwi (ob, jump_func->value.ancestor.formal_id);
      bp = bitpack_create (ob->main_stream);
      bp_pack_value (&bp, jump_func->value.ancestor.agg_preserved, 1);
      bp_pack_value (&bp, jump_func->value.ancestor.keep_null, 1);
      streamer_write_bitpack (&bp);
      break;
    default:
      fatal_error (UNKNOWN_LOCATION, "invalid jump function in LTO stream");
    }

  count = vec_safe_length (jump_func->agg.items);
  streamer_write_uhwi (ob, count);
  if (count)
    {
      bp = bitpack_create (ob->main_stream);
      bp_pack_value (&bp, jump_func->agg.by_ref, 1);
      streamer_write_bitpack (&bp);
    }

  FOR_EACH_VEC_SAFE_ELT (jump_func->agg.items, i, item)
    {
      stream_write_tree (ob, item->type, true);
      streamer_write_uhwi (ob, item->offset);
      streamer_write_uhwi (ob, item->jftype);
      switch (item->jftype)
	{
	case IPA_JF_UNKNOWN:
	  break;
	case IPA_JF_CONST:
	  stream_write_tree (ob, item->value.constant, true);
	  break;
	case IPA_JF_CONST_UNKNOWN_OFFSET:
	  stream_write_tree (ob, item->value.constant_unknown_offset, true);
	  break;
	case IPA_JF_PASS_THROUGH:
	case IPA_JF_LOAD_AGG:
	  streamer_write_uhwi (ob, item->value.pass_through.operation);
	  streamer_write_uhwi (ob, item->value.pass_through.formal_id);
	  if (item->value.pass_through.operation != NOP_EXPR)
	    stream_write_tree (ob, item->value.pass_through.op_type, true);
	  if (TREE_CODE_CLASS (item->value.pass_through.operation)
							!= tcc_unary)
	    {
	      gcc_checking_assert (item->value.pass_through.operand
				   || item->value.pass_through.operation
				      == POINTER_PLUS_EXPR);
	      stream_write_tree (ob, item->value.pass_through.operand, true);
	    }
	  if (item->jftype == IPA_JF_LOAD_AGG)
	    {
	      stream_write_tree (ob, item->value.load_agg.type, true);
	      streamer_write_uhwi (ob, item->value.load_agg.offset);
	      bp = bitpack_create (ob->main_stream);
	      bp_pack_value (&bp, item->value.load_agg.by_ref, 1);
	      streamer_write_bitpack (&bp);
	    }
	  break;
	default:
	  fatal_error (UNKNOWN_LOCATION,
		       "invalid jump function in LTO stream");
	}
    }

  bp = bitpack_create (ob->main_stream);
  if (jump_func->m_vr)
    jump_func->m_vr->streamer_write (ob);
  else
    {
      bp_pack_value (&bp, false, 1);
      streamer_write_bitpack (&bp);
    }
}

/* Read in jump function JUMP_FUNC from IB.  */

static void
ipa_read_jump_function (class lto_input_block *ib,
			struct ipa_jump_func *jump_func,
			struct cgraph_edge *cs,
			class data_in *data_in,
			bool prevails)
{
  enum jump_func_type jftype;
  enum tree_code operation;
  int i, count;
  int val = streamer_read_uhwi (ib);
  bool flag = val & 1;

  jftype = (enum jump_func_type) (val / 2);
  switch (jftype)
    {
    case IPA_JF_UNKNOWN:
      ipa_set_jf_unknown (jump_func);
      break;
    case IPA_JF_CONST:
      {
	tree t = stream_read_tree (ib, data_in);
	if (flag && prevails)
	  t = build1 (ADDR_EXPR, build_pointer_type (TREE_TYPE (t)), t);
	ipa_set_jf_constant (jump_func, t, cs);
      }
      break;
    case IPA_JF_CONST_UNKNOWN_OFFSET:
      {
	tree t = stream_read_tree (ib, data_in);
	if (flag && prevails)
	  t = build1 (ADDR_EXPR, build_pointer_type (TREE_TYPE (t)), t);
	ipa_set_jf_constant_unknown_offset (jump_func, t);
      }
      break;
    case IPA_JF_PASS_THROUGH:
      operation = (enum tree_code) streamer_read_uhwi (ib);
      if (operation == NOP_EXPR)
	{
	  int formal_id =  streamer_read_uhwi (ib);
	  struct bitpack_d bp = streamer_read_bitpack (ib);
	  bool agg_preserved = bp_unpack_value (&bp, 1);
	  ipa_set_jf_simple_pass_through (jump_func, formal_id, agg_preserved);
	}
      else if (TREE_CODE_CLASS (operation) == tcc_unary)
	{
	  tree op_type = stream_read_tree (ib, data_in);
	  int formal_id =  streamer_read_uhwi (ib);
	  ipa_set_jf_unary_pass_through (jump_func, formal_id, operation,
					 op_type);
	}
      else
	{
	  tree op_type = stream_read_tree (ib, data_in);
	  tree operand = stream_read_tree (ib, data_in);
	  int formal_id =  streamer_read_uhwi (ib);
	  gcc_checking_assert (operand || operation == POINTER_PLUS_EXPR);
	  ipa_set_jf_arith_pass_through (jump_func, formal_id, operand,
					 operation, op_type);
	}
      break;
    case IPA_JF_ANCESTOR:
      {
	HOST_WIDE_INT offset = streamer_read_uhwi (ib);
	int formal_id = streamer_read_uhwi (ib);
	struct bitpack_d bp = streamer_read_bitpack (ib);
	bool agg_preserved = bp_unpack_value (&bp, 1);
	bool keep_null = bp_unpack_value (&bp, 1);
	ipa_set_ancestor_jf (jump_func, offset, formal_id, agg_preserved,
			     keep_null);
	break;
      }
    default:
      fatal_error (UNKNOWN_LOCATION, "invalid jump function in LTO stream");
    }

  count = streamer_read_uhwi (ib);
  if (prevails)
    {
      jump_func->agg.items = NULL;
      vec_safe_reserve (jump_func->agg.items, count, true);
    }
  if (count)
    {
      struct bitpack_d bp = streamer_read_bitpack (ib);
      jump_func->agg.by_ref = bp_unpack_value (&bp, 1);
    }
  for (i = 0; i < count; i++)
    {
      struct ipa_agg_jf_item item;
      item.type = stream_read_tree (ib, data_in);
      item.offset = streamer_read_uhwi (ib);
      item.jftype = (enum jump_func_type) streamer_read_uhwi (ib);

      switch (item.jftype)
	{
	case IPA_JF_UNKNOWN:
	  break;
	case IPA_JF_CONST:
	  item.value.constant = stream_read_tree (ib, data_in);
	  break;
	case IPA_JF_CONST_UNKNOWN_OFFSET:
	  item.value.constant_unknown_offset = stream_read_tree (ib, data_in);
	  break;
	case IPA_JF_PASS_THROUGH:
	case IPA_JF_LOAD_AGG:
	  operation = (enum tree_code) streamer_read_uhwi (ib);
	  item.value.pass_through.operation = operation;
	  item.value.pass_through.formal_id = streamer_read_uhwi (ib);
	  if (operation != NOP_EXPR)
	    item.value.pass_through.op_type = stream_read_tree (ib, data_in);
	  else
	    item.value.pass_through.op_type = NULL_TREE;
	  if (TREE_CODE_CLASS (operation) == tcc_unary)
	    item.value.pass_through.operand = NULL_TREE;
	  else
	    {
	      item.value.pass_through.operand = stream_read_tree (ib, data_in);
	      gcc_checking_assert (item.value.pass_through.operand
				   || operation == POINTER_PLUS_EXPR);
	    }
	  if (item.jftype == IPA_JF_LOAD_AGG)
	    {
	      struct bitpack_d bp;
	      item.value.load_agg.type = stream_read_tree (ib, data_in);
	      item.value.load_agg.offset = streamer_read_uhwi (ib);
	      bp = streamer_read_bitpack (ib);
	      item.value.load_agg.by_ref = bp_unpack_value (&bp, 1);
	    }
	  break;
	default:
	  fatal_error (UNKNOWN_LOCATION,
		       "invalid jump function in LTO stream");
	}
      if (prevails)
        jump_func->agg.items->quick_push (item);
    }

  ipa_vr vr;
  vr.streamer_read (ib, data_in);
  if (vr.known_p ())
    {
      if (prevails)
	ipa_set_jfunc_vr (jump_func, vr);
    }
  else
    jump_func->m_vr = NULL;
}

/* Stream out parts of cgraph_indirect_call_info corresponding to CS that are
   relevant to indirect inlining to OB.  */

static void
ipa_write_indirect_edge_info (struct output_block *ob,
			      struct cgraph_edge *cs)
{
  struct bitpack_d bp;

  bp = bitpack_create (ob->main_stream);
  bp_pack_enum (&bp, cgraph_indirect_info_kind, CIIK_N_KINDS,
		cs->indirect_info->kind);
  streamer_write_bitpack (&bp);

  if (cgraph_polymorphic_indirect_info *pii
      = dyn_cast <cgraph_polymorphic_indirect_info *> (cs->indirect_info))
    {
      bp = bitpack_create (ob->main_stream);
      bp_pack_value (&bp, pii->vptr_changed, 1);
      streamer_write_bitpack (&bp);

      streamer_write_hwi (ob, pii->param_index);
      pii->context.stream_out (ob);
      streamer_write_hwi (ob, pii->otr_token);
      stream_write_tree (ob, pii->otr_type, true);
      streamer_write_hwi (ob, pii->offset);
    }
  else if (cgraph_simple_indirect_info *sii
	   = dyn_cast <cgraph_simple_indirect_info *> (cs->indirect_info))
    {
      bp = bitpack_create (ob->main_stream);
      bp_pack_value (&bp, sii->agg_contents, 1);
      bp_pack_value (&bp, sii->member_ptr, 1);
      bp_pack_value (&bp, sii->fnptr_loaded_from_record, 1);
      bp_pack_value (&bp, sii->by_ref, 1);
      bp_pack_value (&bp, sii->guaranteed_unmodified, 1);
      streamer_write_bitpack (&bp);

      streamer_write_hwi (ob, sii->param_index);
      if (sii->agg_contents)
	streamer_write_hwi (ob, sii->offset);
      else
	gcc_assert (sii->offset == 0);
      if (sii->fnptr_loaded_from_record)
	{
	  stream_write_tree (ob, sii->rec_type, true);
	  streamer_write_uhwi (ob, sii->fld_offset);
	}
    }
  else
    gcc_assert (cs->indirect_info->param_index == -1);
}

/* Read in parts of cgraph_indirect_call_info corresponding to CS that are
   relevant to indirect inlining from IB.  */

static void
ipa_read_indirect_edge_info (class lto_input_block *ib,
			     class data_in *data_in,
			     struct cgraph_edge *cs,
			     class ipa_node_params *info)
{
  struct bitpack_d bp;

  bp = streamer_read_bitpack (ib);
  enum cgraph_indirect_info_kind ii_kind
    = bp_unpack_enum (&bp, cgraph_indirect_info_kind, CIIK_N_KINDS);
  gcc_assert (ii_kind == cs->indirect_info->kind);

  if (cgraph_polymorphic_indirect_info *pii
      = dyn_cast <cgraph_polymorphic_indirect_info *> (cs->indirect_info))
    {
      bp = streamer_read_bitpack (ib);
      pii->vptr_changed = bp_unpack_value (&bp, 1);

      pii->param_index = (int) streamer_read_hwi (ib);
      pii->context.stream_in (ib, data_in);
      pii->otr_token = (HOST_WIDE_INT) streamer_read_hwi (ib);
      pii->otr_type = stream_read_tree (ib, data_in);
      pii->offset = (HOST_WIDE_INT) streamer_read_hwi (ib);

      if (info && pii->param_index >= 0)
	{
	  ipa_set_param_used_by_polymorphic_call (info, pii->param_index, true);
	  ipa_set_param_used_by_indirect_call (info, pii->param_index, true);
	}
    }
  else if (cgraph_simple_indirect_info *sii
	   = dyn_cast <cgraph_simple_indirect_info *> (cs->indirect_info))
    {
      bp = streamer_read_bitpack (ib);
      sii->agg_contents = bp_unpack_value (&bp, 1);
      sii->member_ptr = bp_unpack_value (&bp, 1);
      sii->fnptr_loaded_from_record = bp_unpack_value (&bp, 1);
      sii->by_ref = bp_unpack_value (&bp, 1);
      sii->guaranteed_unmodified = bp_unpack_value (&bp, 1);

      sii->param_index = (int) streamer_read_hwi (ib);
      if (sii->agg_contents)
	sii->offset = (HOST_WIDE_INT) streamer_read_hwi (ib);
      else
	sii->offset = 0;
      if (sii->fnptr_loaded_from_record)
	{
	  sii->rec_type = stream_read_tree (ib, data_in);
	  sii->fld_offset = (unsigned) streamer_read_uhwi (ib);
	}
      if (info && sii->param_index >= 0)
	ipa_set_param_used_by_indirect_call (info, sii->param_index, true);
    }
  else
    cs->indirect_info->param_index = -1;
}

/* Stream out NODE info to OB.  */

static void
ipa_write_node_info (struct output_block *ob, struct cgraph_node *node)
{
  int node_ref;
  lto_symtab_encoder_t encoder;
  ipa_node_params *info = ipa_node_params_sum->get (node);
  int j;
  struct cgraph_edge *e;
  struct bitpack_d bp;

  encoder = ob->decl_state->symtab_node_encoder;
  node_ref = lto_symtab_encoder_encode (encoder, node);
  streamer_write_uhwi (ob, node_ref);

  streamer_write_uhwi (ob, ipa_get_param_count (info));
  for (j = 0; j < ipa_get_param_count (info); j++)
    streamer_write_uhwi (ob, ipa_get_param_move_cost (info, j));
  bp = bitpack_create (ob->main_stream);
  gcc_assert (info->analysis_done
	      || ipa_get_param_count (info) == 0);
  gcc_assert (!info->node_enqueued);
  gcc_assert (!info->ipcp_orig_node);
  for (j = 0; j < ipa_get_param_count (info); j++)
    {
      /* TODO: We could just not stream the bit in the undescribed case. */
      bool d = (ipa_get_controlled_uses (info, j) != IPA_UNDESCRIBED_USE)
	? ipa_get_param_load_dereferenced (info, j) : true;
      bp_pack_value (&bp, d, 1);
      bp_pack_value (&bp, ipa_is_param_used (info, j), 1);
    }
  streamer_write_bitpack (&bp);
  for (j = 0; j < ipa_get_param_count (info); j++)
    {
      streamer_write_hwi (ob, ipa_get_controlled_uses (info, j));
      stream_write_tree (ob, ipa_get_type (info, j), true);
    }
  for (e = node->callees; e; e = e->next_callee)
    {
      ipa_edge_args *args = ipa_edge_args_sum->get (e);

      if (!args)
	{
	  streamer_write_uhwi (ob, 0);
	  continue;
	}

      streamer_write_uhwi (ob,
			   ipa_get_cs_argument_count (args) * 2
			   + (args->polymorphic_call_contexts != NULL));
      for (j = 0; j < ipa_get_cs_argument_count (args); j++)
	{
	  ipa_write_jump_function (ob, ipa_get_ith_jump_func (args, j));
	  if (args->polymorphic_call_contexts != NULL)
	    ipa_get_ith_polymorhic_call_context (args, j)->stream_out (ob);
	}
    }
  for (e = node->indirect_calls; e; e = e->next_callee)
    {
      ipa_edge_args *args = ipa_edge_args_sum->get (e);
      if (!args)
	streamer_write_uhwi (ob, 0);
      else
	{
	  streamer_write_uhwi (ob,
			       ipa_get_cs_argument_count (args) * 2
			       + (args->polymorphic_call_contexts != NULL));
	  for (j = 0; j < ipa_get_cs_argument_count (args); j++)
	    {
	      ipa_write_jump_function (ob, ipa_get_ith_jump_func (args, j));
	      if (args->polymorphic_call_contexts != NULL)
		ipa_get_ith_polymorhic_call_context (args, j)->stream_out (ob);
	    }
	}
      ipa_write_indirect_edge_info (ob, e);
    }
}

/* Stream in edge E from IB.  */

static void
ipa_read_edge_info (class lto_input_block *ib,
		    class data_in *data_in,
		    struct cgraph_edge *e, bool prevails)
{
  int count = streamer_read_uhwi (ib);
  bool contexts_computed = count & 1;

  count /= 2;
  if (!count)
    return;
  if (prevails
      && (e->possibly_call_in_translation_unit_p ()
	  /* Also stream in jump functions to builtins in hope that they
	     will get fnspecs.  */
	  || fndecl_built_in_p (e->callee->decl, BUILT_IN_NORMAL)))
    {
      ipa_edge_args *args = ipa_edge_args_sum->get_create (e);
      vec_safe_grow_cleared (args->jump_functions, count, true);
      if (contexts_computed)
	vec_safe_grow_cleared (args->polymorphic_call_contexts, count, true);
      for (int k = 0; k < count; k++)
	{
	  ipa_read_jump_function (ib, ipa_get_ith_jump_func (args, k), e,
				  data_in, prevails);
	  if (contexts_computed)
	    ipa_get_ith_polymorhic_call_context (args, k)->stream_in
							     (ib, data_in);
	}
    }
  else
    {
      for (int k = 0; k < count; k++)
	{
	  struct ipa_jump_func dummy;
	  ipa_read_jump_function (ib, &dummy, e,
				  data_in, prevails);
	  if (contexts_computed)
	    {
	      class ipa_polymorphic_call_context ctx;
	      ctx.stream_in (ib, data_in);
	    }
	}
    }
}

/* Stream in NODE info from IB.  */

static void
ipa_read_node_info (class lto_input_block *ib, struct cgraph_node *node,
		    class data_in *data_in)
{
  int k;
  struct cgraph_edge *e;
  struct bitpack_d bp;
  bool prevails = node->prevailing_p ();
  ipa_node_params *info
    = prevails ? ipa_node_params_sum->get_create (node) : NULL;

  int param_count = streamer_read_uhwi (ib);
  if (prevails)
    {
      ipa_alloc_node_params (node, param_count);
      for (k = 0; k < param_count; k++)
        (*info->descriptors)[k].move_cost = streamer_read_uhwi (ib);
      if (ipa_get_param_count (info) != 0)
	info->analysis_done = true;
      info->node_enqueued = false;
    }
  else
    for (k = 0; k < param_count; k++)
      streamer_read_uhwi (ib);

  bp = streamer_read_bitpack (ib);
  for (k = 0; k < param_count; k++)
    {
      bool load_dereferenced = bp_unpack_value (&bp, 1);
      bool used = bp_unpack_value (&bp, 1);

      if (prevails)
	{
	  ipa_set_param_load_dereferenced (info, k, load_dereferenced);
	  ipa_set_param_used (info, k, used);
	}
    }
  for (k = 0; k < param_count; k++)
    {
      int nuses = streamer_read_hwi (ib);
      tree type = stream_read_tree (ib, data_in);

      if (prevails)
	{
	  ipa_set_controlled_uses (info, k, nuses);
	  (*info->descriptors)[k].decl_or_type = type;
	}
    }
  for (e = node->callees; e; e = e->next_callee)
    ipa_read_edge_info (ib, data_in, e, prevails);
  for (e = node->indirect_calls; e; e = e->next_callee)
    {
      ipa_read_edge_info (ib, data_in, e, prevails);
      ipa_read_indirect_edge_info (ib, data_in, e, info);
    }
}

/* Stream out ipa_return_summary.  */
static void
ipa_write_return_summaries (output_block *ob)
{
  if (!ipa_return_value_sum)
    {
      streamer_write_uhwi (ob, 0);
      return;
    }

  lto_symtab_encoder_t encoder = ob->decl_state->symtab_node_encoder;
  unsigned int count = 0;
  for (int i = 0; i < lto_symtab_encoder_size (encoder); i++)
    {
      toplevel_node *tnode = lto_symtab_encoder_deref (encoder, i);
      cgraph_node *cnode = dyn_cast <cgraph_node *> (tnode);
      ipa_return_value_summary *v;

      if (cnode && cnode->definition && !cnode->alias
	  && (v = ipa_return_value_sum->get (cnode))
	  && v->vr)
	count++;
    }
  streamer_write_uhwi (ob, count);

  for (int i = 0; i < lto_symtab_encoder_size (encoder); i++)
    {
      toplevel_node *tnode = lto_symtab_encoder_deref (encoder, i);
      cgraph_node *cnode = dyn_cast <cgraph_node *> (tnode);
      ipa_return_value_summary *v;

      if (cnode && cnode->definition && !cnode->alias
	  && (v = ipa_return_value_sum->get (cnode))
	  && v->vr)
	{
	  streamer_write_uhwi
	    (ob,
	     lto_symtab_encoder_encode (encoder, cnode));
	  v->vr->streamer_write (ob);
	}
    }
}

/* Write jump functions for nodes in SET.  */

void
ipa_prop_write_jump_functions (void)
{
  struct output_block *ob;
  unsigned int count = 0;
  lto_symtab_encoder_iterator lsei;
  lto_symtab_encoder_t encoder;

  if (!ipa_node_params_sum || !ipa_edge_args_sum)
    return;

  ob = create_output_block (LTO_section_jump_functions);
  encoder = ob->decl_state->symtab_node_encoder;
  ob->symbol = NULL;
  for (lsei = lsei_start_function_in_partition (encoder); !lsei_end_p (lsei);
       lsei_next_function_in_partition (&lsei))
    {
      cgraph_node *node = lsei_cgraph_node (lsei);
      if (node->has_gimple_body_p ()
	  && ipa_node_params_sum->get (node) != NULL)
	count++;
    }

  streamer_write_uhwi (ob, count);

  /* Process all of the functions.  */
  for (lsei = lsei_start_function_in_partition (encoder); !lsei_end_p (lsei);
       lsei_next_function_in_partition (&lsei))
    {
      cgraph_node *node = lsei_cgraph_node (lsei);
      if (node->has_gimple_body_p ()
	  && ipa_node_params_sum->get (node) != NULL)
        ipa_write_node_info (ob, node);
    }
  ipa_write_return_summaries (ob);

  if (noted_fnptrs_in_records)
    {
      count = 0;
      for (auto iter = noted_fnptrs_in_records->begin ();
	   iter != noted_fnptrs_in_records->end();
	   ++iter)
	if ((*iter)->fn)
	  count++;
      streamer_write_uhwi (ob, count);

      for (auto iter = noted_fnptrs_in_records->begin ();
	   iter != noted_fnptrs_in_records->end();
	   ++iter)
	if ((*iter)->fn)
	  {
	    stream_write_tree (ob, (*iter)->rec_type, true);
	    stream_write_tree (ob, (*iter)->fn, true);
	    streamer_write_uhwi (ob, (*iter)->fld_offset);
	  }
    }
  else
    streamer_write_uhwi (ob, 0);

  produce_asm (ob);
  destroy_output_block (ob);
}

/* Record that return value range of N is VAL.  */

static void
ipa_record_return_value_range_1 (cgraph_node *n, value_range val)
{
  if (!ipa_return_value_sum)
    {
      if (!ipa_vr_hash_table)
	ipa_vr_hash_table = hash_table<ipa_vr_ggc_hash_traits>::create_ggc (37);
      ipa_return_value_sum = new (ggc_alloc_no_dtor <ipa_return_value_sum_t> ())
	      ipa_return_value_sum_t (symtab, true);
      ipa_return_value_sum->disable_insertion_hook ();
    }
  ipa_return_value_sum->get_create (n)->vr = ipa_get_value_range (val);
  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Recording return range of %s:", n->dump_name ());
      val.dump (dump_file);
      fprintf (dump_file, "\n");
    }
}

/* Stream out ipa_return_summary.  */
static void
ipa_read_return_summaries (lto_input_block *ib,
			   struct lto_file_decl_data *file_data,
			   class data_in *data_in)
{
  unsigned int f_count = streamer_read_uhwi (ib);
  for (unsigned int i = 0; i < f_count; i++)
    {
      unsigned int index = streamer_read_uhwi (ib);
      lto_symtab_encoder_t encoder = file_data->symtab_node_encoder;
      struct cgraph_node *node
	      = dyn_cast <cgraph_node *>
		  (lto_symtab_encoder_deref (encoder, index));
      ipa_vr rvr;
      rvr.streamer_read (ib, data_in);
      if (node->prevailing_p ())
	{
	  value_range tmp;
	  rvr.get_vrange (tmp);
	  ipa_record_return_value_range_1 (node, tmp);
	}
    }
}

/* Read section in file FILE_DATA of length LEN with data DATA.  */

static void
ipa_prop_read_section (struct lto_file_decl_data *file_data, const char *data,
		       size_t len)
{
  const struct lto_function_header *header =
    (const struct lto_function_header *) data;
  const int cfg_offset = sizeof (struct lto_function_header);
  const int main_offset = cfg_offset + header->cfg_size;
  const int string_offset = main_offset + header->main_size;
  class data_in *data_in;
  unsigned int i;
  unsigned int count;

  lto_input_block ib_main ((const char *) data + main_offset,
			   header->main_size, file_data);

  data_in =
    lto_data_in_create (file_data, (const char *) data + string_offset,
			header->string_size, vNULL);
  count = streamer_read_uhwi (&ib_main);

  for (i = 0; i < count; i++)
    {
      unsigned int index;
      struct cgraph_node *node;
      lto_symtab_encoder_t encoder;

      index = streamer_read_uhwi (&ib_main);
      encoder = file_data->symtab_node_encoder;
      node = dyn_cast<cgraph_node *> (lto_symtab_encoder_deref (encoder,
								index));
      gcc_assert (node->definition);
      ipa_read_node_info (&ib_main, node, data_in);
    }
  ipa_read_return_summaries (&ib_main, file_data, data_in);

  count = streamer_read_uhwi (&ib_main);
  for (i = 0; i < count; i++)
    {
      tree rec_type = stream_read_tree (&ib_main, data_in);
      tree fn = stream_read_tree (&ib_main, data_in);
      unsigned fld_offset = (unsigned) streamer_read_uhwi (&ib_main);
      note_fnptr_in_record (rec_type, fld_offset, fn);
    }

  lto_free_section_data (file_data, LTO_section_jump_functions, NULL, data,
			 len);
  lto_data_in_delete (data_in);
}

/* Read ipcp jump functions.  */

void
ipa_prop_read_jump_functions (void)
{
  struct lto_file_decl_data **file_data_vec = lto_get_file_decl_data ();
  struct lto_file_decl_data *file_data;
  unsigned int j = 0;

  ipa_check_create_node_params ();
  ipa_check_create_edge_args ();
  ipa_register_cgraph_hooks ();

  while ((file_data = file_data_vec[j++]))
    {
      size_t len;
      const char *data
	= lto_get_summary_section_data (file_data, LTO_section_jump_functions,
					&len);
      if (data)
        ipa_prop_read_section (file_data, data, len);
    }
}

/* Return true if the IPA-CP transformation summary TS is non-NULL and contains
   useful info.  */
static bool
useful_ipcp_transformation_info_p (ipcp_transformation *ts)
{
  if (!ts)
    return false;
  if (!vec_safe_is_empty (ts->m_agg_values)
      || !vec_safe_is_empty (ts->m_vr))
    return true;
  return false;
}

/* Write into OB IPA-CP transformation summary TS describing NODE.  */

void
write_ipcp_transformation_info (output_block *ob, cgraph_node *node,
				ipcp_transformation *ts)
{
  lto_symtab_encoder_t encoder = ob->decl_state->symtab_node_encoder;
  int node_ref = lto_symtab_encoder_encode (encoder, node);
  streamer_write_uhwi (ob, node_ref);

  streamer_write_uhwi (ob, vec_safe_length (ts->m_agg_values));
  for (const ipa_argagg_value &av : ts->m_agg_values)
    {
      struct bitpack_d bp;

      stream_write_tree (ob, av.value, true);
      streamer_write_uhwi (ob, av.unit_offset);
      streamer_write_uhwi (ob, av.index);

      bp = bitpack_create (ob->main_stream);
      bp_pack_value (&bp, av.by_ref, 1);
      bp_pack_value (&bp, av.killed, 1);
      bp_pack_value (&bp, av.unknown_offset, 1);
      streamer_write_bitpack (&bp);
    }

  /* If all instances of this node are inlined, ipcp info is not useful.  */
  if (!lto_symtab_encoder_only_for_inlining_p (encoder, node))
    {
      streamer_write_uhwi (ob, vec_safe_length (ts->m_vr));
      for (const ipa_vr &parm_vr : ts->m_vr)
	parm_vr.streamer_write (ob);
    }
  else
    streamer_write_uhwi (ob, 0);
}

/* Stream in the aggregate value replacement chain for NODE from IB.  */

static void
read_ipcp_transformation_info (lto_input_block *ib, cgraph_node *node,
			       data_in *data_in)
{
  unsigned int count, i;
  ipcp_transformation_initialize ();
  ipcp_transformation *ts = ipcp_transformation_sum->get_create (node);

  count = streamer_read_uhwi (ib);
  if (count > 0)
    {
      vec_safe_grow_cleared (ts->m_agg_values, count, true);
      for (i = 0; i <count; i++)
	{
	  ipa_argagg_value *av = &(*ts->m_agg_values)[i];;

	  av->value = stream_read_tree (ib, data_in);
	  av->unit_offset = streamer_read_uhwi (ib);
	  av->index = streamer_read_uhwi (ib);

	  bitpack_d bp = streamer_read_bitpack (ib);
	  av->by_ref = bp_unpack_value (&bp, 1);
	  av->killed = bp_unpack_value (&bp, 1);
	  av->unknown_offset = bp_unpack_value (&bp, 1);
	}
    }

  count = streamer_read_uhwi (ib);
  if (count > 0)
    {
      vec_safe_grow_cleared (ts->m_vr, count, true);
      for (i = 0; i < count; i++)
	{
	  ipa_vr *parm_vr;
	  parm_vr = &(*ts->m_vr)[i];
	  parm_vr->streamer_read (ib, data_in);
	}
    }
}


/* Write all aggregate replacement for nodes in set.  */

void
ipcp_write_transformation_summaries (void)
{
  struct output_block *ob;
  unsigned int count = 0;
  lto_symtab_encoder_t encoder;

  ob = create_output_block (LTO_section_ipcp_transform);
  encoder = ob->decl_state->symtab_node_encoder;
  ob->symbol = NULL;

  for (int i = 0; i < lto_symtab_encoder_size (encoder); i++)
    {
      toplevel_node *tnode = lto_symtab_encoder_deref (encoder, i);
      cgraph_node *cnode = dyn_cast <cgraph_node *> (tnode);
      if (!cnode)
	continue;
      ipcp_transformation *ts = ipcp_get_transformation_summary (cnode);
      if (useful_ipcp_transformation_info_p (ts)
	  && lto_symtab_encoder_encode_body_p (encoder, cnode))
	count++;
    }

  streamer_write_uhwi (ob, count);

  for (int i = 0; i < lto_symtab_encoder_size (encoder); i++)
    {
      toplevel_node *tnode = lto_symtab_encoder_deref (encoder, i);
      cgraph_node *cnode = dyn_cast <cgraph_node *> (tnode);
      if (!cnode)
	continue;
      ipcp_transformation *ts = ipcp_get_transformation_summary (cnode);
      if (useful_ipcp_transformation_info_p (ts)
	  && lto_symtab_encoder_encode_body_p (encoder, cnode))
	write_ipcp_transformation_info (ob, cnode, ts);
    }
  ipa_write_return_summaries (ob);
  produce_asm (ob);
  destroy_output_block (ob);
}

/* Read replacements section in file FILE_DATA of length LEN with data
   DATA.  */

static void
read_replacements_section (struct lto_file_decl_data *file_data,
			   const char *data,
			   size_t len)
{
  const struct lto_function_header *header =
    (const struct lto_function_header *) data;
  const int cfg_offset = sizeof (struct lto_function_header);
  const int main_offset = cfg_offset + header->cfg_size;
  const int string_offset = main_offset + header->main_size;
  class data_in *data_in;
  unsigned int i;
  unsigned int count;

  lto_input_block ib_main ((const char *) data + main_offset,
			   header->main_size, file_data);

  data_in = lto_data_in_create (file_data, (const char *) data + string_offset,
				header->string_size, vNULL);
  count = streamer_read_uhwi (&ib_main);

  for (i = 0; i < count; i++)
    {
      unsigned int index;
      struct cgraph_node *node;
      lto_symtab_encoder_t encoder;

      index = streamer_read_uhwi (&ib_main);
      encoder = file_data->symtab_node_encoder;
      node = dyn_cast<cgraph_node *> (lto_symtab_encoder_deref (encoder,
								index));
      read_ipcp_transformation_info (&ib_main, node, data_in);
    }
  ipa_read_return_summaries (&ib_main, file_data, data_in);
  lto_free_section_data (file_data, LTO_section_jump_functions, NULL, data,
			 len);
  lto_data_in_delete (data_in);
}

/* Read IPA-CP aggregate replacements.  */

void
ipcp_read_transformation_summaries (void)
{
  struct lto_file_decl_data **file_data_vec = lto_get_file_decl_data ();
  struct lto_file_decl_data *file_data;
  unsigned int j = 0;

  while ((file_data = file_data_vec[j++]))
    {
      size_t len;
      const char *data
	= lto_get_summary_section_data (file_data, LTO_section_ipcp_transform,
					&len);
      if (data)
        read_replacements_section (file_data, data, len);
    }
}

/* Adjust the aggregate replacements in TS to reflect any parameter removals
   which might have already taken place.  If after adjustments there are no
   aggregate replacements left, the m_agg_values will be set to NULL.  In other
   cases, it may be shrunk.  */

static void
adjust_agg_replacement_values (cgraph_node *node, ipcp_transformation *ts)
{
  clone_info *cinfo = clone_info::get (node);
  if (!cinfo || !cinfo->param_adjustments)
    return;

  auto_vec<int, 16> new_indices;
  cinfo->param_adjustments->get_updated_indices (&new_indices);
  bool removed_item = false;
  unsigned dst_index = 0;
  unsigned count = ts->m_agg_values->length ();
  for (unsigned i = 0; i < count; i++)
    {
      ipa_argagg_value *v = &(*ts->m_agg_values)[i];
      gcc_checking_assert (v->index >= 0);

      int new_idx = -1;
      if ((unsigned) v->index < new_indices.length ())
	new_idx = new_indices[v->index];

      if (new_idx >= 0)
	{
	  v->index = new_idx;
	  if (removed_item)
	    (*ts->m_agg_values)[dst_index] = *v;
	  dst_index++;
	}
      else
	removed_item = true;
    }

  if (dst_index == 0)
    {
      ggc_free (ts->m_agg_values);
      ts->m_agg_values = NULL;
    }
  else if (removed_item)
    ts->m_agg_values->truncate (dst_index);

  return;
}

/* Dominator walker driving the ipcp modification phase.  */

class ipcp_modif_dom_walker : public dom_walker
{
public:
  ipcp_modif_dom_walker (struct ipa_func_body_info *fbi,
			 vec<ipa_param_descriptor, va_gc> *descs,
			 ipcp_transformation *ts, bool *sc)
    : dom_walker (CDI_DOMINATORS), m_fbi (fbi), m_descriptors (descs),
      m_ts (ts), m_something_changed (sc) {}

  edge before_dom_children (basic_block) final override;
  bool cleanup_eh ()
    { return gimple_purge_all_dead_eh_edges (m_need_eh_cleanup); }

private:
  struct ipa_func_body_info *m_fbi;
  vec<ipa_param_descriptor, va_gc> *m_descriptors;
  ipcp_transformation *m_ts;
  bool *m_something_changed;
  auto_bitmap m_need_eh_cleanup;
};

edge
ipcp_modif_dom_walker::before_dom_children (basic_block bb)
{
  gimple_stmt_iterator gsi;
  for (gsi = gsi_start_bb (bb); !gsi_end_p (gsi); gsi_next (&gsi))
    {
      gimple *stmt = gsi_stmt (gsi);
      tree rhs, val, t;
      HOST_WIDE_INT bit_offset;
      poly_int64 size;
      int index;
      bool by_ref, vce;

      if (!gimple_assign_load_p (stmt))
	continue;
      rhs = gimple_assign_rhs1 (stmt);
      if (!is_gimple_reg_type (TREE_TYPE (rhs)))
	continue;

      vce = false;
      t = rhs;
      while (handled_component_p (t))
	{
	  /* V_C_E can do things like convert an array of integers to one
	     bigger integer and similar things we do not handle below.  */
	  if (TREE_CODE (t) == VIEW_CONVERT_EXPR)
	    {
	      vce = true;
	      break;
	    }
	  t = TREE_OPERAND (t, 0);
	}
      if (vce)
	continue;

      if (!ipa_load_from_parm_agg (m_fbi, m_descriptors, stmt, rhs, &index,
				   &bit_offset, &size, &by_ref)
	  || (bit_offset % BITS_PER_UNIT) != 0)
	continue;
      unsigned unit_offset = bit_offset / BITS_PER_UNIT;
      ipa_argagg_value_list avl (m_ts);
      tree v = avl.get_value (index, unit_offset, by_ref);

      if (!v
	  || maybe_ne (tree_to_poly_int64 (TYPE_SIZE (TREE_TYPE (v))), size))
	continue;

      gcc_checking_assert (is_gimple_ip_invariant (v));
      if (!useless_type_conversion_p (TREE_TYPE (rhs), TREE_TYPE (v)))
	{
	  if (fold_convertible_p (TREE_TYPE (rhs), v))
	    val = fold_build1 (NOP_EXPR, TREE_TYPE (rhs), v);
	  else if (TYPE_SIZE (TREE_TYPE (rhs))
		   == TYPE_SIZE (TREE_TYPE (v)))
	    val = fold_build1 (VIEW_CONVERT_EXPR, TREE_TYPE (rhs), v);
	  else
	    {
	      if (dump_file)
		{
		  fprintf (dump_file, "    const ");
		  print_generic_expr (dump_file, v);
		  fprintf (dump_file, "  can't be converted to type of ");
		  print_generic_expr (dump_file, rhs);
		  fprintf (dump_file, "\n");
		}
	      continue;
	    }
	}
      else
	val = v;

      if (dump_file && (dump_flags & TDF_DETAILS))
	{
	  fprintf (dump_file, "Modifying stmt:\n  ");
	  print_gimple_stmt (dump_file, stmt, 0);
	}
      gimple_assign_set_rhs_from_tree (&gsi, val);
      update_stmt (stmt);

      if (dump_file && (dump_flags & TDF_DETAILS))
	{
	  fprintf (dump_file, "into:\n  ");
	  print_gimple_stmt (dump_file, stmt, 0);
	  fprintf (dump_file, "\n");
	}

      *m_something_changed = true;
      if (maybe_clean_eh_stmt (stmt))
	bitmap_set_bit (m_need_eh_cleanup, bb->index);
    }
  return NULL;
}

/* If IPA-CP discovered a constant in parameter PARM at OFFSET of a given SIZE
   - whether passed by reference or not is given by BY_REF - return that
   constant.  Otherwise return NULL_TREE.  The is supposed to be used only
   after clone materialization and transformation is done (because it asserts
   that killed constants have been pruned). */

tree
ipcp_get_aggregate_const (struct function *func, tree parm, bool by_ref,
			  HOST_WIDE_INT bit_offset, HOST_WIDE_INT bit_size)
{
  cgraph_node *node = cgraph_node::get (func->decl);
  ipcp_transformation *ts = ipcp_get_transformation_summary (node);

  if (!ts
      || !ts->m_agg_values
      || bit_offset < 0
      || (bit_offset % BITS_PER_UNIT) != 0
      || (HOST_WIDE_INT) (bit_offset / BITS_PER_UNIT) > UINT_MAX)
    return NULL_TREE;

  int index = ts->get_param_index (func->decl, parm);
  if (index < 0)
    return NULL_TREE;

  ipa_argagg_value_list avl (ts);
  unsigned unit_offset = bit_offset / BITS_PER_UNIT;
  const ipa_argagg_value *av = avl.get_elt (index, unit_offset);
  if (!av || av->by_ref != by_ref || av->unknown_offset)
    return NULL_TREE;
  gcc_assert (!av->killed);
  tree v = av->value;
  if (!v
      || maybe_ne (tree_to_poly_int64 (TYPE_SIZE (TREE_TYPE (v))), bit_size))
    return NULL_TREE;

  return v;
}

/* Return true if we have recorded VALUE and MASK about PARM.
   Set VALUE and MASk accordingly.  */

bool
ipcp_get_parm_bits (tree parm, tree *value, widest_int *mask)
{
  cgraph_node *cnode = cgraph_node::get (current_function_decl);
  ipcp_transformation *ts = ipcp_get_transformation_summary (cnode);
  if (!ts
      || vec_safe_length (ts->m_vr) == 0
      || !ipa_vr_supported_type_p (TREE_TYPE (parm)))
    return false;

  int i = ts->get_param_index (current_function_decl, parm);
  if (i < 0)
    return false;
  clone_info *cinfo = clone_info::get (cnode);
  if (cinfo && cinfo->param_adjustments)
    {
      i = cinfo->param_adjustments->get_original_index (i);
      if (i < 0)
	return false;
    }

  vec<ipa_vr, va_gc> &vr = *ts->m_vr;
  if (!vr[i].known_p ())
    return false;
  value_range tmp;
  vr[i].get_vrange (tmp);
  if (tmp.undefined_p () || tmp.varying_p ())
    return false;
  irange_bitmask bm;
  bm = tmp.get_bitmask ();
  *mask = widest_int::from (bm.mask (), TYPE_SIGN (TREE_TYPE (parm)));
  *value = wide_int_to_tree (TREE_TYPE (parm), bm.value ());
  return true;
}

/* Update value range of formal parameters of NODE as described in TS.  */

static void
ipcp_update_vr (struct cgraph_node *node, ipcp_transformation *ts)
{
  if (vec_safe_is_empty (ts->m_vr))
    return;
  const vec<ipa_vr, va_gc> &vr = *ts->m_vr;
  unsigned count = vr.length ();
  if (!count)
    return;

  auto_vec<int, 16> new_indices;
  bool need_remapping = false;
  clone_info *cinfo = clone_info::get (node);
  if (cinfo && cinfo->param_adjustments)
    {
      cinfo->param_adjustments->get_updated_indices (&new_indices);
      need_remapping = true;
    }
  auto_vec <tree, 16> parm_decls;
  push_function_arg_decls (&parm_decls, node->decl);

  for (unsigned i = 0; i < count; ++i)
    {
      tree parm;
      int remapped_idx;
      if (need_remapping)
	{
	  if (i >= new_indices.length ())
	    continue;
	  remapped_idx = new_indices[i];
	  if (remapped_idx < 0)
	    continue;
	}
      else
	remapped_idx = i;

      parm = parm_decls[remapped_idx];

      gcc_checking_assert (parm);
      tree ddef = ssa_default_def (DECL_STRUCT_FUNCTION (node->decl), parm);

      if (!ddef || !is_gimple_reg (parm))
	continue;

      if (vr[i].known_p ())
	{
	  value_range tmp;
	  vr[i].get_vrange (tmp);

	  if (!tmp.undefined_p () && !tmp.varying_p ())
	    {
	      if (dump_file)
		{
		  fprintf (dump_file, "Setting value range of param %u "
			   "(now %i) ", i, remapped_idx);
		  tmp.dump (dump_file);
		  fprintf (dump_file, "]\n");
		}
	      set_range_info (ddef, tmp);

	      if (dump_file && (INTEGRAL_TYPE_P (TREE_TYPE (parm))
				|| POINTER_TYPE_P (TREE_TYPE (parm))))
		{
		  irange_bitmask bm = tmp.get_bitmask ();
		  if (!bm.unknown_p ())
		    {
		      fprintf (dump_file,
			       "Adjusting mask for param %u to ", i);
		      print_hex (bm.mask (), dump_file);
		      fprintf (dump_file, "\n");
		    }
		}
	    }
	}
    }
}

/* IPCP transformation phase doing propagation of aggregate values.  */

unsigned int
ipcp_transform_function (struct cgraph_node *node)
{
  struct ipa_func_body_info fbi;
  int param_count;

  gcc_checking_assert (cfun);
  gcc_checking_assert (current_function_decl);

  if (dump_file)
    fprintf (dump_file, "Modification phase of node %s\n",
	     node->dump_name ());

  ipcp_transformation *ts = ipcp_get_transformation_summary (node);
  if (!ts
      || (vec_safe_is_empty (ts->m_agg_values)
	  && vec_safe_is_empty (ts->m_vr)))
    return 0;

  ts->maybe_create_parm_idx_map (cfun->decl);
  ipcp_update_vr (node, ts);
  if (vec_safe_is_empty (ts->m_agg_values))
      return 0;
  param_count = count_formal_params (node->decl);
  if (param_count == 0)
    return 0;

  adjust_agg_replacement_values (node, ts);
  if (vec_safe_is_empty (ts->m_agg_values))
    {
      if (dump_file)
	fprintf (dump_file, "  All affected aggregate parameters were either "
		 "removed or converted into scalars, phase done.\n");
      return 0;
    }
  if (dump_file)
    {
      fprintf (dump_file, "     Aggregate replacements:");
      ipa_argagg_value_list avs (ts);
      avs.dump (dump_file);
    }

  fbi.node = node;
  fbi.info = NULL;
  fbi.bb_infos = vNULL;
  fbi.bb_infos.safe_grow_cleared (last_basic_block_for_fn (cfun), true);
  fbi.param_count = param_count;
  fbi.aa_walk_budget = opt_for_fn (node->decl, param_ipa_max_aa_steps);

  vec<ipa_param_descriptor, va_gc> *descriptors = NULL;
  vec_safe_grow_cleared (descriptors, param_count, true);
  ipa_populate_param_decls (node, *descriptors);
  bool modified_mem_access = false;
  calculate_dominance_info (CDI_DOMINATORS);
  ipcp_modif_dom_walker walker (&fbi, descriptors, ts, &modified_mem_access);
  walker.walk (ENTRY_BLOCK_PTR_FOR_FN (cfun));
  free_dominance_info (CDI_DOMINATORS);
  bool cfg_changed = walker.cleanup_eh ();

  int i;
  struct ipa_bb_info *bi;
  FOR_EACH_VEC_ELT (fbi.bb_infos, i, bi)
    free_ipa_bb_info (bi);
  fbi.bb_infos.release ();

  ts->remove_argaggs_if ([](const ipa_argagg_value &v)
    {
      return v.killed;
    });

  vec_free (descriptors);
  if (cfg_changed)
    delete_unreachable_blocks_update_callgraph (node, false);

  return modified_mem_access ? TODO_update_ssa_only_virtuals : 0;
}

/* Record that current function return value range is VAL.  */

void
ipa_record_return_value_range (value_range val)
{
  ipa_record_return_value_range_1
	  (cgraph_node::get (current_function_decl), val);
}

/* Return true if value range of DECL is known and if so initialize RANGE.  */

bool
ipa_return_value_range (value_range &range, tree decl)
{
  cgraph_node *n = cgraph_node::get (decl);
  if (!n || !ipa_return_value_sum)
    return false;
  enum availability avail;
  n = n->ultimate_alias_target (&avail);
  if (avail < AVAIL_AVAILABLE)
    return false;
  if (n->decl != decl && !useless_type_conversion_p (TREE_TYPE (decl), TREE_TYPE (n->decl)))
    return false;
  ipa_return_value_summary *v = ipa_return_value_sum->get (n);
  if (!v)
    return false;
  v->vr->get_vrange (range);
  return true;
}

/* Reset all state within ipa-prop.cc so that we can rerun the compiler
   within the same process.  For use by toplev::finalize.  */

void
ipa_prop_cc_finalize (void)
{
  if (function_insertion_hook_holder)
    symtab->remove_cgraph_insertion_hook (function_insertion_hook_holder);
  function_insertion_hook_holder = NULL;

  if (ipa_edge_args_sum)
    ggc_delete (ipa_edge_args_sum);
  ipa_edge_args_sum = NULL;

  if (ipa_node_params_sum)
    ggc_delete (ipa_node_params_sum);
  ipa_node_params_sum = NULL;
}

/* Return true if the two pass_through components of two jump functions are
   known to be equivalent.  AGG_JF denotes whether they are part of aggregate
   functions or not.  The function can be used before the IPA phase of IPA-CP
   or inlining because it cannot cope with refdesc changes these passes can
   carry out.  */

static bool
ipa_agg_pass_through_jf_equivalent_p (ipa_pass_through_data *ipt1,
				      ipa_pass_through_data *ipt2,
				      bool agg_jf)

{
  gcc_assert (agg_jf ||
	      (!ipt1->refdesc_decremented && !ipt2->refdesc_decremented));
  if (ipt1->operation != ipt2->operation
      || ipt1->formal_id != ipt2->formal_id
      || (!agg_jf && (ipt1->agg_preserved != ipt2->agg_preserved)))
    return false;
  if (ipt1->operation != NOP_EXPR
      && (TYPE_MAIN_VARIANT (ipt1->op_type)
	  != TYPE_MAIN_VARIANT (ipt2->op_type)))
    return false;
  if (((ipt1->operand != NULL_TREE) != (ipt2->operand != NULL_TREE))
      || (ipt1->operand
	  && !values_equal_for_ipcp_p (ipt1->operand, ipt2->operand)))
    return false;
  return true;
}

/* Return true if the two aggregate jump functions are known to be equivalent.
   The function can be used before the IPA phase of IPA-CP or inlining because
   it cannot cope with refdesc changes these passes can carry out.  */

static bool
ipa_agg_jump_functions_equivalent_p (ipa_agg_jf_item *ajf1,
				     ipa_agg_jf_item *ajf2)
{
  if (ajf1->offset != ajf2->offset
      || ajf1->jftype != ajf2->jftype
      || !types_compatible_p (ajf1->type, ajf2->type))
    return false;

  switch (ajf1->jftype)
    {
    case IPA_JF_CONST:
      if (!values_equal_for_ipcp_p (ajf1->value.constant,
				    ajf2->value.constant))
	return false;
      break;
    case IPA_JF_CONST_UNKNOWN_OFFSET:
      if (!values_equal_for_ipcp_p (ajf1->value.constant_unknown_offset,
				    ajf2->value.constant_unknown_offset))
	return false;
      break;
    case IPA_JF_PASS_THROUGH:
      {
	ipa_pass_through_data *ipt1 = &ajf1->value.pass_through;
	ipa_pass_through_data *ipt2 = &ajf2->value.pass_through;
	if (!ipa_agg_pass_through_jf_equivalent_p (ipt1, ipt2, true))
	  return false;
      }
      break;
    case IPA_JF_LOAD_AGG:
      {
	ipa_load_agg_data *ila1 = &ajf1->value.load_agg;
	ipa_load_agg_data *ila2 = &ajf2->value.load_agg;
	if (!ipa_agg_pass_through_jf_equivalent_p (&ila1->pass_through,
						   &ila2->pass_through, true))
	  return false;
	if (ila1->offset != ila2->offset
	    || ila1->by_ref != ila2->by_ref
	    || !types_compatible_p (ila1->type, ila2->type))
	  return false;
      }
      break;
    default:
	gcc_unreachable ();
    }
  return true;
}

/* Return true if the two jump functions are known to be equivalent.  The
   function can be used before the IPA phase of IPA-CP or inlining because it
   cannot cope with refdesc changes these passes can carry out.  */

bool
ipa_jump_functions_equivalent_p (ipa_jump_func *jf1, ipa_jump_func *jf2)
{
  if (jf1->type != jf2->type)
    return false;

  switch (jf1->type)
    {
    case IPA_JF_UNKNOWN:
      break;
    case IPA_JF_CONST:
      {
	tree cst1 = ipa_get_jf_constant (jf1);
	tree cst2 = ipa_get_jf_constant (jf2);
	if (!values_equal_for_ipcp_p (cst1, cst2))
	  return false;

	ipa_cst_ref_desc *rd1 = jfunc_rdesc_usable (jf1);
	ipa_cst_ref_desc *rd2 = jfunc_rdesc_usable (jf2);
	if (rd1 && rd2)
	  {
	    gcc_assert (rd1->refcount == 1
			&& rd2->refcount == 1);
	    gcc_assert (!rd1->next_duplicate && !rd2->next_duplicate);
	  }
	else if (rd1)
	  return false;
	else if (rd2)
	  return false;
      }
      break;
    case IPA_JF_CONST_UNKNOWN_OFFSET:
      if (!values_equal_for_ipcp_p (jf1->value.constant_unknown_offset,
				    jf2->value.constant_unknown_offset))
	return false;
      break;
    case IPA_JF_PASS_THROUGH:
      {
	ipa_pass_through_data *ipt1 = &jf1->value.pass_through;
	ipa_pass_through_data *ipt2 = &jf2->value.pass_through;
	if (!ipa_agg_pass_through_jf_equivalent_p (ipt1, ipt2, false))
	  return false;
      }
      break;
    case IPA_JF_ANCESTOR:
      {
	ipa_ancestor_jf_data *ia1 = &jf1->value.ancestor;
	ipa_ancestor_jf_data *ia2 = &jf2->value.ancestor;

	if (ia1->formal_id != ia2->formal_id
	    || ia1->agg_preserved != ia2->agg_preserved
	    || ia1->keep_null != ia2->keep_null
	    || ia1->offset != ia2->offset)
	  return false;
      }
      break;
    default:
      gcc_unreachable ();
    }

  if (((jf1->m_vr != nullptr) != (jf2->m_vr != nullptr))
      || (jf1->m_vr && !jf1->m_vr->equal_p (*jf2->m_vr)))
    return false;

  unsigned alen = vec_safe_length (jf1->agg.items);
  if (vec_safe_length (jf2->agg.items) != alen)
    return false;

  if (!alen)
    return true;

  if (jf1->agg.by_ref != jf2->agg.by_ref)
    return false;

  for (unsigned i = 0 ; i < alen; i++)
    if (!ipa_agg_jump_functions_equivalent_p (&(*jf1->agg.items)[i],
					      &(*jf2->agg.items)[i]))
      return false;

  return true;
}

#include "gt-ipa-prop.h"
