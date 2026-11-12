/* Backward propagation of indirect loads through PHIs.
   Copyright (C) 2007-2026 Free Software Foundation, Inc.
   Contributed by Richard Guenther <rguenther@suse.de>

This file is part of GCC.

GCC is free software; you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation; either version 3, or (at your option)
any later version.

GCC is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with GCC; see the file COPYING3.  If not see
<http://www.gnu.org/licenses/>.  */

#include "config.h"
#include "system.h"
#include "coretypes.h"
#include "backend.h"
#include "tree.h"
#include "gimple.h"
#include "tree-pass.h"
#include "ssa.h"
#include "gimple-pretty-print.h"
#include "fold-const.h"
#include "tree-eh.h"
#include "gimple-iterator.h"
#include "stor-layout.h"
#include "tree-ssa-loop.h"
#include "tree-cfg.h"
#include "tree-ssa-dce.h"
#include "cfgloop.h"

/* This pass propagates indirect loads through the PHI node for its
   address to make the load source possibly non-addressable and to
   allow for PHI optimization to trigger.

   For example the pass changes

     # addr_1 = PHI <&a, &b>
     tmp_1 = *addr_1;

   to

     # tmp_1 = PHI <a, b>

   but also handles more complex scenarios like

     D.2077_2 = &this_1(D)->a1;
     ...

     # b_12 = PHI <&c(2), D.2077_2(3)>
     D.2114_13 = *b_12;
     ...

     # b_15 = PHI <b_12(4), &b(5)>
     D.2080_5 = &this_1(D)->a0;
     ...

     # b_18 = PHI <D.2080_5(6), &c(7)>
     ...

     # b_21 = PHI <b_15(8), b_18(9)>
     D.2076_8 = *b_21;

   where the addresses loaded are defined by PHIs itself.
   The above happens for

     std::max(std::min(a0, c), std::min(std::max(a1, c), b))

   where this pass transforms it to a form later PHI optimization
   recognizes and transforms it to the simple

     D.2109_10 = this_1(D)->a1;
     D.2110_11 = c;
     D.2114_31 = MAX_EXPR <D.2109_10, D.2110_11>;
     D.2115_14 = b;
     D.2125_17 = MIN_EXPR <D.2115_14, D.2114_31>;
     D.2119_16 = this_1(D)->a0;
     D.2124_32 = MIN_EXPR <D.2110_11, D.2119_16>;
     D.2076_33 = MAX_EXPR <D.2125_17, D.2124_32>;

   The pass does a dominator walk processing loads using a basic-block
   local analysis and stores the result for use by transformations on
   dominated basic-blocks.  */


/* Structure to keep track of the value of a dereferenced PHI result
   and the virtual operand used for that dereference.  */

struct phiprop_d
{
  tree value;
  tree vuse;
};

/* Insert a new phi node for the dereference of PHI at basic_block
   BB with the virtual operands from USE_STMT. The vuse for
   the load will be set to OTHER_VUSE unless there is virtual op
   phi for BB.  */

static tree
phiprop_insert_phi (basic_block bb, gphi *phi, gimple *use_stmt,
		    struct phiprop_d *phivn, size_t n,
		    bitmap dce_ssa_names, tree other_vuse)
{
  tree res;
  gphi *new_phi = NULL;
  edge_iterator ei;
  edge e;
  tree phi_result = PHI_RESULT (phi);
  bitmap_set_bit (dce_ssa_names, SSA_NAME_VERSION (phi_result));

  gcc_assert (is_gimple_assign (use_stmt)
	      && gimple_assign_rhs_code (use_stmt) == MEM_REF);

  /* Build a new PHI node to replace the definition of
     the indirect reference lhs.  */
  res = gimple_assign_lhs (use_stmt);
  if (TREE_CODE (res) == SSA_NAME)
    new_phi = create_phi_node (res, bb);

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Inserting PHI for result of load ");
      print_gimple_stmt (dump_file, use_stmt, 0);
    }

  gphi *vphi = get_virtual_phi (bb);

  /* Add PHI arguments for each edge inserting loads of the
     addressable operands.  */
  FOR_EACH_EDGE (e, ei, bb->preds)
    {
      tree old_arg, new_var;
      gassign *tmp;
      location_t locus;

      old_arg = PHI_ARG_DEF_FROM_EDGE (phi, e);
      locus = gimple_phi_arg_location_from_edge (phi, e);
      while (TREE_CODE (old_arg) == SSA_NAME
	     && (SSA_NAME_VERSION (old_arg) >= n
	         || phivn[SSA_NAME_VERSION (old_arg)].value == NULL_TREE))
	{
	  gimple *def_stmt = SSA_NAME_DEF_STMT (old_arg);
	  old_arg = gimple_assign_rhs1 (def_stmt);
	  locus = gimple_location (def_stmt);
	}

      if (TREE_CODE (old_arg) == SSA_NAME)
	{
	  if (dump_file && (dump_flags & TDF_DETAILS))
	    {
	      fprintf (dump_file, "  for edge defining ");
	      print_generic_expr (dump_file, PHI_ARG_DEF_FROM_EDGE (phi, e));
	      fprintf (dump_file, " reusing PHI result ");
	      print_generic_expr (dump_file,
				  phivn[SSA_NAME_VERSION (old_arg)].value);
	      fprintf (dump_file, "\n");
	    }
	  /* Reuse a formerly created dereference.  */
	  new_var = phivn[SSA_NAME_VERSION (old_arg)].value;
	}
      else
	{
	  tree rhs = gimple_assign_rhs1 (use_stmt);
	  gcc_assert (TREE_CODE (old_arg) == ADDR_EXPR);
	  tree vuse = NULL_TREE;
	  if (TREE_CODE (res) == SSA_NAME)
	    {
	      new_var = make_ssa_name (TREE_TYPE (rhs));
	      if (vphi)
		vuse = PHI_ARG_DEF_FROM_EDGE (vphi, e);
	      else
		vuse = other_vuse;
	    }
	  else
	    /* For the aggregate copy case updating virtual operands
	       we'd have to possibly insert a virtual PHI and we have
	       to split the existing VUSE lifetime.  Leave that to
	       the generic SSA updating.  */
	    new_var = unshare_expr (res);
	  if (!is_gimple_min_invariant (old_arg))
	    old_arg = PHI_ARG_DEF_FROM_EDGE (phi, e);
	  else
	    old_arg = unshare_expr (old_arg);
	  tmp = gimple_build_assign (new_var,
				     fold_build2 (MEM_REF, TREE_TYPE (rhs),
						  old_arg,
						  TREE_OPERAND (rhs, 1)));
	  gimple_set_location (tmp, locus);
	  if (vuse)
	    gimple_set_vuse (tmp, vuse);

	  gsi_insert_on_edge (e, tmp);
	  update_stmt (tmp);

	  if (dump_file && (dump_flags & TDF_DETAILS))
	    {
	      fprintf (dump_file, "  for edge defining ");
	      print_generic_expr (dump_file, PHI_ARG_DEF_FROM_EDGE (phi, e));
	      fprintf (dump_file, " inserting load ");
	      print_gimple_stmt (dump_file, tmp, 0);
	    }
	}

      if (new_phi)
	add_phi_arg (new_phi, new_var, e, locus);
    }

  if (new_phi)
    {
      update_stmt (new_phi);

      if (dump_file && (dump_flags & TDF_DETAILS))
	print_gimple_stmt (dump_file, new_phi, 0);
    }

  return res;
}

/* Verify if *idx is available at *DATA.  */

static bool
chk_uses (tree, tree *idx, void *data)
{
  basic_block dom = (basic_block) data;
  if (TREE_CODE (*idx) == SSA_NAME)
    return (SSA_NAME_IS_DEFAULT_DEF (*idx)
	    || ! dominated_by_p (CDI_DOMINATORS,
				 gimple_bb (SSA_NAME_DEF_STMT (*idx)), dom));
  return true;
}

/* Check if we can move the loads from LOAD_STMT.
   This is when the virtual use is the same as the
   one active at the start of BB which we know either
   from its virtual PHI def (VPHI) or from the common
   incoming VUSE (up_vuse).  If neither is present
   make sure the def stmt of the virtual use is in a
   different basic block dominating BB.  When the def
   is an edge-inserted one we know it dominates us.
   Returns the vuse to use for the inserting.  NULL_TREE
   is returned when we can't do the insert.  */

static tree
can_handle_load (gimple *load_stmt,
		 basic_block bb,
		 gphi *vphi, tree up_vuse, bool aggregate)
{
  tree vuse = gimple_vuse (load_stmt);
  /* If the load does not have a store beforehand,
     then we can do the load in conditional. */
  if (SSA_NAME_IS_DEFAULT_DEF (vuse))
    {
      /* For loads that have no stores before, there should be no
	 vphi.  */
      gcc_checking_assert (!vphi);
      /* The common vuse is the same as the default or there is none. */
      gcc_checking_assert (!up_vuse || up_vuse == vuse);
      return vuse;
    }

  /* If we have a vphi, then that needs to be end point.
     If we have a common incoming vuse, that needs to be the end point.  */
  tree expected_vuse = NULL_TREE;
  if (vphi)
    expected_vuse = gimple_phi_result (vphi);
  else if (up_vuse)
    expected_vuse = up_vuse;
  /* Try to see if the store does not effect the load.  */
  gimple *other_store = SSA_NAME_DEF_STMT (vuse);
  /* For aggregates, skipping the store is too
     hard to handle as you need to check for loads
     and it is not worth the extra checks so just handle expected vuse
     and the dominated by case.   */
  if (aggregate)
    {
      /* If the vuse on the load is the same as the expected vuse,
	 there are no stores in between.  */
      if (vuse == expected_vuse)
	return vuse;
      if (expected_vuse)
	return NULL_TREE;
      if (gimple_bb (other_store) != bb
	  && dominated_by_p (CDI_DOMINATORS,
			     bb, gimple_bb (other_store)))
	return vuse;
      return NULL_TREE;
    }

  /* Skip over clobbers in the same bb as the use
     as they don't interfere with loads.  */
  while (!SSA_NAME_IS_DEFAULT_DEF (vuse)
	 && gimple_clobber_p (other_store)
	 && gimple_bb (other_store) == bb)
    {
      vuse = gimple_vuse (other_store);
      other_store = SSA_NAME_DEF_STMT (vuse);
    }
  /* If the load does not have a store beforehand,
     then we can do the load in conditional. */
  if (SSA_NAME_IS_DEFAULT_DEF (vuse))
    {
      /* For loads that have no stores before, there should be no
	 vphi.  */
      gcc_checking_assert (!vphi);
      /* The common vuse is the same as the default or there is none. */
      gcc_checking_assert (!up_vuse || up_vuse == vuse);
      return vuse;
    }

  /* If the vuse on the load is the same as the expected vuse,
     there are no stores in between.  */
  if (vuse == expected_vuse)
    return vuse;

  /* Only handling the case where the store is in the same
     bb as the phi.  */
  if (gimple_bb (other_store) == bb)
    {
      tree src = gimple_assign_rhs1 (load_stmt);
      ao_ref read;
      ao_ref_init (&read, src);
      if (stmt_may_clobber_ref_p_1 (other_store, &read, false))
	return NULL_TREE;
      vuse = gimple_vuse (other_store);
      /* If that skipped store was the first store in program,
	 then we can do the load conditional.  */
      if (SSA_NAME_IS_DEFAULT_DEF (vuse))
	{
	  /* For loads that have no stores before, there should be no
	     vphi.  */
	  gcc_checking_assert (!vphi);
	  /* The common vuse is the same as the default or there is none. */
	  gcc_checking_assert (!up_vuse || up_vuse == vuse);
	  return vuse;
	}
      other_store = SSA_NAME_DEF_STMT (vuse);
      /* If the new vuse (after skipping) is the same as expected
	 then that is the vuse to return.  */
      if (vuse == expected_vuse)
	return vuse;
      if (gimple_bb (other_store) == bb)
	return NULL_TREE;
    }

  /* If there was no an expected vuse then see if the vuse dominates the phi of
      the address.  */
  if (!expected_vuse
      && dominated_by_p (CDI_DOMINATORS,
			 bb, gimple_bb (other_store)))
    return vuse;

  return NULL_TREE;
}

/* Propagate between the phi node arguments of PHI in BB and phi result
   users.  For now this matches
        # p_2 = PHI <&x, &y>
      <Lx>:;
	p_3 = p_2;
	z_2 = *p_3;
   and converts it to
	# z_2 = PHI <x, y>
      <Lx>:;
   Returns true if a transformation was done and edge insertions
   need to be committed.  Global data PHIVN and N is used to track
   past transformation results.  VPHI is the virtual PHI node in BB
   if there is one.  We need to be especially careful here
   with aliasing issues as we are moving memory reads.  */

static bool
propagate_with_phi (basic_block bb, gphi *vphi, gphi *phi,
		    struct phiprop_d *phivn, size_t n, bitmap dce_ssa_names)
{
  tree ptr = PHI_RESULT (phi);
  gimple *use_stmt;
  tree res = NULL_TREE;
  gimple_stmt_iterator gsi;
  imm_use_iterator ui;
  use_operand_p arg_p, use;
  ssa_op_iter i;
  bool phi_inserted;
  bool changed;
  tree type = NULL_TREE;

  if (!POINTER_TYPE_P (TREE_TYPE (ptr))
      || (!is_gimple_reg_type (TREE_TYPE (TREE_TYPE (ptr)))
	  && TYPE_MODE (TREE_TYPE (TREE_TYPE (ptr))) == BLKmode))
    return false;

  tree up_vuse = NULL_TREE;
  bool canpossible_trap = false;
  /* Check if we can "cheaply" dereference all phi arguments.  */
  FOR_EACH_PHI_ARG (arg_p, phi, i, SSA_OP_USE)
    {
      tree arg = USE_FROM_PTR (arg_p);
      /* Walk the ssa chain until we reach a ssa name we already
	 created a value for or we reach a definition of the form
	 ssa_name_n = &var;  */
      while (TREE_CODE (arg) == SSA_NAME
	     && !SSA_NAME_IS_DEFAULT_DEF (arg)
	     && (SSA_NAME_VERSION (arg) >= n
	         || phivn[SSA_NAME_VERSION (arg)].value == NULL_TREE))
	{
	  gimple *def_stmt = SSA_NAME_DEF_STMT (arg);
	  if (!gimple_assign_single_p (def_stmt))
	    return false;
	  arg = gimple_assign_rhs1 (def_stmt);
	}
      if (TREE_CODE (arg) == ADDR_EXPR)
	{
	  tree decl = TREE_OPERAND (arg, 0);
	  if (!canpossible_trap)
	    canpossible_trap = tree_could_trap_p (decl);
	}
      /* When we have an SSA name see if we previously encountered a
	 dereference of it.  */
      else if (TREE_CODE (arg) == SSA_NAME
	       && SSA_NAME_VERSION (arg) < n
	       && phivn[SSA_NAME_VERSION (arg)].value != NULL_TREE
	       && (!type
		   || types_compatible_p
		       (type, TREE_TYPE (phivn[SSA_NAME_VERSION (arg)].value))))
	{
	  /* The dereference should be under the VUSE that's active in BB.
	     If the BB has no virtual PHI then record the common "incoming"
	     vuse.  */
	  if (vphi)
	    up_vuse = gimple_phi_arg_def (vphi, phi_arg_index_from_use (arg_p));
	  if (!up_vuse)
	    up_vuse = phivn[SSA_NAME_VERSION (arg)].vuse;
	  else if (up_vuse != phivn[SSA_NAME_VERSION (arg)].vuse)
	    return false;
	}
      else
	return false;
      if (!type
	  && TREE_CODE (arg) == SSA_NAME)
	type = TREE_TYPE (phivn[SSA_NAME_VERSION (arg)].value);
    }

  /* Find a dereferencing use.  First follow (single use) ssa
     copy chains for ptr.  */
  while (single_imm_use (ptr, &use, &use_stmt)
	 && gimple_assign_ssa_name_copy_p (use_stmt))
    ptr = gimple_assign_lhs (use_stmt);

  /* Replace the first dereference of *ptr if there is one and if we
     can move the loads to the place of the ptr phi node.  */
  phi_inserted = false;
  changed = false;
  auto_vec<gimple*> delayed_uses;
  FOR_EACH_IMM_USE_STMT (use_stmt, ui, ptr)
    {
      bool delay = false;

      /* Check whether this is a load of *ptr.  */
      auto assign = dyn_cast<gassign *> (use_stmt);
      if (!(assign
	    && gimple_assign_rhs_code (assign) == MEM_REF
	    && TREE_OPERAND (gimple_assign_rhs1 (assign), 0) == ptr
	    && integer_zerop (TREE_OPERAND (gimple_assign_rhs1 (assign), 1))
	    && (!type
		|| types_compatible_p
		     (TREE_TYPE (gimple_assign_lhs (assign)), type))
	    /* We cannot replace a load that may throw or is volatile.
	       For volatiles the transform can change the number of
	       executions if the load is inside a loop but the address
	       computations outside (PR91812).  We could relax this
	       if we guard against that appropriately.  For loads that can
	       throw we could relax things if the moved loads all are
	       known to not throw.  */
	    && !stmt_can_throw_internal (cfun, assign)
	    && !gimple_has_volatile_ops (assign)))
	continue;

      bool aggregate = false;
      if (!is_gimple_reg_type (TREE_TYPE (gimple_assign_lhs (assign))))
	aggregate = true;

      tree other_vuse;
      other_vuse = can_handle_load (use_stmt, bb, vphi, up_vuse, aggregate);
      if (!other_vuse)
	continue;

      if ((canpossible_trap || aggregate)
	  && !dom_info_available_p (cfun, CDI_POST_DOMINATORS))
	calculate_dominance_info (CDI_POST_DOMINATORS);

      /* Only replace loads in blocks that post-dominate the PHI node.  That
	 makes sure we don't end up speculating trapping loads or
	 aggregate stores won't happen speculating.  */
      if ((canpossible_trap || aggregate)
	  && !dominated_by_p (CDI_POST_DOMINATORS,
			      bb, gimple_bb (use_stmt)))
	delay = true;

      /* Amend the post-dominance check for SSA cycles, we need to
	 make sure each PHI result value is dereferenced.
	 We only want to delay this if we don't insert a phi.  */
      if (!(gimple_bb (use_stmt) == bb
	    || (!(bb->flags & BB_IRREDUCIBLE_LOOP)
		&& !(gimple_bb (use_stmt)->flags & BB_IRREDUCIBLE_LOOP)
		&& (bb->loop_father == gimple_bb (use_stmt)->loop_father
		    || flow_loop_nested_p (bb->loop_father,
					   gimple_bb (use_stmt)->loop_father)))))
	delay = true;

      /* Found a proper dereference with an aggregate copy.  Just
         insert aggregate copies on the edges instead.  */
      if (aggregate)
	{
	  /* aggregate copies are too hard to handled if delayed.  */
	  if (delay)
	    goto next;
	  if (!gimple_vdef (use_stmt))
	    goto next;

	  /* As we replicate the lhs on each incoming edge all
	     used SSA names have to be available there.  */
	  if (! for_each_index (gimple_assign_lhs_ptr (use_stmt),
				chk_uses,
				get_immediate_dominator (CDI_DOMINATORS,
							 gimple_bb (phi))))
	    goto next;

	  gimple *vuse_stmt;
	  imm_use_iterator vui;
	  use_operand_p vuse_p;
	  tree vuse = gimple_vuse (use_stmt);
	  /* In order to move the aggregate copies earlier, make sure
	     there are no statements that could read from memory
	     aliasing the lhs in between the start of bb and use_stmt.
	     As we require use_stmt to have a VDEF above, loads after
	     use_stmt will use a different virtual SSA_NAME.  When
	     we reach an edge inserted load the constraints we place
	     on processing guarantees that program order is preserved
	     so we can avoid checking those.  */
	  FOR_EACH_IMM_USE_FAST (vuse_p, vui, vuse)
	    {
	      vuse_stmt = USE_STMT (vuse_p);
	      if (vuse_stmt == use_stmt)
		continue;
	      if (!gimple_bb (vuse_stmt)
		  || !dominated_by_p (CDI_DOMINATORS,
				      gimple_bb (vuse_stmt), bb))
		continue;
	      if (ref_maybe_used_by_stmt_p (vuse_stmt,
					    gimple_assign_lhs (use_stmt)))
		goto next;
	    }

	  phiprop_insert_phi (bb, phi, use_stmt, phivn, n,
			      dce_ssa_names, other_vuse);

	  /* Remove old stmt. The phi and all of maybe its dependencies
	     will be removed later via simple_dce_from_worklist. */
	  gsi = gsi_for_stmt (use_stmt);
	  /* Unlinking the VDEF here is fine as we are sure that we process
	     stmts in execution order due to aggregate copies having VDEFs
	     and we emit loads on the edges in the very same order.
	     We get multiple copies (or intermediate register loads) handled
	     only by walking PHIs or immediate uses in a lucky order though,
	     so we could signal the caller to re-start iterating over PHIs
	     when we come here which would make it quadratic in the number
	     of PHIs.  */
	  unlink_stmt_vdef (use_stmt);
	  gsi_remove (&gsi, true);

	  changed = true;
	}
      /* Further replacements are easy, just make a copy out of the
	 load.  */
      else if (phi_inserted)
	{
	  gimple_assign_set_rhs1 (use_stmt, res);
	  update_stmt (use_stmt);
	  changed = true;
	}
      else if (delay)
	delayed_uses.safe_push (use_stmt);
      /* Found a proper dereference.  Insert a phi node if this
	 is the first load transformation.  */
      else
	{
	  tree vuse = gimple_vuse (use_stmt);
	  res = phiprop_insert_phi (bb, phi, use_stmt, phivn, n,
				    dce_ssa_names, other_vuse);
	  type = TREE_TYPE (res);

	  /* Remember the value we created for *ptr.  */
	  phivn[SSA_NAME_VERSION (ptr)].value = res;
	  phivn[SSA_NAME_VERSION (ptr)].vuse = vuse;

	  /* Remove old stmt.  The phi and all of maybe its dependencies
	     will be removed later via simple_dce_from_worklist. */
	  gsi = gsi_for_stmt (use_stmt);
	  gsi_remove (&gsi, true);

	  phi_inserted = true;
	  changed = true;
	}

next:;
      /* Continue searching for a proper dereference.  */
    }

  /* Update the delayed uses if there is any
     as now we know this is safe to do. */
  if (phi_inserted)
    for (auto use_stmt : delayed_uses)
      {
	/* The types must match of the inserted phi.  */
	if (!types_compatible_p (type, TREE_TYPE (gimple_assign_lhs (use_stmt))))
	  continue;
	gimple_assign_set_rhs1 (use_stmt, res);
	update_stmt (use_stmt);
      }

  return changed;
}

/* Main entry for phiprop pass.  */

namespace {

const pass_data pass_data_phiprop =
{
  GIMPLE_PASS, /* type */
  "phiprop", /* name */
  OPTGROUP_NONE, /* optinfo_flags */
  TV_TREE_PHIPROP, /* tv_id */
  ( PROP_cfg | PROP_ssa ), /* properties_required */
  0, /* properties_provided */
  0, /* properties_destroyed */
  0, /* todo_flags_start */
  0, /* todo_flags_finish */
};

class pass_phiprop : public gimple_opt_pass
{
public:
  pass_phiprop (gcc::context *ctxt)
    : gimple_opt_pass (pass_data_phiprop, ctxt)
  {}

  /* opt_pass methods: */
  opt_pass * clone () final override { return new pass_phiprop (m_ctxt); }
  bool gate (function *) final override { return flag_tree_phiprop; }
  unsigned int execute (function *) final override;

}; // class pass_phiprop

unsigned int
pass_phiprop::execute (function *fun)
{
  struct phiprop_d *phivn;
  bool did_something = false;
  basic_block bb;
  gphi_iterator gsi;
  unsigned i;
  size_t n;
  auto_bitmap dce_ssa_names;

  calculate_dominance_info (CDI_DOMINATORS);

  n = num_ssa_names;
  phivn = XCNEWVEC (struct phiprop_d, n);

  /* Walk the dominator tree in preorder.  */
  auto_vec<basic_block> bbs
  = get_all_dominated_blocks (CDI_DOMINATORS,
			      single_succ (ENTRY_BLOCK_PTR_FOR_FN (fun)));
  FOR_EACH_VEC_ELT (bbs, i, bb)
    {
      /* Since we're going to move dereferences across predecessor
         edges avoid blocks with abnormal predecessors.  */
      if (bb_has_abnormal_pred (bb))
	continue;
      gphi *vphi = get_virtual_phi (bb);
      for (gsi = gsi_start_phis (bb); !gsi_end_p (gsi); gsi_next (&gsi))
	did_something |= propagate_with_phi (bb, vphi, gsi.phi (),
					     phivn, n, dce_ssa_names);
    }

  if (did_something)
    {
      gsi_commit_edge_inserts ();
      simple_dce_from_worklist (dce_ssa_names);
    }

  free (phivn);

  free_dominance_info (CDI_POST_DOMINATORS);

  return did_something ? TODO_update_ssa_only_virtuals : 0;
}

} // anon namespace

gimple_opt_pass *
make_pass_phiprop (gcc::context *ctxt)
{
  return new pass_phiprop (ctxt);
}
