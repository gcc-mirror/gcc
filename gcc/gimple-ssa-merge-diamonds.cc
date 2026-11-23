/* Merge same-condition diamonds.
   Copyright The GNU Toolchain Authors.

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
#include "tree.h"
#include "gimple.h"
#include "cfghooks.h"
#include "tree-pass.h"
#include "ssa.h"
#include "fold-const.h"
#include "gimple-iterator.h"
#include "tree-cfg.h"
#include "tree-cfgcleanup.h"
#include "cfgloop.h"
#include "domwalk.h"
#include "tree-hash-traits.h"
#include "dbgcnt.h"

// Same-condition diamond merging.
//
// When a diamond tests the same condition as a dominating diamond, the
// first full threader removes the later branch by duplicating the blocks
// between the two diamonds, which hides both selects from if-conversion.
// If the later diamond only selects between values that are available at
// the earlier condition, this pass, which runs right before that threader,
// moves its PHIs to the earlier join instead, which leaves an empty diamond
// for CFG cleanup to remove.  For example
//
//   if (c)
//     ...
//   # x = PHI <a, b>
//   ...
//   if (c)
//     ;
//   # y = PHI <p, q>
//
// becomes
//
//   if (c)
//     ...
//   # x = PHI <a, b>
//   # y = PHI <p, q>
//   ...
//
// The moved PHI result becomes live from the earlier join, while its
// arguments are no longer needed after the earlier condition.  Either
// diamond can be a half diamond, where one outcome reaches the join
// directly.

// BB ends in a GIMPLE_COND.  Return true if both outcomes reach a common
// block JOIN with two predecessors through normal edges, each directly or
// through an arm block that has BB as its only predecessor and JOIN as its
// only successor.  In that case set *TRUE_E and *FALSE_E to the edges into
// JOIN on the true and the false path.

static bool
cond_diamond_p (basic_block bb, edge *true_e, edge *false_e)
{
  edge t, f;
  extract_true_false_edges_from_block (bb, &t, &f);
  if (single_pred_p (t->dest) && single_succ_p (t->dest))
    t = single_succ_edge (t->dest);
  if (single_pred_p (f->dest) && single_succ_p (f->dest))
    f = single_succ_edge (f->dest);
  // An arm that ends in a computed goto reaches JOIN through an abnormal
  // edge, for example.
  if (t->dest != f->dest
      || EDGE_COUNT (t->dest->preds) != 2
      || ((t->flags | f->flags) & EDGE_COMPLEX))
    return false;
  *true_e = t;
  *false_e = f;
  return true;
}

// Return true if the value VAL is available at the end of BB.

static bool
available_at_p (tree val, basic_block bb)
{
  if (TREE_CODE (val) != SSA_NAME || SSA_NAME_IS_DEFAULT_DEF (val))
    return true;
  return dominated_by_p (CDI_DOMINATORS, bb,
			 gimple_bb (SSA_NAME_DEF_STMT (val)));
}

// Move the debug binds of the empty arm ARM to the start of JOIN and reset
// them, because they hold only on the path through ARM.  Remove the other
// statements of ARM, such as debug markers, which also describe only that
// path.

static void
reset_arm_debug_stmts (basic_block arm, basic_block join)
{
  gimple_stmt_iterator to = gsi_after_labels (join);
  for (gimple_stmt_iterator from = gsi_after_labels (arm); !gsi_end_p (from);)
    {
      gimple *stmt = gsi_stmt (from);
      if (gimple_debug_bind_p (stmt))
	{
	  gimple_debug_bind_reset_value (stmt);
	  update_stmt (stmt);
	  gsi_move_before (&from, &to);
	}
      else
	gsi_remove (&from, true);
    }
}

namespace {

// A diamond headed by the GIMPLE_COND that ends BB.  T and F are the edges
// into its join on the paths where the condition that keys the diamond is
// true and false.

struct cond_diamond
{
  basic_block bb;
  edge t;
  edge f;
};

// Try to merge diamond D2 into the dominating diamond D1, which tests the
// same condition as D2 or its inverse.  Return true on success, in which
// case the non-virtual PHIs of the join of D2 have moved to the join of D1
// and D2 is an empty diamond.

bool
merge_cond_diamond (const cond_diamond &d2, const cond_diamond &d1)
{
  basic_block b2 = d2.bb;
  edge t2 = d2.t;
  edge f2 = d2.f;
  // The arms of D2 must be empty, so that D2 becomes an empty diamond.
  if ((t2->src != b2 && !empty_block_p (t2->src))
      || (f2->src != b2 && !empty_block_p (f2->src)))
    return false;

  basic_block join1 = d1.t->dest;
  basic_block join2 = t2->dest;
  // Every path from D1 to B2 passes JOIN1, so JOIN1 dominates all uses of
  // the moved PHI results.
  gcc_checking_assert (dominated_by_p (CDI_DOMINATORS, b2, join1)
		       && join1 != join2);

  // The arguments of a moved PHI must be available at D1.  Its result
  // becomes live from JOIN1, which must not extend an abnormal live range.
  for (gphi_iterator gsi = gsi_start_nonvirtual_phis (join2); !gsi_end_p (gsi);
       gsi_next_nonvirtual_phi (&gsi))
    {
      gphi *phi = gsi.phi ();
      if (SSA_NAME_OCCURS_IN_ABNORMAL_PHI (gimple_phi_result (phi))
	  || !available_at_p (gimple_phi_arg_def_from_edge (phi, t2), d1.bb)
	  || !available_at_p (gimple_phi_arg_def_from_edge (phi, f2), d1.bb))
	return false;
    }

  if (!dbg_cnt (cond_diamond_merge))
    return false;

  if (dump_file && (dump_flags & TDF_DETAILS))
    fprintf (dump_file, "Merging diamond bb%d into same-condition diamond "
	     "bb%d\n", b2->index, d1.bb->index);

  if (t2->src != b2)
    reset_arm_debug_stmts (t2->src, join2);
  if (f2->src != b2)
    reset_arm_debug_stmts (f2->src, join2);

  // Move the non-virtual PHIs and keep their results.  Reset their
  // flow-sensitive information, which may depend on conditions between the
  // joins.
  for (gphi_iterator gsi = gsi_start_phis (join2); !gsi_end_p (gsi);)
    {
      gphi *phi = gsi.phi ();
      tree res = gimple_phi_result (phi);
      if (virtual_operand_p (res))
	{
	  gsi_next (&gsi);
	  continue;
	}
      tree t = gimple_phi_arg_def_from_edge (phi, t2);
      tree f = gimple_phi_arg_def_from_edge (phi, f2);
      location_t tloc = gimple_phi_arg_location_from_edge (phi, t2);
      location_t floc = gimple_phi_arg_location_from_edge (phi, f2);
      remove_phi_node (&gsi, false);
      reset_flow_sensitive_info (res);
      gphi *moved = create_phi_node (res, join1);
      add_phi_arg (moved, t, d1.t, tloc);
      add_phi_arg (moved, f, d1.f, floc);
    }
  return true;
}

// Walk the dominator tree and merge each diamond into the nearest
// dominating diamond of the same loop that tests the same condition or its
// inverse.  LIM hoists invariant selects out of a loop, and merging into an
// inner loop would compute the selects on each iteration.  The dominator
// children can be visited in any order, because each subtree restores the
// diamonds that it hides.

class cond_diamond_merger : public dom_walker
{
public:
  cond_diamond_merger ()
    : dom_walker (CDI_DOMINATORS, ALL_BLOCKS, (int *) (uintptr_t) -1)
  {}

  edge before_dom_children (basic_block) final override;
  void after_dom_children (basic_block) final override;

  // The number of merged diamonds.
  unsigned m_merged = 0;

private:
  // A condition is keyed by the number of its loop, its code and its
  // operands.
  typedef pair_hash <pair_hash <int_hash <int, -1, -2>,
				int_hash <int, -1, -2>>,
		     pair_hash <tree_operand_hash, tree_operand_hash>>
    cond_hash;

  // The innermost active diamond for each condition, which has a null
  // block if there is none.
  hash_map<cond_hash, cond_diamond> m_active;
  // A block whose diamond is active, the key of its condition, and the
  // diamond that it hides.
  struct hidden_diamond
  {
    basic_block bb;
    cond_hash::value_type key;
    cond_diamond diamond;
  };
  auto_vec<hidden_diamond> m_hidden;

  // Make D the active diamond for KEY and hide the previous one.
  void record (const cond_hash::value_type &key, const cond_diamond &d)
  {
    cond_diamond &active = m_active.get_or_insert (key);
    m_hidden.safe_push ({ d.bb, key, active });
    active = d;
  }
};

// Merge the diamond that BB heads, if any, into the active diamond for its
// condition.  Otherwise make it the active diamond for its condition, and
// with its arms swapped for the inverse condition, while visiting the blocks
// that BB dominates.  DOM records conditions and their inverses the same way.

edge
cond_diamond_merger::before_dom_children (basic_block bb)
{
  gcond *cond = safe_dyn_cast <gcond *> (*gsi_last_bb (bb));
  cond_diamond d;
  if (!cond || !cond_diamond_p (bb, &d.t, &d.f))
    return NULL;

  d.bb = bb;
  tree lhs = gimple_cond_lhs (cond);
  tree rhs = gimple_cond_rhs (cond);
  auto key = [&] (tree_code code)
    {
      return cond_hash::value_type (std::make_pair (bb->loop_father->num,
						    code),
				    std::make_pair (lhs, rhs));
    };
  tree_code code = gimple_cond_code (cond);
  cond_diamond *active = m_active.get (key (code));
  if (active && active->bb && merge_cond_diamond (d, *active))
    {
      m_merged++;
      return NULL;
    }

  record (key (code), d);
  tree_code inv_code = invert_tree_comparison (code, HONOR_NANS (lhs));
  if (inv_code != ERROR_MARK)
    record (key (inv_code), { bb, d.f, d.t });
  return NULL;
}

// Make the diamonds that BB hides active again.

void
cond_diamond_merger::after_dom_children (basic_block bb)
{
  while (!m_hidden.is_empty () && m_hidden.last ().bb == bb)
    {
      hidden_diamond hidden = m_hidden.pop ();
      *m_active.get (hidden.key) = hidden.diamond;
    }
}

} // namespace {

// Merge same-condition diamonds in FUN.  Return true if any diamond was
// merged, in which case the CFG must be cleaned up to remove the empty
// diamonds.

static bool
merge_cond_diamonds (function *fun)
{
  calculate_dominance_info (CDI_DOMINATORS);
  cond_diamond_merger merger;
  merger.walk (ENTRY_BLOCK_PTR_FOR_FN (fun));
  statistics_counter_event (fun, "Same-condition diamonds merged",
			    merger.m_merged);
  return merger.m_merged != 0;
}

namespace {

const pass_data pass_data_merge_diamonds =
{
  GIMPLE_PASS, /* type */
  "mergediam", /* name */
  OPTGROUP_NONE, /* optinfo_flags */
  TV_TREE_MERGE_DIAMONDS, /* tv_id */
  PROP_cfg | PROP_ssa, /* properties_required */
  0, /* properties_provided */
  0, /* properties_destroyed */
  0, /* todo_flags_start */
  0, /* todo_flags_finish */
};

class pass_merge_diamonds : public gimple_opt_pass
{
public:
  pass_merge_diamonds (gcc::context *ctxt)
    : gimple_opt_pass (pass_data_merge_diamonds, ctxt)
  {}

  /* opt_pass methods: */
  bool gate (function *) final override
  {
    return flag_thread_jumps && flag_expensive_optimizations && !optimize_debug;
  }
  unsigned int execute (function *) final override;
}; // class pass_merge_diamonds

// Set up the loop tree as the first full threader does: a loop preheader
// gives a diamond just before the loop a join of its own.  Clean up the CFG
// before releasing the loop tree, so that the cleanup keeps the preheaders
// and simple latches.

unsigned int
pass_merge_diamonds::execute (function *fun)
{
  loop_optimizer_init (LOOPS_HAVE_PREHEADERS | LOOPS_HAVE_SIMPLE_LATCHES);
  if (merge_cond_diamonds (fun))
    cleanup_tree_cfg ();
  loop_optimizer_finalize ();
  return 0;
}

} // anon namespace

gimple_opt_pass *
make_pass_merge_diamonds (gcc::context *ctxt)
{
  return new pass_merge_diamonds (ctxt);
}
