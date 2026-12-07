/* Forward propagation of expressions for single use variables.
   Copyright (C) 2004-2026 Free Software Foundation, Inc.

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
#include "rtl.h"
#include "tree.h"
#include "gimple.h"
#include "cfghooks.h"
#include "tree-pass.h"
#include "ssa.h"
#include "expmed.h"
#include "optabs-query.h"
#include "gimple-pretty-print.h"
#include "fold-const.h"
#include "stor-layout.h"
#include "gimple-iterator.h"
#include "gimple-fold.h"
#include "tree-eh.h"
#include "gimplify.h"
#include "gimplify-me.h"
#include "tree-cfg.h"
#include "expr.h"
#include "tree-dfa.h"
#include "tree-ssa-propagate.h"
#include "tree-ssa-dom.h"
#include "tree-ssa-strlen.h"
#include "builtins.h"
#include "tree-cfgcleanup.h"
#include "cfganal.h"
#include "optabs-tree.h"
#include "insn-config.h"
#include "recog.h"
#include "cfgloop.h"
#include "tree-vectorizer.h"
#include "tree-vector-builder.h"
#include "vec-perm-indices.h"
#include "internal-fn.h"
#include "cgraph.h"
#include "tree-ssa.h"
#include "gimple-range.h"
#include "tree-ssa-dce.h"
#include "tree-ssa-math-opts.h"

/* This pass propagates the RHS of assignment statements into use
   sites of the LHS of the assignment.  It's basically a specialized
   form of tree combination.   It is hoped all of this can disappear
   when we have a generalized tree combiner.

   One class of common cases we handle is forward propagating a single use
   variable into a COND_EXPR.

     bb0:
       x = a COND b;
       if (x) goto ... else goto ...

   Will be transformed into:

     bb0:
       if (a COND b) goto ... else goto ...

   Similarly for the tests (x == 0), (x != 0), (x == 1) and (x != 1).

   Or (assuming c1 and c2 are constants):

     bb0:
       x = a + c1;
       if (x EQ/NEQ c2) goto ... else goto ...

   Will be transformed into:

     bb0:
        if (a EQ/NEQ (c2 - c1)) goto ... else goto ...

   Similarly for x = a - c1.

   Or

     bb0:
       x = !a
       if (x) goto ... else goto ...

   Will be transformed into:

     bb0:
        if (a == 0) goto ... else goto ...

   Similarly for the tests (x == 0), (x != 0), (x == 1) and (x != 1).
   For these cases, we propagate A into all, possibly more than one,
   COND_EXPRs that use X.

   Or

     bb0:
       x = (typecast) a
       if (x) goto ... else goto ...

   Will be transformed into:

     bb0:
        if (a != 0) goto ... else goto ...

   (Assuming a is an integral type and x is a boolean or x is an
    integral and a is a boolean.)

   Similarly for the tests (x == 0), (x != 0), (x == 1) and (x != 1).
   For these cases, we propagate A into all, possibly more than one,
   COND_EXPRs that use X.

   In addition to eliminating the variable and the statement which assigns
   a value to the variable, we may be able to later thread the jump without
   adding insane complexity in the dominator optimizer.

   Also note these transformations can cascade.  We handle this by having
   a worklist of COND_EXPR statements to examine.  As we make a change to
   a statement, we put it back on the worklist to examine on the next
   iteration of the main loop.

   A second class of propagation opportunities arises for ADDR_EXPR
   nodes.

     ptr = &x->y->z;
     res = *ptr;

   Will get turned into

     res = x->y->z;

   Or
     ptr = (type1*)&type2var;
     res = *ptr

   Will get turned into (if type1 and type2 are the same size
   and neither have volatile on them):
     res = VIEW_CONVERT_EXPR<type1>(type2var)

   Or

     ptr = &x[0];
     ptr2 = ptr + <constant>;

   Will get turned into

     ptr2 = &x[constant/elementsize];

  Or

     ptr = &x[0];
     offset = index * element_size;
     offset_p = (pointer) offset;
     ptr2 = ptr + offset_p

  Will get turned into:

     ptr2 = &x[index];

  Or
    ssa = (int) decl
    res = ssa & 1

  Provided that decl has known alignment >= 2, will get turned into

    res = 0

  We also propagate casts into SWITCH_EXPR and COND_EXPR conditions to
  allow us to remove the cast and {NOT_EXPR,NEG_EXPR} into a subsequent
  {NOT_EXPR,NEG_EXPR}.

   This will (of course) be extended as other needs arise.  */

/* Data structure that contains simplifiable vectorized permute sequences.
   See recognise_vec_perm_simplify_seq () for a description of the sequence.  */

struct _vec_perm_simplify_seq
{
  /* Defining stmts of vectors in the sequence.  */
  gassign *v_1_stmt;
  gassign *v_2_stmt;
  gassign *v_x_stmt;
  gassign *v_y_stmt;
  /* Final permute statement.  */
  gassign *stmt;
  /* New selector indices for stmt.  */
  tree new_sel;
  /* Elements of each vector and selector.  */
  unsigned int nelts;
};
typedef struct _vec_perm_simplify_seq *vec_perm_simplify_seq;

static bool forward_propagate_addr_expr (tree, tree, bool);

/* Set to true if we delete dead edges during the optimization.  */
static bool cfg_changed;

static tree rhs_to_tree (tree type, gimple *stmt);

static bitmap to_purge;

/* Const-and-copy lattice.  */
static vec<tree> lattice;

/* Set the lattice entry for NAME to VAL.  */
static void
fwprop_set_lattice_val (tree name, tree val)
{
  if (TREE_CODE (name) == SSA_NAME)
    {
      if (SSA_NAME_VERSION (name) >= lattice.length ())
	{
	  lattice.reserve (num_ssa_names - lattice.length ());
	  lattice.quick_grow_cleared (num_ssa_names);
	}
      lattice[SSA_NAME_VERSION (name)] = val;
      /* As this now constitutes a copy duplicate points-to
	 and range info appropriately.  */
      if (TREE_CODE (val) == SSA_NAME)
	maybe_duplicate_ssa_info_at_copy (name, val);
    }
}

/* Invalidate the lattice entry for NAME, done when releasing SSA names.  */
static void
fwprop_invalidate_lattice (tree name)
{
  if (name
      && TREE_CODE (name) == SSA_NAME
      && SSA_NAME_VERSION (name) < lattice.length ())
    lattice[SSA_NAME_VERSION (name)] = NULL_TREE;
}

/* Get the statement we can propagate from into NAME skipping
   trivial copies.  Returns the statement which defines the
   propagation source or NULL_TREE if there is no such one.
   If SINGLE_USE_ONLY is set considers only sources which have
   a single use chain up to NAME.  If SINGLE_USE_P is non-null,
   it is set to whether the chain to NAME is a single use chain
   or not.  SINGLE_USE_P is not written to if SINGLE_USE_ONLY is set.  */

static gimple *
get_prop_source_stmt (tree name, bool single_use_only, bool *single_use_p)
{
  bool single_use = true;

  do {
    gimple *def_stmt = SSA_NAME_DEF_STMT (name);

    if (!has_single_use (name))
      {
	single_use = false;
	if (single_use_only)
	  return NULL;
      }

    /* If name is defined by a PHI node or is the default def, bail out.  */
    if (!is_gimple_assign (def_stmt))
      return NULL;

    /* If def_stmt is a simple copy, continue looking.  */
    if (gimple_assign_rhs_code (def_stmt) == SSA_NAME)
      name = gimple_assign_rhs1 (def_stmt);
    else
      {
	if (!single_use_only && single_use_p)
	  *single_use_p = single_use;

	return def_stmt;
      }
  } while (1);
}

/* Checks if the destination ssa name in DEF_STMT can be used as
   propagation source.  Returns true if so, otherwise false.  */

static bool
can_propagate_from (gimple *def_stmt)
{
  gcc_assert (is_gimple_assign (def_stmt));

  /* If the rhs has side-effects we cannot propagate from it.  */
  if (gimple_has_volatile_ops (def_stmt))
    return false;

  /* If the rhs is a load we cannot propagate from it.  */
  if (TREE_CODE_CLASS (gimple_assign_rhs_code (def_stmt)) == tcc_reference
      || TREE_CODE_CLASS (gimple_assign_rhs_code (def_stmt)) == tcc_declaration)
    return false;

  /* Constants can be always propagated.  */
  if (gimple_assign_single_p (def_stmt)
      && is_gimple_min_invariant (gimple_assign_rhs1 (def_stmt)))
    return true;

  /* We cannot propagate ssa names that occur in abnormal phi nodes.  */
  if (stmt_references_abnormal_ssa_name (def_stmt))
    return false;

  /* If the definition is a conversion of a pointer to a function type,
     then we cannot apply optimizations as some targets require
     function pointers to be canonicalized and in this case this
     optimization could eliminate a necessary canonicalization.  */
  if (CONVERT_EXPR_CODE_P (gimple_assign_rhs_code (def_stmt)))
    {
      tree rhs = gimple_assign_rhs1 (def_stmt);
      if (FUNCTION_POINTER_TYPE_P (TREE_TYPE (rhs)))
        return false;
    }

  return true;
}

/* Remove a chain of dead statements starting at the definition of
   NAME.  The chain is linked via the first operand of the defining statements.
   If NAME was replaced in its only use then this function can be used
   to clean up dead stmts.  The function handles already released SSA
   names gracefully.  */

static void
remove_prop_source_from_use (tree name)
{
  gimple_stmt_iterator gsi;
  gimple *stmt;

  do {
    basic_block bb;

    if (SSA_NAME_IN_FREE_LIST (name)
	|| SSA_NAME_IS_DEFAULT_DEF (name)
	|| !has_zero_uses (name))
      break;

    stmt = SSA_NAME_DEF_STMT (name);
    if (gimple_code (stmt) == GIMPLE_PHI
	|| gimple_has_side_effects (stmt))
      break;

    bb = gimple_bb (stmt);
    gsi = gsi_for_stmt (stmt);
    unlink_stmt_vdef (stmt);
    if (gsi_remove (&gsi, true))
      bitmap_set_bit (to_purge, bb->index);
    fwprop_invalidate_lattice (gimple_get_lhs (stmt));
    release_defs (stmt);

    name = is_gimple_assign (stmt) ? gimple_assign_rhs1 (stmt) : NULL_TREE;
  } while (name && TREE_CODE (name) == SSA_NAME);

}

/* Return the rhs of a gassign *STMT in a form of a single tree,
   converted to type TYPE.

   This should disappear, but is needed so we can combine expressions and use
   the fold() interfaces. Long term, we need to develop folding and combine
   routines that deal with gimple exclusively . */

static tree
rhs_to_tree (tree type, gimple *stmt)
{
  location_t loc = gimple_location (stmt);
  enum tree_code code = gimple_assign_rhs_code (stmt);
  switch (get_gimple_rhs_class (code))
    {
    case GIMPLE_TERNARY_RHS:
      return fold_build3_loc (loc, code, type, gimple_assign_rhs1 (stmt),
			      gimple_assign_rhs2 (stmt),
			      gimple_assign_rhs3 (stmt));
    case GIMPLE_BINARY_RHS:
      return fold_build2_loc (loc, code, type, gimple_assign_rhs1 (stmt),
			      gimple_assign_rhs2 (stmt));
    case GIMPLE_UNARY_RHS:
      return build1 (code, type, gimple_assign_rhs1 (stmt));
    case GIMPLE_SINGLE_RHS:
      return gimple_assign_rhs1 (stmt);
    default:
      gcc_unreachable ();
    }
}

/* Combine OP0 CODE OP1 in the context of a COND_EXPR.  Returns
   the folded result in a form suitable for COND_EXPR_COND or
   NULL_TREE, if there is no suitable simplified form.  If
   INVARIANT_ONLY is true only gimple_min_invariant results are
   considered simplified.  */

static tree
combine_cond_expr_cond (gimple *stmt, enum tree_code code, tree type,
			tree op0, tree op1, bool invariant_only)
{
  tree t;

  gcc_assert (TREE_CODE_CLASS (code) == tcc_comparison);

  t = fold_binary_loc (gimple_location (stmt), code, type, op0, op1);
  if (!t)
    return NULL_TREE;

  /* Require that we got a boolean type out if we put one in.  */
  gcc_assert (TREE_CODE (TREE_TYPE (t)) == TREE_CODE (type));

  /* Canonicalize the combined condition for use in a COND_EXPR.  */
  t = canonicalize_cond_expr_cond (t);

  /* Bail out if we required an invariant but didn't get one.  */
  if (!t || (invariant_only && !is_gimple_min_invariant (t)))
    return NULL_TREE;

  return t;
}

/* Combine the comparison OP0 CODE OP1 at LOC with the defining statements
   of its operand.  Return a new comparison tree or NULL_TREE if there
   were no simplifying combines.  */

static tree
forward_propagate_into_comparison_1 (gimple *stmt,
				     enum tree_code code, tree type,
				     tree op0, tree op1)
{
  tree tmp = NULL_TREE;
  tree rhs0 = NULL_TREE, rhs1 = NULL_TREE;
  bool single_use0_p = false, single_use1_p = false;

  /* For comparisons use the first operand, that is likely to
     simplify comparisons against constants.  */
  if (TREE_CODE (op0) == SSA_NAME)
    {
      gimple *def_stmt = get_prop_source_stmt (op0, false, &single_use0_p);
      if (def_stmt && can_propagate_from (def_stmt))
	{
	  enum tree_code def_code = gimple_assign_rhs_code (def_stmt);
	  bool invariant_only_p = !single_use0_p;

	  rhs0 = rhs_to_tree (TREE_TYPE (op1), def_stmt);

	  /* Always combine comparisons or conversions from booleans.  */
	  if (TREE_CODE (op1) == INTEGER_CST
	      && ((CONVERT_EXPR_CODE_P (def_code)
		   && TREE_CODE (TREE_TYPE (TREE_OPERAND (rhs0, 0)))
		      == BOOLEAN_TYPE)
		  || TREE_CODE_CLASS (def_code) == tcc_comparison))
	    invariant_only_p = false;

	  tmp = combine_cond_expr_cond (stmt, code, type,
					rhs0, op1, invariant_only_p);
	  if (tmp)
	    return tmp;
	}
    }

  /* If that wasn't successful, try the second operand.  */
  if (TREE_CODE (op1) == SSA_NAME)
    {
      gimple *def_stmt = get_prop_source_stmt (op1, false, &single_use1_p);
      if (def_stmt && can_propagate_from (def_stmt))
	{
	  rhs1 = rhs_to_tree (TREE_TYPE (op0), def_stmt);
	  tmp = combine_cond_expr_cond (stmt, code, type,
					op0, rhs1, !single_use1_p);
	  if (tmp)
	    return tmp;
	}
    }

  /* If that wasn't successful either, try both operands.  */
  if (rhs0 != NULL_TREE
      && rhs1 != NULL_TREE)
    tmp = combine_cond_expr_cond (stmt, code, type,
				  rhs0, rhs1,
				  !(single_use0_p && single_use1_p));

  return tmp;
}

/* Propagate from the ssa name definition statements of the assignment
   from a comparison at *GSI into the conditional if that simplifies it.
   Returns true if the stmt was modified.  */

static bool
forward_propagate_into_comparison (gimple_stmt_iterator *gsi)
{
  gimple *stmt = gsi_stmt (*gsi);
  tree tmp;
  tree type = TREE_TYPE (gimple_assign_lhs (stmt));
  tree rhs1 = gimple_assign_rhs1 (stmt);
  tree rhs2 = gimple_assign_rhs2 (stmt);

  /* Combine the comparison with defining statements.  */
  tmp = forward_propagate_into_comparison_1 (stmt,
					     gimple_assign_rhs_code (stmt),
					     type, rhs1, rhs2);
  if (tmp && useless_type_conversion_p (type, TREE_TYPE (tmp)))
    {
      if (dump_file)
	{
	  fprintf (dump_file, "  Replaced '");
	  print_gimple_expr (dump_file, stmt, 0);
	  fprintf (dump_file, "' with '");
	  print_generic_expr (dump_file, tmp);
	  fprintf (dump_file, "'\n");
	}
      gimple_assign_set_rhs_from_tree (gsi, tmp);
      fold_stmt (gsi);
      update_stmt (gsi_stmt (*gsi));

      if (TREE_CODE (rhs1) == SSA_NAME)
	remove_prop_source_from_use (rhs1);
      if (TREE_CODE (rhs2) == SSA_NAME)
	remove_prop_source_from_use (rhs2);
      return true;
    }

  return false;
}

/* Propagate from the ssa name definition statements of COND_EXPR
   in GIMPLE_COND statement STMT into the conditional if that simplifies it.
   Returns zero if no statement was changed, one if there were
   changes and two if cfg_cleanup needs to run.  */

static int
forward_propagate_into_gimple_cond (gcond *stmt)
{
  tree tmp;
  enum tree_code code = gimple_cond_code (stmt);
  tree rhs1 = gimple_cond_lhs (stmt);
  tree rhs2 = gimple_cond_rhs (stmt);

  /* GIMPLE_COND will always be a comparison.  */
  gcc_assert (TREE_CODE_CLASS (gimple_cond_code (stmt)) == tcc_comparison);

  tmp = forward_propagate_into_comparison_1 (stmt, code,
					     boolean_type_node,
					     rhs1, rhs2);
  if (tmp
      && is_gimple_condexpr_for_cond (tmp))
    {
      if (dump_file)
	{
	  fprintf (dump_file, "  Replaced '");
	  print_gimple_expr (dump_file, stmt, 0);
	  fprintf (dump_file, "' with '");
	  print_generic_expr (dump_file, tmp);
	  fprintf (dump_file, "'\n");
	}

      gimple_cond_set_condition_from_tree (stmt, unshare_expr (tmp));
      update_stmt (stmt);

      if (TREE_CODE (rhs1) == SSA_NAME)
	remove_prop_source_from_use (rhs1);
      if (TREE_CODE (rhs2) == SSA_NAME)
	remove_prop_source_from_use (rhs2);
      return is_gimple_min_invariant (tmp) ? 2 : 1;
    }

  if (canonicalize_bool_cond (stmt, gimple_bb (stmt)))
    return 1;

  return 0;
}

/* We've just substituted an ADDR_EXPR into stmt.  Update all the
   relevant data structures to match.  */

static void
tidy_after_forward_propagate_addr (gimple *stmt)
{
  /* We may have turned a trapping insn into a non-trapping insn.  */
  if (maybe_clean_or_replace_eh_stmt (stmt, stmt))
    bitmap_set_bit (to_purge, gimple_bb (stmt)->index);

  if (TREE_CODE (gimple_assign_rhs1 (stmt)) == ADDR_EXPR)
     recompute_tree_invariant_for_addr_expr (gimple_assign_rhs1 (stmt));
}

/* NAME is a SSA_NAME representing DEF_RHS which is of the form
   ADDR_EXPR <whatever>.

   Try to forward propagate the ADDR_EXPR into the use USE_STMT.
   Often this will allow for removal of an ADDR_EXPR and INDIRECT_REF
   node or for recovery of array indexing from pointer arithmetic.

   Return true if the propagation was successful (the propagation can
   be not totally successful, yet things may have been changed).  */

static bool
forward_propagate_addr_expr_1 (tree name, tree def_rhs,
			       gimple_stmt_iterator *use_stmt_gsi,
			       bool single_use_p)
{
  tree lhs, rhs, rhs2, array_ref;
  gimple *use_stmt = gsi_stmt (*use_stmt_gsi);
  enum tree_code rhs_code;
  bool res = true;

  gcc_assert (TREE_CODE (def_rhs) == ADDR_EXPR);

  lhs = gimple_assign_lhs (use_stmt);
  rhs_code = gimple_assign_rhs_code (use_stmt);
  rhs = gimple_assign_rhs1 (use_stmt);

  /* Do not perform copy-propagation but recurse through copy chains.  */
  if (TREE_CODE (lhs) == SSA_NAME
      && rhs_code == SSA_NAME)
    return forward_propagate_addr_expr (lhs, def_rhs, single_use_p);

  /* The use statement could be a conversion.  Recurse to the uses of the
     lhs as copyprop does not copy through pointer to integer to pointer
     conversions and FRE does not catch all cases either.
     Treat the case of a single-use name and
     a conversion to def_rhs type separate, though.  */
  if (TREE_CODE (lhs) == SSA_NAME
      && CONVERT_EXPR_CODE_P (rhs_code))
    {
      /* If there is a point in a conversion chain where the types match
         so we can remove a conversion re-materialize the address here
	 and stop.  */
      if (single_use_p
	  && useless_type_conversion_p (TREE_TYPE (lhs), TREE_TYPE (def_rhs)))
	{
	  gimple_assign_set_rhs1 (use_stmt, unshare_expr (def_rhs));
	  gimple_assign_set_rhs_code (use_stmt, TREE_CODE (def_rhs));
	  return true;
	}

      /* Else recurse if the conversion preserves the address value.  */
      if ((INTEGRAL_TYPE_P (TREE_TYPE (lhs))
	   || POINTER_TYPE_P (TREE_TYPE (lhs)))
	  && (TYPE_PRECISION (TREE_TYPE (lhs))
	      >= TYPE_PRECISION (TREE_TYPE (def_rhs))))
	return forward_propagate_addr_expr (lhs, def_rhs, single_use_p);

      return false;
    }

  /* If this isn't a conversion chain from this on we only can propagate
     into compatible pointer contexts.  */
  if (!types_compatible_p (TREE_TYPE (name), TREE_TYPE (def_rhs)))
    return false;

  /* Propagate through constant pointer adjustments.  */
  if (TREE_CODE (lhs) == SSA_NAME
      && rhs_code == POINTER_PLUS_EXPR
      && rhs == name
      && TREE_CODE (gimple_assign_rhs2 (use_stmt)) == INTEGER_CST)
    {
      tree new_def_rhs;
      /* As we come here with non-invariant addresses in def_rhs we need
         to make sure we can build a valid constant offsetted address
	 for further propagation.  Simply rely on fold building that
	 and check after the fact.  */
      new_def_rhs = fold_build2 (MEM_REF, TREE_TYPE (TREE_TYPE (rhs)),
				 def_rhs,
				 fold_convert (ptr_type_node,
					       gimple_assign_rhs2 (use_stmt)));
      if (TREE_CODE (new_def_rhs) == MEM_REF
	  && !is_gimple_mem_ref_addr (TREE_OPERAND (new_def_rhs, 0)))
	return false;
      new_def_rhs = build1 (ADDR_EXPR, TREE_TYPE (rhs), new_def_rhs);

      /* Recurse.  If we could propagate into all uses of lhs do not
	 bother to replace into the current use but just pretend we did.  */
      if (forward_propagate_addr_expr (lhs, new_def_rhs, single_use_p))
	return true;

      if (useless_type_conversion_p (TREE_TYPE (lhs),
				     TREE_TYPE (new_def_rhs)))
	gimple_assign_set_rhs_with_ops (use_stmt_gsi, TREE_CODE (new_def_rhs),
					new_def_rhs);
      else if (is_gimple_min_invariant (new_def_rhs))
	gimple_assign_set_rhs_with_ops (use_stmt_gsi, NOP_EXPR, new_def_rhs);
      else
	return false;
      gcc_assert (gsi_stmt (*use_stmt_gsi) == use_stmt);
      update_stmt (use_stmt);
      return true;
    }

  /* Now strip away any outer COMPONENT_REF/ARRAY_REF nodes from the LHS.
     ADDR_EXPR will not appear on the LHS.  */
  tree *lhsp = gimple_assign_lhs_ptr (use_stmt);
  while (handled_component_p (*lhsp))
    lhsp = &TREE_OPERAND (*lhsp, 0);
  lhs = *lhsp;

  /* Now see if the LHS node is a MEM_REF using NAME.  If so,
     propagate the ADDR_EXPR into the use of NAME and fold the result.  */
  if (TREE_CODE (lhs) == MEM_REF
      && TREE_OPERAND (lhs, 0) == name)
    {
      tree def_rhs_base;
      poly_int64 def_rhs_offset;
      /* If the address is invariant we can always fold it.  */
      if ((def_rhs_base = get_addr_base_and_unit_offset (TREE_OPERAND (def_rhs, 0),
							 &def_rhs_offset)))
	{
	  poly_offset_int off = mem_ref_offset (lhs);
	  tree new_ptr;
	  off += def_rhs_offset;
	  if (TREE_CODE (def_rhs_base) == MEM_REF)
	    {
	      off += mem_ref_offset (def_rhs_base);
	      new_ptr = TREE_OPERAND (def_rhs_base, 0);
	    }
	  else
	    new_ptr = build_fold_addr_expr (def_rhs_base);
	  TREE_OPERAND (lhs, 0) = new_ptr;
	  TREE_OPERAND (lhs, 1)
	    = wide_int_to_tree (TREE_TYPE (TREE_OPERAND (lhs, 1)), off);
	  tidy_after_forward_propagate_addr (use_stmt);
	  /* Continue propagating into the RHS if this was not the only use.  */
	  if (single_use_p)
	    return true;
	}
      /* If the LHS is a plain dereference and the value type is the same as
         that of the pointed-to type of the address we can put the
	 dereferenced address on the LHS preserving the original alias-type.  */
      else if (integer_zerop (TREE_OPERAND (lhs, 1))
	       && ((gimple_assign_lhs (use_stmt) == lhs
		    && useless_type_conversion_p
		         (TREE_TYPE (TREE_OPERAND (def_rhs, 0)),
		          TREE_TYPE (gimple_assign_rhs1 (use_stmt))))
		   || types_compatible_p (TREE_TYPE (lhs),
					  TREE_TYPE (TREE_OPERAND (def_rhs, 0))))
	       /* Don't forward anything into clobber stmts if it would result
		  in the lhs no longer being a MEM_REF.  */
	       && (!gimple_clobber_p (use_stmt)
		   || TREE_CODE (TREE_OPERAND (def_rhs, 0)) == MEM_REF))
	{
	  tree *def_rhs_basep = &TREE_OPERAND (def_rhs, 0);
	  tree new_offset, new_base, saved, new_lhs;
	  while (handled_component_p (*def_rhs_basep))
	    def_rhs_basep = &TREE_OPERAND (*def_rhs_basep, 0);
	  saved = *def_rhs_basep;
	  if (TREE_CODE (*def_rhs_basep) == MEM_REF)
	    {
	      new_base = TREE_OPERAND (*def_rhs_basep, 0);
	      new_offset = fold_convert (TREE_TYPE (TREE_OPERAND (lhs, 1)),
					 TREE_OPERAND (*def_rhs_basep, 1));
	    }
	  else
	    {
	      new_base = build_fold_addr_expr (*def_rhs_basep);
	      new_offset = TREE_OPERAND (lhs, 1);
	    }
	  tree atype = TREE_TYPE (*def_rhs_basep);
	  if (TYPE_ALIGN (TREE_TYPE (lhs)) < TYPE_ALIGN (atype))
	    atype = build_aligned_type (atype, TYPE_ALIGN (TREE_TYPE (lhs)));
	  *def_rhs_basep = build2 (MEM_REF, atype, new_base, new_offset);
	  TREE_THIS_VOLATILE (*def_rhs_basep) = TREE_THIS_VOLATILE (lhs);
	  TREE_SIDE_EFFECTS (*def_rhs_basep) = TREE_SIDE_EFFECTS (lhs);
	  TREE_THIS_NOTRAP (*def_rhs_basep) = TREE_THIS_NOTRAP (lhs);
	  new_lhs = unshare_expr (TREE_OPERAND (def_rhs, 0));
	  *lhsp = new_lhs;
	  TREE_THIS_VOLATILE (new_lhs) = TREE_THIS_VOLATILE (lhs);
	  TREE_SIDE_EFFECTS (new_lhs) = TREE_SIDE_EFFECTS (lhs);
	  *def_rhs_basep = saved;
	  tidy_after_forward_propagate_addr (use_stmt);
	  /* Continue propagating into the RHS if this was not the
	     only use.  */
	  if (single_use_p)
	    return true;
	}
      else
	/* We can have a struct assignment dereferencing our name twice.
	   Note that we didn't propagate into the lhs to not falsely
	   claim we did when propagating into the rhs.  */
	res = false;
    }

  /* Strip away any outer COMPONENT_REF, ARRAY_REF or ADDR_EXPR
     nodes from the RHS.  */
  tree *rhsp = gimple_assign_rhs1_ptr (use_stmt);
  if (TREE_CODE (*rhsp) == ADDR_EXPR)
    rhsp = &TREE_OPERAND (*rhsp, 0);
  while (handled_component_p (*rhsp))
    rhsp = &TREE_OPERAND (*rhsp, 0);
  rhs = *rhsp;

  /* Now see if the RHS node is a MEM_REF using NAME.  If so,
     propagate the ADDR_EXPR into the use of NAME and fold the result.  */
  if (TREE_CODE (rhs) == MEM_REF
      && TREE_OPERAND (rhs, 0) == name)
    {
      tree def_rhs_base;
      poly_int64 def_rhs_offset;
      if ((def_rhs_base = get_addr_base_and_unit_offset (TREE_OPERAND (def_rhs, 0),
							 &def_rhs_offset)))
	{
	  poly_offset_int off = mem_ref_offset (rhs);
	  tree new_ptr;
	  off += def_rhs_offset;
	  if (TREE_CODE (def_rhs_base) == MEM_REF)
	    {
	      off += mem_ref_offset (def_rhs_base);
	      new_ptr = TREE_OPERAND (def_rhs_base, 0);
	    }
	  else
	    new_ptr = build_fold_addr_expr (def_rhs_base);
	  TREE_OPERAND (rhs, 0) = new_ptr;
	  TREE_OPERAND (rhs, 1)
	    = wide_int_to_tree (TREE_TYPE (TREE_OPERAND (rhs, 1)), off);
	  fold_stmt_inplace (use_stmt_gsi);
	  tidy_after_forward_propagate_addr (use_stmt);
	  return res;
	}
      /* If the RHS is a plain dereference and the value type is the same as
         that of the pointed-to type of the address we can put the
	 dereferenced address on the RHS preserving the original alias-type.  */
      else if (integer_zerop (TREE_OPERAND (rhs, 1))
	       && ((gimple_assign_rhs1 (use_stmt) == rhs
		    && useless_type_conversion_p
		         (TREE_TYPE (gimple_assign_lhs (use_stmt)),
		          TREE_TYPE (TREE_OPERAND (def_rhs, 0))))
		   || types_compatible_p (TREE_TYPE (rhs),
					  TREE_TYPE (TREE_OPERAND (def_rhs, 0)))))
	{
	  tree *def_rhs_basep = &TREE_OPERAND (def_rhs, 0);
	  tree new_offset, new_base, saved, new_rhs;
	  while (handled_component_p (*def_rhs_basep))
	    def_rhs_basep = &TREE_OPERAND (*def_rhs_basep, 0);
	  saved = *def_rhs_basep;
	  if (TREE_CODE (*def_rhs_basep) == MEM_REF)
	    {
	      new_base = TREE_OPERAND (*def_rhs_basep, 0);
	      new_offset = fold_convert (TREE_TYPE (TREE_OPERAND (rhs, 1)),
					 TREE_OPERAND (*def_rhs_basep, 1));
	    }
	  else
	    {
	      new_base = build_fold_addr_expr (*def_rhs_basep);
	      new_offset = TREE_OPERAND (rhs, 1);
	    }
	  tree atype = TREE_TYPE (*def_rhs_basep);
	  if (TYPE_ALIGN (TREE_TYPE (rhs)) < TYPE_ALIGN (atype))
	    atype = build_aligned_type (atype, TYPE_ALIGN (TREE_TYPE (rhs)));
	  *def_rhs_basep = build2 (MEM_REF, atype, new_base, new_offset);
	  TREE_THIS_VOLATILE (*def_rhs_basep) = TREE_THIS_VOLATILE (rhs);
	  TREE_SIDE_EFFECTS (*def_rhs_basep) = TREE_SIDE_EFFECTS (rhs);
	  TREE_THIS_NOTRAP (*def_rhs_basep) = TREE_THIS_NOTRAP (rhs);
	  new_rhs = unshare_expr (TREE_OPERAND (def_rhs, 0));
	  *rhsp = new_rhs;
	  TREE_THIS_VOLATILE (new_rhs) = TREE_THIS_VOLATILE (rhs);
	  TREE_SIDE_EFFECTS (new_rhs) = TREE_SIDE_EFFECTS (rhs);
	  *def_rhs_basep = saved;
	  fold_stmt_inplace (use_stmt_gsi);
	  tidy_after_forward_propagate_addr (use_stmt);
	  return res;
	}
    }

  /* If the use of the ADDR_EXPR is not a POINTER_PLUS_EXPR, there
     is nothing to do. */
  if (gimple_assign_rhs_code (use_stmt) != POINTER_PLUS_EXPR
      || gimple_assign_rhs1 (use_stmt) != name)
    return false;

  /* The remaining cases are all for turning pointer arithmetic into
     array indexing.  They only apply when we have the address of
     element zero in an array.  If that is not the case then there
     is nothing to do.  */
  array_ref = TREE_OPERAND (def_rhs, 0);
  if ((TREE_CODE (array_ref) != ARRAY_REF
       || TREE_CODE (TREE_TYPE (TREE_OPERAND (array_ref, 0))) != ARRAY_TYPE
       || TREE_CODE (TREE_OPERAND (array_ref, 1)) != INTEGER_CST)
      && TREE_CODE (TREE_TYPE (array_ref)) != ARRAY_TYPE)
    return false;

  rhs2 = gimple_assign_rhs2 (use_stmt);
  /* Optimize &x[C1] p+ C2 to  &x p+ C3 with C3 = C1 * element_size + C2.  */
  if (TREE_CODE (rhs2) == INTEGER_CST)
    {
      tree new_rhs = build1_loc (gimple_location (use_stmt),
				 ADDR_EXPR, TREE_TYPE (def_rhs),
				 fold_build2 (MEM_REF,
					      TREE_TYPE (TREE_TYPE (def_rhs)),
					      unshare_expr (def_rhs),
					      fold_convert (ptr_type_node,
							    rhs2)));
      gimple_assign_set_rhs_from_tree (use_stmt_gsi, new_rhs);
      use_stmt = gsi_stmt (*use_stmt_gsi);
      update_stmt (use_stmt);
      tidy_after_forward_propagate_addr (use_stmt);
      return true;
    }

  return false;
}

/* STMT is a statement of the form SSA_NAME = ADDR_EXPR <whatever>.

   Try to forward propagate the ADDR_EXPR into all uses of the SSA_NAME.
   Often this will allow for removal of an ADDR_EXPR and INDIRECT_REF
   node or for recovery of array indexing from pointer arithmetic.

   PARENT_SINGLE_USE_P tells if, when in a recursive invocation, NAME was
   the single use in the previous invocation.  Pass true when calling
   this as toplevel.

   Returns true, if all uses have been propagated into.  */

static bool
forward_propagate_addr_expr (tree name, tree rhs, bool parent_single_use_p)
{
  bool all = true;
  bool single_use_p = parent_single_use_p && has_single_use (name);

  for (gimple *use_stmt : gather_imm_use_stmts (name))
    {
      bool result;
      tree use_rhs;

      /* If the use is not in a simple assignment statement, then
	 there is nothing we can do.  */
      auto assign = dyn_cast<gassign *> (use_stmt);
      if (!assign)
	{
	  if (!is_gimple_debug (use_stmt))
	    all = false;
	  continue;
	}

      gimple_stmt_iterator gsi = gsi_for_stmt (use_stmt);
      result = forward_propagate_addr_expr_1 (name, rhs, &gsi,
					      single_use_p);
      /* If the use has moved to a different statement adjust
	 the update machinery for the old statement too.  */
      if (use_stmt != gsi_stmt (gsi))
	{
	  update_stmt (assign);
	  use_stmt = gsi_stmt (gsi);
	}
      update_stmt (use_stmt);
      all &= result;

      /* Remove intermediate now unused copy and conversion chains.  */
      use_rhs = gimple_assign_rhs1 (assign);
      if (result
	  && TREE_CODE (gimple_assign_lhs (assign)) == SSA_NAME
	  && TREE_CODE (use_rhs) == SSA_NAME
	  && has_zero_uses (gimple_assign_lhs (assign)))
	{
	  gimple_stmt_iterator gsi = gsi_for_stmt (use_stmt);
	  fwprop_invalidate_lattice (gimple_get_lhs (use_stmt));
	  release_defs (use_stmt);
	  gsi_remove (&gsi, true);
	}
    }

  return all && has_zero_uses (name);
}


/* Helper function for simplify_gimple_switch.  Remove case labels that
   have values outside the range of the new type.  */

static void
simplify_gimple_switch_label_vec (gswitch *stmt, tree index_type,
				  vec<std::pair<int, int> > &edges_to_remove)
{
  unsigned int branch_num = gimple_switch_num_labels (stmt);
  auto_vec<tree> labels (branch_num);
  unsigned int i, len;

  /* Collect the existing case labels in a VEC, and preprocess it as if
     we are gimplifying a GENERIC SWITCH_EXPR.  */
  for (i = 1; i < branch_num; i++)
    labels.quick_push (gimple_switch_label (stmt, i));
  preprocess_case_label_vec_for_gimple (labels, index_type, NULL);

  /* If any labels were removed, replace the existing case labels
     in the GIMPLE_SWITCH statement with the correct ones.
     Note that the type updates were done in-place on the case labels,
     so we only have to replace the case labels in the GIMPLE_SWITCH
     if the number of labels changed.  */
  len = labels.length ();
  if (len < branch_num - 1)
    {
      bitmap target_blocks;
      edge_iterator ei;
      edge e;

      /* Corner case: *all* case labels have been removed as being
	 out-of-range for INDEX_TYPE.  Push one label and let the
	 CFG cleanups deal with this further.  */
      if (len == 0)
	{
	  tree label, elt;

	  label = CASE_LABEL (gimple_switch_default_label (stmt));
	  elt = build_case_label (build_int_cst (index_type, 0), NULL, label);
	  labels.quick_push (elt);
	  len = 1;
	}

      for (i = 0; i < labels.length (); i++)
	gimple_switch_set_label (stmt, i + 1, labels[i]);
      for (i++ ; i < branch_num; i++)
	gimple_switch_set_label (stmt, i, NULL_TREE);
      gimple_switch_set_num_labels (stmt, len + 1);

      /* Cleanup any edges that are now dead.  */
      target_blocks = BITMAP_ALLOC (NULL);
      for (i = 0; i < gimple_switch_num_labels (stmt); i++)
	{
	  tree elt = gimple_switch_label (stmt, i);
	  basic_block target = label_to_block (cfun, CASE_LABEL (elt));
	  bitmap_set_bit (target_blocks, target->index);
	}
      for (ei = ei_start (gimple_bb (stmt)->succs); (e = ei_safe_edge (ei)); )
	{
	  if (! bitmap_bit_p (target_blocks, e->dest->index))
	    edges_to_remove.safe_push (std::make_pair (e->src->index,
						       e->dest->index));
	  else
	    ei_next (&ei);
	}
      BITMAP_FREE (target_blocks);
    }
}

/* STMT is a SWITCH_EXPR for which we attempt to find equivalent forms of
   the condition which we may be able to optimize better.  */

static bool
simplify_gimple_switch (gswitch *stmt,
			vec<std::pair<int, int> > &edges_to_remove,
			bitmap simple_dce_worklist)
{
  /* The optimization that we really care about is removing unnecessary
     casts.  That will let us do much better in propagating the inferred
     constant at the switch target.  */
  tree cond = gimple_switch_index (stmt);
  if (TREE_CODE (cond) == SSA_NAME)
    {
      gimple *def_stmt = SSA_NAME_DEF_STMT (cond);
      if (gimple_assign_cast_p (def_stmt))
	{
	  tree def = gimple_assign_rhs1 (def_stmt);
	  if (TREE_CODE (def) != SSA_NAME)
	    return false;

	  /* If we have an extension or sign-change that preserves the
	     values we check against then we can copy the source value into
	     the switch.  */
	  tree ti = TREE_TYPE (def);
	  if (INTEGRAL_TYPE_P (ti)
	      && TYPE_PRECISION (ti) <= TYPE_PRECISION (TREE_TYPE (cond)))
	    {
	      size_t n = gimple_switch_num_labels (stmt);
	      tree min = NULL_TREE, max = NULL_TREE;
	      if (n > 1)
		{
		  min = CASE_LOW (gimple_switch_label (stmt, 1));
		  if (CASE_HIGH (gimple_switch_label (stmt, n - 1)))
		    max = CASE_HIGH (gimple_switch_label (stmt, n - 1));
		  else
		    max = CASE_LOW (gimple_switch_label (stmt, n - 1));
		}
	      if ((!min || int_fits_type_p (min, ti))
		  && (!max || int_fits_type_p (max, ti)))
		{
		  bitmap_set_bit (simple_dce_worklist,
				  SSA_NAME_VERSION (cond));
		  gimple_switch_set_index (stmt, def);
		  simplify_gimple_switch_label_vec (stmt, ti,
						    edges_to_remove);
		  update_stmt (stmt);
		  return true;
		}
	    }
	}
    }

  return false;
}

/* For pointers p2 and p1 return p2 - p1 if the
   difference is known and constant, otherwise return NULL.  */

static tree
constant_pointer_difference (tree p1, tree p2)
{
  int i, j;
#define CPD_ITERATIONS 5
  tree exps[2][CPD_ITERATIONS];
  tree offs[2][CPD_ITERATIONS];
  int cnt[2];

  for (i = 0; i < 2; i++)
    {
      tree p = i ? p1 : p2;
      tree off = size_zero_node;
      gimple *stmt;
      enum tree_code code;

      /* For each of p1 and p2 we need to iterate at least
	 twice, to handle ADDR_EXPR directly in p1/p2,
	 SSA_NAME with ADDR_EXPR or POINTER_PLUS_EXPR etc.
	 on definition's stmt RHS.  Iterate a few extra times.  */
      j = 0;
      do
	{
	  if (!POINTER_TYPE_P (TREE_TYPE (p)))
	    break;
	  if (TREE_CODE (p) == ADDR_EXPR)
	    {
	      tree q = TREE_OPERAND (p, 0);
	      poly_int64 offset;
	      tree base = get_addr_base_and_unit_offset (q, &offset);
	      if (base)
		{
		  q = base;
		  if (maybe_ne (offset, 0))
		    off = size_binop (PLUS_EXPR, off, size_int (offset));
		}
	      if (TREE_CODE (q) == MEM_REF
		  && TREE_CODE (TREE_OPERAND (q, 0)) == SSA_NAME)
		{
		  p = TREE_OPERAND (q, 0);
		  off = size_binop (PLUS_EXPR, off,
				    wide_int_to_tree (sizetype,
						      mem_ref_offset (q)));
		}
	      else
		{
		  exps[i][j] = q;
		  offs[i][j++] = off;
		  break;
		}
	    }
	  if (TREE_CODE (p) != SSA_NAME)
	    break;
	  exps[i][j] = p;
	  offs[i][j++] = off;
	  if (j == CPD_ITERATIONS)
	    break;
	  stmt = SSA_NAME_DEF_STMT (p);
	  auto assign = dyn_cast<gassign *> (stmt);
	  if (!assign || gimple_assign_lhs (assign) != p)
	    break;
	  code = gimple_assign_rhs_code (assign);
	  if (code == POINTER_PLUS_EXPR)
	    {
	      if (TREE_CODE (gimple_assign_rhs2 (assign)) != INTEGER_CST)
		break;
	      off = size_binop (PLUS_EXPR, off, gimple_assign_rhs2 (assign));
	      p = gimple_assign_rhs1 (assign);
	    }
	  else if (code == ADDR_EXPR || CONVERT_EXPR_CODE_P (code))
	    p = gimple_assign_rhs1 (assign);
	  else
	    break;
	}
      while (1);
      cnt[i] = j;
    }

  for (i = 0; i < cnt[0]; i++)
    for (j = 0; j < cnt[1]; j++)
      if (exps[0][i] == exps[1][j])
	return size_binop (MINUS_EXPR, offs[0][i], offs[1][j]);

  return NULL_TREE;
}

/* Helper function for optimize_aggr_zeroprop.
   Props the zeroing (memset, VAL) that was done in DEST+OFFSET:LEN
   (DEFSTMT) into the STMT.  Returns true if the STMT was updated.  */
static void
optimize_aggr_zeroprop_1 (gimple *defstmt, gimple *stmt,
			  tree dest, poly_int64 offset, tree val,
			  poly_offset_int len)
{
  tree src2;
  tree len2 = NULL_TREE;
  poly_int64 offset2;

  if (gimple_call_builtin_p (stmt, BUILT_IN_MEMCPY)
      && TREE_CODE (gimple_call_arg (stmt, 1)) == ADDR_EXPR
      && poly_int_tree_p (gimple_call_arg (stmt, 2)))
    {
      src2 = TREE_OPERAND (gimple_call_arg (stmt, 1), 0);
      len2 = gimple_call_arg (stmt, 2);
    }
   else if (gimple_assign_load_p (stmt) && gimple_store_p (stmt))
     {
	src2 = gimple_assign_rhs1 (stmt);
	len2 = (TREE_CODE (src2) == COMPONENT_REF
		? DECL_SIZE_UNIT (TREE_OPERAND (src2, 1))
		: TYPE_SIZE_UNIT (TREE_TYPE (src2)));
	/* Can only handle zero memsets. */
	if (!integer_zerop (val))
	  return;
     }
   else
     return;

  if (len2 == NULL_TREE
      || !poly_int_tree_p (len2))
    return;

  src2 = get_addr_base_and_unit_offset (src2, &offset2);
  if (src2 == NULL_TREE
      || maybe_lt (offset2, offset))
    return;

  if (!operand_equal_p (dest, src2, 0))
    return;

  /* [ dest + offset, dest + offset + len - 1 ] is set to val.
     Make sure that
     [ dest + offset2, dest + offset2 + len2 - 1 ] is a subset of that.  */
  if (maybe_gt (wi::to_poly_offset (len2) + (offset2 - offset),
		len))
    return;

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Simplified\n  ");
      print_gimple_stmt (dump_file, stmt, 0, dump_flags);
      fprintf (dump_file, "after previous\n  ");
      print_gimple_stmt (dump_file, defstmt, 0, dump_flags);
    }
  gimple *orig_stmt = stmt;
  /* For simplicity, don't change the kind of the stmt,
     turn dest = src; into dest = {}; and memcpy (&dest, &src, len);
     into memset (&dest, val, len);
     In theory we could change dest = src into memset if dest
     is addressable (maybe beneficial if val is not 0), or
     memcpy (&dest, &src, len) into dest = {} if len is the size
     of dest, dest isn't volatile.  */
  if (auto assign = dyn_cast<gassign *> (stmt))
    {
      tree ctor_type = TREE_TYPE (gimple_assign_lhs (assign));
      tree ctor = build_constructor (ctor_type, NULL);
      gimple_stmt_iterator gsi = gsi_for_stmt (stmt);
      gimple_assign_set_rhs_from_tree (&gsi, ctor);
      update_stmt (stmt);
      statistics_counter_event (cfun, "copy zeroing propagation of aggregate", 1);
    }
  else /* If stmt is memcpy, transform it into memset.  */
    {
      gcall *call = as_a <gcall *> (stmt);
      tree fndecl = builtin_decl_implicit (BUILT_IN_MEMSET);
      gimple_call_set_fndecl (call, fndecl);
      gimple_call_set_fntype (call, TREE_TYPE (fndecl));
      gimple_call_set_arg (call, 1, val);
      update_stmt (stmt);
      statistics_counter_event (cfun, "memcpy to memset changed", 1);
    }

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "into\n  ");
      print_gimple_stmt (dump_file, stmt, 0, dump_flags);
    }

  /* Mark the bb for eh cleanup if needed.  */
  if (maybe_clean_or_replace_eh_stmt (orig_stmt, stmt))
    bitmap_set_bit (to_purge, gimple_bb (stmt)->index);
}

/* Optimize
   a = {}; // DEST = value ;; LEN(nullptr)
   b = a;
   into
   a = {};
   b = {};
   Similarly for memset (&a, ..., sizeof (a)); instead of a = {};
   and/or memcpy (&b, &a, sizeof (a)); instead of b = a;  */

static void
optimize_aggr_zeroprop (gimple *stmt, bool full_walk)
{
  ao_ref read;
  if (gimple_has_volatile_ops (stmt))
    return;

  tree dest = NULL_TREE;
  tree val = integer_zero_node;
  tree len = NULL_TREE;
  bool can_use_tbba = true;

  if (gimple_call_builtin_p (stmt, BUILT_IN_MEMSET)
      && TREE_CODE (gimple_call_arg (stmt, 0)) == ADDR_EXPR
      && TREE_CODE (gimple_call_arg (stmt, 1)) == INTEGER_CST
      && poly_int_tree_p (gimple_call_arg (stmt, 2)))
    {
      dest = TREE_OPERAND (gimple_call_arg (stmt, 0), 0);
      len = gimple_call_arg (stmt, 2);
      val = gimple_call_arg (stmt, 1);
      ao_ref_init_from_ptr_and_size (&read, gimple_call_arg (stmt, 0), len);
      can_use_tbba = false;
    }
  else if (gimple_store_p (stmt)
	   && gimple_assign_single_p (stmt)
	   && TREE_CODE (gimple_assign_rhs1 (stmt)) == STRING_CST)
    {
      tree str = gimple_assign_rhs1 (stmt);
      dest = gimple_assign_lhs (stmt);
      ao_ref_init (&read, dest);
      /* The string must contain all null char's for now.  */
      for (int i = 0; i < TREE_STRING_LENGTH (str); i++)
	{
	  if (TREE_STRING_POINTER (str)[i] != 0)
	    {
	      dest = NULL_TREE;
	      break;
	    }
	}
    }
  /* A store of integer (scalar, vector or complex) zeros is
     a zero store. */
  else if (gimple_store_p (stmt)
	   && gimple_assign_single_p (stmt)
	   && integer_zerop (gimple_assign_rhs1 (stmt)))
    {
      tree rhs = gimple_assign_rhs1 (stmt);
      tree type = TREE_TYPE (rhs);
      dest = gimple_assign_lhs (stmt);
      ao_ref_init (&read, dest);
      /* For integral types, the type precision needs to be a multiply of BITS_PER_UNIT. */
      if (INTEGRAL_TYPE_P (type)
	  && (TYPE_PRECISION (type) % BITS_PER_UNIT) != 0)
	dest = NULL_TREE;
    }
  else if (gimple_store_p (stmt)
	   && gimple_assign_single_p (stmt)
	   && TREE_CODE (gimple_assign_rhs1 (stmt)) == CONSTRUCTOR
	   && !gimple_clobber_p (stmt))
    {
      dest = gimple_assign_lhs (stmt);
      ao_ref_init (&read, dest);
    }

  if (dest == NULL_TREE)
    return;

  if (len == NULL_TREE)
    len = (TREE_CODE (dest) == COMPONENT_REF
	   ? DECL_SIZE_UNIT (TREE_OPERAND (dest, 1))
	   : TYPE_SIZE_UNIT (TREE_TYPE (dest)));
  if (len == NULL_TREE
      || !poly_int_tree_p (len))
    return;

  /* Sometimes memset can have no vdef due to invalid declaration of memset (const, etc.).  */
  if (!gimple_vdef (stmt))
    return;

  /* This store needs to be on the byte boundary and pointing to an object.  */
  poly_int64 offset;
  tree dest_base = get_addr_base_and_unit_offset (dest, &offset);
  if (dest_base == NULL_TREE)
    return;

  /* Setup the worklist.  */
  auto_vec<std::pair<tree, unsigned>> worklist;
  unsigned limit = full_walk ? param_sccvn_max_alias_queries_per_access : 0;
  worklist.safe_push (std::make_pair (gimple_vdef (stmt), limit));

  while (!worklist.is_empty ())
    {
      std::pair<tree, unsigned> top = worklist.pop ();
      tree vdef = top.first;
      limit = top.second;
      gimple *use_stmt;
      imm_use_iterator iter;
      FOR_EACH_IMM_USE_STMT (use_stmt, iter, vdef)
	{
	  /* Handling PHI nodes might not be worth it so don't.  */
	  if (is_a <gphi*> (use_stmt))
	    continue;

	  /* If this statement does not clobber add the vdef stmt to the
	     worklist.
	     After hitting the limit, allow clobbers to able to pass through.  */
	  if ((limit != 0 || gimple_clobber_p (use_stmt))
	      && gimple_vdef (use_stmt)
	      && !stmt_may_clobber_ref_p_1 (use_stmt, &read,
					   /* tbaa_p = */ can_use_tbba))
	      {
		unsigned new_limit = limit == 0 ? 0 : limit - 1;
		worklist.safe_push (std::make_pair (gimple_vdef (use_stmt),
						    new_limit));
	      }

	   optimize_aggr_zeroprop_1 (stmt, use_stmt, dest_base, offset,
				     val, wi::to_poly_offset (len));
	}
    }

}

/* Returns the pointer to the base of the object of the
   reference EXPR and extracts the information about
   the offset of the access, storing it to PBYTESIZE,
   PBYTEPOS and PREVERSEP.
   If the access is not a byte sized or position is not
   on the byte, return NULL.  */
static tree
split_core_and_offset_size (tree expr,
			    poly_int64 *pbytesize, poly_int64 *pbytepos,
			    tree *poffset, int *preversep)
{
  tree core;
  machine_mode mode;
  int unsignedp, volatilep;
  poly_int64 bitsize;
  poly_int64 bitpos;
  location_t loc = EXPR_LOCATION (expr);

  core = get_inner_reference (expr, &bitsize, &bitpos,
			      poffset, &mode, &unsignedp, preversep,
			      &volatilep);
  if (!multiple_p (bitsize, BITS_PER_UNIT, pbytesize))
    return NULL_TREE;
  if (!multiple_p (bitpos, BITS_PER_UNIT, pbytepos))
    return NULL_TREE;
  /* If we are left with MEM[a + CST] strip that and add it to the
     pbytepos and return a. */
  if (TREE_CODE (core) == MEM_REF)
    {
      poly_offset_int tem;
      tem = wi::to_poly_offset (TREE_OPERAND (core, 1));
      tem += *pbytepos;
      if (tem.to_shwi (pbytepos))
	return TREE_OPERAND (core, 0);
    }
  core = build_fold_addr_expr_loc (loc, core);
  STRIP_NOPS (core);
  return core;
}

/* Returns a new src based on the
   copy `DEST = SRC` and for the old SRC2.
   Returns null if SRC2 is not related to DEST.  */

static tree
new_src_based_on_copy (tree src2, tree dest, tree src)
{
  /* If the second src is not exactly the same as dest,
     try to handle it separately; see it is address/size equivalent.
     Handles `a` and `a.b` and `MEM<char[N]>(&a)` which all have
     the same size and offsets as address/size equivalent.
     This allows copying over a memcpy and also one for copying
     where one field is the same size as the whole struct.  */
  if (operand_equal_p (dest, src2))
    return src;
  /* if both dest and src2 are decls, then we know these 2
     accesses can't be the same.  */
  if (DECL_P (dest) && DECL_P (src2))
    return NULL_TREE;
  /* A VCE can't be used with imag/real or BFR so reject them early. */
  if (TREE_CODE (src) == IMAGPART_EXPR
      || TREE_CODE (src) == REALPART_EXPR
      || TREE_CODE (src) == BIT_FIELD_REF)
    return NULL_TREE;
  tree core1, core2;
  poly_int64 bytepos1, bytepos2;
  poly_int64 bytesize1, bytesize2;
  tree toffset1, toffset2;
  int reversep1 = 0;
  int reversep2 = 0;
  poly_int64 diff = 0;
  core1 = split_core_and_offset_size (dest, &bytesize1, &bytepos1,
					  &toffset1, &reversep1);
  core2 = split_core_and_offset_size (src2, &bytesize2, &bytepos2,
					  &toffset2, &reversep2);
  if (!core1 || !core2)
    return NULL_TREE;
  if (reversep1 != reversep2)
    return NULL_TREE;
  /* The sizes of the 2 accesses need to be the same. */
  if (!known_eq (bytesize1, bytesize2))
    return NULL_TREE;
  if (!operand_equal_p (core1, core2, 0))
    return NULL_TREE;

  if (toffset1 && toffset2)
    {
      tree type = TREE_TYPE (toffset1);
      if (type != TREE_TYPE (toffset2))
	toffset2 = fold_convert (type, toffset2);

      tree tdiff = fold_build2 (MINUS_EXPR, type, toffset1, toffset2);
      if (!cst_and_fits_in_hwi (tdiff))
	return NULL_TREE;

      diff = int_cst_value (tdiff);
    }
  else if (toffset1 || toffset2)
    {
      /* If only one of the offsets is non-constant, the difference cannot
	 be a constant.  */
      return NULL_TREE;
    }
  diff += bytepos1 - bytepos2;
  /* The offset between the 2 need to be 0. */
  if (!known_eq (diff, 0))
    return NULL_TREE;
  return fold_build1 (VIEW_CONVERT_EXPR,TREE_TYPE (src2), src);
}

/* Returns true if SRC and DEST are the same address such that
   `SRC == DEST;` is considered a nop. This is more than an
   operand_equal_p check as it needs to be similar to
   new_src_based_on_copy.  */

static bool
same_for_assignment (tree src, tree dest)
{
  if (operand_equal_p (dest, src, 0))
    return true;
  /* if both dest and src2 are decls, then we know these 2
     accesses can't be the same.  */
  if (DECL_P (dest) && DECL_P (src))
    return false;

  tree core1, core2;
  poly_int64 bytepos1, bytepos2;
  poly_int64 bytesize1, bytesize2;
  tree toffset1, toffset2;
  int reversep1 = 0;
  int reversep2 = 0;
  poly_int64 diff = 0;
  core1 = split_core_and_offset_size (dest, &bytesize1, &bytepos1,
				      &toffset1, &reversep1);
  core2 = split_core_and_offset_size (src, &bytesize2, &bytepos2,
				      &toffset2, &reversep2);
  if (!core1 || !core2)
    return false;
  if (reversep1 != reversep2)
    return false;
  /* The sizes of the 2 accesses need to be the same. */
  if (!known_eq (bytesize1, bytesize2))
    return false;
  if (!operand_equal_p (core1, core2, 0))
    return false;
  if (toffset1 && toffset2)
    {
      tree type = TREE_TYPE (toffset1);
      if (type != TREE_TYPE (toffset2))
	toffset2 = fold_convert (type, toffset2);

      tree tdiff = fold_build2 (MINUS_EXPR, type, toffset1, toffset2);
      if (!cst_and_fits_in_hwi (tdiff))
	return false;

      diff = int_cst_value (tdiff);
    }
  else if (toffset1 || toffset2)
    {
      /* If only one of the offsets is non-constant, the difference cannot
	 be a constant.  */
      return false;
    }
  diff += bytepos1 - bytepos2;
  /* The offset between the 2 need to be 0. */
  if (!known_eq (diff, 0))
    return false;
  return true;
}

/* Helper function for optimize_agr_copyprop.
   For aggregate copies in USE_STMT, see if DEST
   is on the lhs of USE_STMT and replace it with SRC. */
static void
optimize_agr_copyprop_1 (gimple *stmt, gimple *use_stmt,
			 tree dest, tree src)
{
  gcc_assert (gimple_assign_load_p (use_stmt)
	      && gimple_store_p (use_stmt));
  if (gimple_has_volatile_ops (use_stmt))
    return;
  tree dest2 = gimple_assign_lhs (use_stmt);
  tree src2 = gimple_assign_rhs1 (use_stmt);
  /* If the new store is `src2 = src2;` skip over it. */
  if (same_for_assignment (src2, dest2))
    return;
  src = new_src_based_on_copy (src2, dest, src);
  if (!src)
    return;
  /* For 2 memory references and using a temporary to do the copy,
     don't remove the temporary as the 2 memory references might overlap.
     Note t does not need to be decl as it could be field.
     See PR 22237 for full details.
     E.g.
     t = *a; #DEST = SRC;
     *b = t; #DEST2 = SRC2;
     Cannot be convert into
     t = *a;
     *b = *a;
     Though the following is allowed to be done:
     t = *a;
     *a = t;
     And convert it into:
     t = *a;
     *a = *a;
     */
  if (!operand_equal_p (dest2, src, 0)
      && !DECL_P (dest2) && !DECL_P (src))
    {
      /* If *a and *b have the same base see if
	 the offset between the two is greater than
	 or equal to the size of the type. */
      poly_int64 offset1, offset2;
      tree len = TYPE_SIZE_UNIT (TREE_TYPE (src));
      if (len == NULL_TREE
	  || !tree_fits_poly_int64_p (len))
	return;
      tree base1 = get_addr_base_and_unit_offset (dest2, &offset1);
      tree base2 = get_addr_base_and_unit_offset (src, &offset2);
      poly_int64 size = tree_to_poly_int64 (len);
      /* If the bases are 2 different decls,
	 then there can be no overlapping.  */
      if (base1 && base2
	  && DECL_P (base1) && DECL_P (base2)
	  && base1 != base2)
	;
      /* If we can't figure out the base or the bases are
	 not equal then fall back to an alignment check.  */
      else if (!base1
	       || !base2
	       || !operand_equal_p (base1, base2))
	{
	  unsigned int align1 = get_object_alignment (src);
	  unsigned int align2 = get_object_alignment (dest2);
	  align1 /= BITS_PER_UNIT;
	  align2 /= BITS_PER_UNIT;
	  /* If the alignment of either object is less
	     than the size then there is a possibility
	     of overlapping.  */
	  if (maybe_lt (align1, size)
	      || maybe_lt (align2, size))
	    return;
	}
      /* Make sure [offset1, offset1 + len - 1] does
	 not overlap with [offset2, offset2 + len - 1],
	 it is ok if they are at the same location though.  */
      else if (ranges_maybe_overlap_p (offset1, size, offset2, size)
	  && !known_eq (offset2, offset1))
	return;
    }

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Simplified\n  ");
      print_gimple_stmt (dump_file, use_stmt, 0, dump_flags);
      fprintf (dump_file, "after previous\n  ");
      print_gimple_stmt (dump_file, stmt, 0, dump_flags);
    }
  gimple *orig_stmt = use_stmt;
  gimple_stmt_iterator gsi = gsi_for_stmt (use_stmt);
  gimple_assign_set_rhs_from_tree (&gsi, unshare_expr (src));
  update_stmt (use_stmt);

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "into\n  ");
      print_gimple_stmt (dump_file, use_stmt, 0, dump_flags);
    }
  if (maybe_clean_or_replace_eh_stmt (orig_stmt, use_stmt))
    bitmap_set_bit (to_purge, gimple_bb (use_stmt)->index);
  statistics_counter_event (cfun, "copy prop for aggregate", 1);
}

/* Helper function for optimize_agr_copyprop_1, propagate aggregates
   into the arguments of USE_STMT if the argument matches with DEST;
   replacing it with SRC.  */
static void
optimize_agr_copyprop_arg (gimple *defstmt, gcall *call,
			   tree dest, tree src)
{
  bool changed = false;
  for (unsigned arg = 0; arg < gimple_call_num_args (call); arg++)
    {
      tree *argptr = gimple_call_arg_ptr (call, arg);
      if (TREE_CODE (*argptr) == SSA_NAME
	  || is_gimple_min_invariant (*argptr)
	  || TYPE_VOLATILE (TREE_TYPE (*argptr)))
	continue;
      tree newsrc = new_src_based_on_copy (*argptr, dest, src);
      if (!newsrc)
	continue;

      if (dump_file && (dump_flags & TDF_DETAILS))
	{
	  fprintf (dump_file, "Simplified\n  ");
	  print_gimple_stmt (dump_file, call, 0, dump_flags);
	  fprintf (dump_file, "after previous\n  ");
	  print_gimple_stmt (dump_file, defstmt, 0, dump_flags);
	}
      *argptr = unshare_expr (newsrc);
      changed = true;
      if (dump_file && (dump_flags & TDF_DETAILS))
	{
	  fprintf (dump_file, "into\n  ");
	  print_gimple_stmt (dump_file, call, 0, dump_flags);
	}
    }
  if (changed)
    update_stmt (call);
}

/* Helper function for optimize_agr_copyprop, propagate aggregates
   into the return stmt USE if the operand of the return matches DEST;
   replacing it with SRC.  */
static void
optimize_agr_copyprop_return (gimple *defstmt, greturn *use,
			      tree dest, tree src)
{
  tree rvalue = gimple_return_retval (use);
  if (!rvalue
      || TREE_CODE (rvalue) == SSA_NAME
      || is_gimple_min_invariant (rvalue)
      || TYPE_VOLATILE (TREE_TYPE (rvalue)))
    return;

  /* `return <retval>;` is already the best it could be.
     Likewise `return *<retval>_N(D)`.  */
  if (TREE_CODE (rvalue) == RESULT_DECL
      || (TREE_CODE (rvalue) == MEM_REF
	  && TREE_CODE (TREE_OPERAND (rvalue, 0)) == SSA_NAME
	  && TREE_CODE (SSA_NAME_VAR (TREE_OPERAND (rvalue, 0)))
	       == RESULT_DECL))
    return;
  tree newsrc = new_src_based_on_copy (rvalue, dest, src);
  if (!newsrc)
    return;
  /* Currently only support non-global vars.
     See PR 124099 on enumtls not supporting expanding for GIMPLE_RETURN.
     FIXME: could support VCEs too?  */
  if (!VAR_P (newsrc) || is_global_var (newsrc))
    return;
  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Simplified\n  ");
      print_gimple_stmt (dump_file, use, 0, dump_flags);
      fprintf (dump_file, "after previous\n  ");
      print_gimple_stmt (dump_file, defstmt, 0, dump_flags);
    }
  gimple_return_set_retval (use, newsrc);
  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "into\n  ");
      print_gimple_stmt (dump_file, use, 0, dump_flags);
    }
  update_stmt (use);
}

/* Optimizes
   DEST = SRC;
   DEST2 = DEST; # DEST2 = SRC2;
   into
   DEST = SRC;
   DEST2 = SRC;
   STMT is the first statement and SRC is the common
   between the statements.

   Also optimizes:
   DEST = SRC;
   call_func(..., DEST, ...);
   into:
   DEST = SRC;
   call_func(..., SRC, ...);

*/
static void
optimize_agr_copyprop (gimple *stmt)
{
  if (gimple_has_volatile_ops (stmt))
    return;

  /* Can't prop if the statement could throw.  */
  if (stmt_could_throw_p (cfun, stmt))
    return;

  tree dest = gimple_assign_lhs (stmt);
  tree src = gimple_assign_rhs1 (stmt);
  /* If the statement is `src = src;` then ignore it. */
  if (same_for_assignment (dest, src))
    return;

  tree vdef = gimple_vdef (stmt);
  imm_use_iterator iter;
  gimple *use_stmt;
  FOR_EACH_IMM_USE_STMT (use_stmt, iter, vdef)
    {
      if (gimple_assign_load_p (use_stmt)
	  && gimple_store_p (use_stmt))
	optimize_agr_copyprop_1 (stmt, use_stmt, dest, src);
      else if (is_gimple_call (use_stmt))
	optimize_agr_copyprop_arg (stmt, as_a<gcall*>(use_stmt), dest, src);
      else if (is_a<greturn*> (use_stmt))
	optimize_agr_copyprop_return (stmt, as_a<greturn*>(use_stmt), dest, src);
    }
}

/* Simple DSE of the lhs from a clobber STMT.
   This is used mostly to clean up from optimize_agr_copyprop and
   to remove (exactly one) extra copy that might later on confuse SRA.
   An example is:
   ;; write to a and such.
   b = a; // This statement is to be removed
   b = {CLOBBER};
   SRA will totally scalarize b (which means also a) here for the extra copy
   which is not something welcomed. So removing the copy will
   allow SRA to move the scalarization of a further down or not at all.
   */
static void
do_simple_agr_dse (gassign *stmt, bool full_walk)
{
  /* Don't do this while in -Og as we want to keep around the copy
     for debuggability.  */
  if (optimize_debug)
    return;
  ao_ref read;
  basic_block bb = gimple_bb (stmt);
  tree lhs = gimple_assign_lhs (stmt);
  /* Only handle clobbers of a full decl.  */
  if (!DECL_P (lhs))
    return;
  ao_ref_init (&read, lhs);
  tree vuse = gimple_vuse (stmt);
  unsigned limit = full_walk ? param_sccvn_max_alias_queries_per_access : 4;
  while (limit)
    {
      gimple *ostmt = SSA_NAME_DEF_STMT (vuse);
      /* Don't handle phis, just declare to be done. */
      if (is_a<gphi*>(ostmt) || gimple_nop_p (ostmt))
	break;
      basic_block obb = gimple_bb (ostmt);
      /* If the clobber is not fully dominating the statement define,
	 then it is not "simple" to detect if the define is fully clobbered.  */
      if (obb != bb && !dominated_by_p (CDI_DOMINATORS, bb, obb))
	return;
      gimple *use_stmt;
      imm_use_iterator iter;
      FOR_EACH_IMM_USE_STMT (use_stmt, iter, gimple_vdef (ostmt))
	{
	  basic_block ubb = gimple_bb (use_stmt);
	  if (stmt == use_stmt)
	    continue;
	  /* If the use is a clobber for lhs,
	     then it can be safely skipped; this happens with eh
	     and sometimes jump threading.  */
	  if (gimple_clobber_p (use_stmt)
	      && lhs == gimple_assign_lhs (use_stmt))
	    continue;
	  /* If the use is a phi and it is single use then check if that single use
	     is a clobber and lhs is the same.  */
	  if (gphi *use_phi = dyn_cast<gphi*>(use_stmt))
	    {
	      use_operand_p ou;
	      gimple *ostmt;
	      if (single_imm_use (gimple_phi_result (use_phi), &ou, &ostmt)
		  && gimple_clobber_p (ostmt)
	          && lhs == gimple_assign_lhs (ostmt))
		continue;
	      /* A phi node will never be dominating the clobber.  */
	      return;
	    }
	  /* The use needs to be dominating the clobber. */
	  if ((ubb != bb && !dominated_by_p (CDI_DOMINATORS, bb, ubb))
	      || ref_maybe_used_by_stmt_p (use_stmt, &read, false))
	    return;
	  /* Count the above alias lookup towards the limit. */
	  limit--;
	  if (limit == 0)
	    return;
	}
      vuse = gimple_vuse (ostmt);
      /* This is a call with an assignment to the clobber decl,
	 remove the lhs or the whole stmt if it was pure/const. */
      if (is_a <gcall*>(ostmt)
	  && lhs == gimple_call_lhs (ostmt))
	{
	  /* Don't remove stores/statements that are needed for non-call
	      eh to work.  */
	  if (stmt_unremovable_because_of_non_call_eh_p (cfun, ostmt))
	    return;
	  /* If we delete a stmt that could throw, mark the block
	     in to_purge to cleanup afterwards.  */
	  if (stmt_could_throw_p (cfun, ostmt))
	    bitmap_set_bit (to_purge, obb->index);
	  int flags = gimple_call_flags (ostmt);
	  if ((flags & (ECF_PURE|ECF_CONST|ECF_NOVOPS))
	      && !(flags & (ECF_LOOPING_CONST_OR_PURE)))
	    {
	       gimple_stmt_iterator gsi = gsi_for_stmt (ostmt);
	       if (dump_file && (dump_flags & TDF_DETAILS))
		{
		  fprintf (dump_file, "Removing dead call store stmt ");
		  print_gimple_stmt (dump_file, ostmt, 0);
		  fprintf (dump_file, "\n");
		}
	      unlink_stmt_vdef (ostmt);
	      release_defs (ostmt);
	      gsi_remove (&gsi, true);
	      statistics_counter_event (cfun, "delete call dead store", 1);
	      /* Only remove the first store previous statement. */
	      return;
	    }
	  /* Make sure we do not remove a return slot we cannot reconstruct
	     later.  */
	  if (gimple_call_return_slot_opt_p (as_a <gcall *>(ostmt))
	      && (TREE_ADDRESSABLE (TREE_TYPE (gimple_call_fntype (ostmt)))
		  || !poly_int_tree_p
		      (TYPE_SIZE (TREE_TYPE (gimple_call_fntype (ostmt))))))
	    return;
	  if (dump_file && (dump_flags & TDF_DETAILS))
	    {
	      fprintf (dump_file, "Removing lhs of call stmt ");
	      print_gimple_stmt (dump_file, ostmt, 0);
	      fprintf (dump_file, "\n");
	    }
	  gimple_call_set_lhs (ostmt, NULL_TREE);
	  update_stmt (ostmt);
	  statistics_counter_event (cfun, "removed lhs call", 1);
	  return;
	}
      /* This an assignment store to the clobbered decl,
	 then maybe remove it. */
      if (is_a <gassign*>(ostmt)
	  && gimple_store_p (ostmt)
	  && !gimple_clobber_p (ostmt)
	  && lhs == gimple_assign_lhs (ostmt))
	{
	  /* Don't remove stores/statements that are needed for non-call
	      eh to work.  */
	  if (stmt_unremovable_because_of_non_call_eh_p (cfun, ostmt))
	    return;
	  /* If we delete a stmt that could throw, mark the block
	     in to_purge to cleanup afterwards.  */
	  if (stmt_could_throw_p (cfun, ostmt))
	    bitmap_set_bit (to_purge, obb->index);
	  gimple_stmt_iterator gsi = gsi_for_stmt (ostmt);
	  if (dump_file && (dump_flags & TDF_DETAILS))
	    {
	      fprintf (dump_file, "Removing dead store stmt ");
	      print_gimple_stmt (dump_file, ostmt, 0);
	      fprintf (dump_file, "\n");
	    }
	  unlink_stmt_vdef (ostmt);
	  release_defs (ostmt);
	  gsi_remove (&gsi, true);
	  statistics_counter_event (cfun, "delete dead store", 1);
	  /* Only remove the first store previous statement. */
	  return;
	}
      /* If the statement uses or maybe writes to the decl,
	 then nothing is to be removed. Don't know if the write
	 to the decl is partial write or a full one so the need
	 to stop.
	 e.g.
	 b.c = a;
	   Easier to stop here rather than do a full partial
	   dse of this statement.
	 b = {CLOBBER}; */
      if (stmt_may_clobber_ref_p_1 (ostmt, &read, false)
	  || ref_maybe_used_by_stmt_p (ostmt, &read, false))
	return;
      limit--;
    }
}

/* Optimizes builtin memcmps for small constant sizes.
   GSI_P is the GSI for the call. STMT is the call itself.
   */

static bool
simplify_builtin_memcmp (gimple_stmt_iterator *gsi_p, gcall *stmt)
{
  /* Make sure memcmp arguments are the correct type.  */
  if (gimple_call_num_args (stmt) != 3)
    return false;
  tree arg1 = gimple_call_arg (stmt, 0);
  tree arg2 = gimple_call_arg (stmt, 1);
  tree len = gimple_call_arg (stmt, 2);

  if (!POINTER_TYPE_P (TREE_TYPE (arg1)))
    return false;
  if (!POINTER_TYPE_P (TREE_TYPE (arg2)))
    return false;
  if (!INTEGRAL_TYPE_P (TREE_TYPE (len)))
    return false;

  /* The return value of the memcmp has to be used
     equality comparison to zero. */
  tree res = gimple_call_lhs (stmt);

  if (!res || !use_in_zero_equality (res))
    return false;

  unsigned HOST_WIDE_INT leni;

  if (tree_fits_uhwi_p (len)
      && (leni = tree_to_uhwi (len)) <= GET_MODE_SIZE (word_mode)
      && pow2p_hwi (leni))
    {
      leni *= CHAR_TYPE_SIZE;
      unsigned align1 = get_pointer_alignment (arg1);
      unsigned align2 = get_pointer_alignment (arg2);
      unsigned align = MIN (align1, align2);
      scalar_int_mode mode;
      if (int_mode_for_size (leni, 1).exists (&mode)
	  && (align >= leni || !targetm.slow_unaligned_access (mode, align)))
	{
	  location_t loc = gimple_location (stmt);
	  tree type, off;
	  type = build_nonstandard_integer_type (leni, 1);
	  gcc_assert (known_eq (GET_MODE_BITSIZE (TYPE_MODE (type)), leni));
	  tree ptrtype = build_pointer_type_for_mode (char_type_node,
						      ptr_mode, true);
	  off = build_int_cst (ptrtype, 0);

	  /* Create unaligned types if needed. */
	  tree type1 = type, type2 = type;
	  if (TYPE_ALIGN (type1) > align1)
	    type1 = build_aligned_type (type1, align1);
	  if (TYPE_ALIGN (type2) > align2)
	    type2 = build_aligned_type (type2, align2);

	  arg1 = build2_loc (loc, MEM_REF, type1, arg1, off);
	  arg2 = build2_loc (loc, MEM_REF, type2, arg2, off);
	  tree tem1 = fold_const_aggregate_ref (arg1);
	  if (tem1)
	    arg1 = tem1;
	  tree tem2 = fold_const_aggregate_ref (arg2);
	  if (tem2)
	    arg2 = tem2;
	  res = fold_convert_loc (loc, TREE_TYPE (res),
				  fold_build2_loc (loc, NE_EXPR,
						   boolean_type_node,
						   arg1, arg2));
	  gimplify_and_update_call_from_tree (gsi_p, res);
	  return true;
	}
    }

  /* Replace memcmp with memcmp_eq if the above fails. */
  if (DECL_FUNCTION_CODE (gimple_call_fndecl (stmt)) == BUILT_IN_MEMCMP_EQ)
    return false;
  if (!fold_before_rtl_expansion_p ())
    return false;
  gimple_call_set_fndecl (stmt, builtin_decl_explicit (BUILT_IN_MEMCMP_EQ));
  update_stmt (stmt);
  return true;
}

/* Optimizes builtin memchrs for small constant sizes with a const string.
   GSI_P is the GSI for the call. STMT is the call itself.
   */

static bool
simplify_builtin_memchr (gimple_stmt_iterator *gsi_p, gcall *stmt)
{
  if (CHAR_BIT != 8 || BITS_PER_UNIT != 8)
    return false;

  if (gimple_call_num_args (stmt) != 3)
    return false;

  tree res = gimple_call_lhs (stmt);
  if (!res || !use_in_zero_equality (res))
    return false;

  tree ptr = gimple_call_arg (stmt, 0);
  if (TREE_CODE (ptr) != ADDR_EXPR
      || TREE_CODE (TREE_OPERAND (ptr, 0)) != STRING_CST)
    return false;

  unsigned HOST_WIDE_INT slen
    = TREE_STRING_LENGTH (TREE_OPERAND (ptr, 0));
  /* It must be a non-empty string constant.  */
  if (slen < 2)
    return false;

  /* For -Os, only simplify strings with a single character.  */
  if (!optimize_bb_for_speed_p (gimple_bb (stmt))
      && slen > 2)
    return false;

  tree size = gimple_call_arg (stmt, 2);
  /* Size must be a constant which is <= UNITS_PER_WORD and
     <= the string length.  */
  if (!tree_fits_uhwi_p (size))
    return false;

  unsigned HOST_WIDE_INT sz = tree_to_uhwi (size);
  if (sz == 0 || sz > UNITS_PER_WORD || sz >= slen)
    return false;

  tree ch = gimple_call_arg (stmt, 1);
  location_t loc = gimple_location (stmt);
  if (!useless_type_conversion_p (char_type_node,
				  TREE_TYPE (ch)))
    ch = fold_convert_loc (loc, char_type_node, ch);
  const char *p = TREE_STRING_POINTER (TREE_OPERAND (ptr, 0));
  unsigned int isize = sz;
  tree *op = XALLOCAVEC (tree, isize);
  for (unsigned int i = 0; i < isize; i++)
    {
      op[i] = build_int_cst (char_type_node, p[i]);
      op[i] = fold_build2_loc (loc, EQ_EXPR, boolean_type_node,
			       op[i], ch);
    }
  for (unsigned int i = isize - 1; i >= 1; i--)
    op[i - 1] = fold_convert_loc (loc, boolean_type_node,
				  fold_build2_loc (loc,
						   BIT_IOR_EXPR,
						   boolean_type_node,
						   op[i - 1],
						   op[i]));
  res = fold_convert_loc (loc, TREE_TYPE (res), op[0]);
  gimplify_and_update_call_from_tree (gsi_p, res);
  return true;
}

/* *GSI_P is a GIMPLE_CALL to a builtin function.
   Optimize
   memcpy (p, "abcd", 4); // STMT1
   memset (p + 4, ' ', 3); // STMT2
   into
   memcpy (p, "abcd   ", 7);
   call if the latter can be stored by pieces during expansion.
*/

static bool
simplify_builtin_memcpy_memset (gimple_stmt_iterator *gsi_p, gcall *stmt2)
{
  if (gimple_call_num_args (stmt2) != 3
      || gimple_call_lhs (stmt2)
      || CHAR_BIT != 8
      || BITS_PER_UNIT != 8)
    return false;

  tree vuse = gimple_vuse (stmt2);
  if (vuse == NULL)
    return false;
  gimple *stmt1 = SSA_NAME_DEF_STMT (vuse);

  tree callee1;
  tree ptr1, src1, str1, off1, len1, lhs1;
  tree ptr2 = gimple_call_arg (stmt2, 0);
  tree val2 = gimple_call_arg (stmt2, 1);
  tree len2 = gimple_call_arg (stmt2, 2);
  tree diff, vdef, new_str_cst;
  gimple *use_stmt;
  unsigned int ptr1_align;
  unsigned HOST_WIDE_INT src_len;
  char *src_buf;
  use_operand_p use_p;

  if (!tree_fits_shwi_p (val2)
      || !tree_fits_uhwi_p (len2)
      || compare_tree_int (len2, 1024) == 1)
    return false;

  if (is_gimple_call (stmt1))
    {
      /* If first stmt is a call, it needs to be memcpy
	 or mempcpy, with string literal as second argument and
	 constant length.  */
      callee1 = gimple_call_fndecl (stmt1);
      if (callee1 == NULL_TREE
	  || !fndecl_built_in_p (callee1, BUILT_IN_NORMAL)
	  || gimple_call_num_args (stmt1) != 3)
	return false;
      if (DECL_FUNCTION_CODE (callee1) != BUILT_IN_MEMCPY
	  && DECL_FUNCTION_CODE (callee1) != BUILT_IN_MEMPCPY)
	return false;
      ptr1 = gimple_call_arg (stmt1, 0);
      src1 = gimple_call_arg (stmt1, 1);
      len1 = gimple_call_arg (stmt1, 2);
      lhs1 = gimple_call_lhs (stmt1);
      if (!tree_fits_uhwi_p (len1))
	return false;
      str1 = string_constant (src1, &off1, NULL, NULL);
      if (str1 == NULL_TREE)
	return false;
      if (!tree_fits_uhwi_p (off1)
	  || compare_tree_int (off1, TREE_STRING_LENGTH (str1) - 1) > 0
	  || compare_tree_int (len1, TREE_STRING_LENGTH (str1)
				     - tree_to_uhwi (off1)) > 0
	  || TREE_CODE (TREE_TYPE (str1)) != ARRAY_TYPE
	  || TYPE_MODE (TREE_TYPE (TREE_TYPE (str1)))
	     != TYPE_MODE (char_type_node))
	return false;
    }
  else if (gimple_assign_single_p (stmt1))
    {
      /* Otherwise look for length 1 memcpy optimized into
	 assignment.  */
      ptr1 = gimple_assign_lhs (stmt1);
      src1 = gimple_assign_rhs1 (stmt1);
      if (TREE_CODE (ptr1) != MEM_REF
	  || TYPE_MODE (TREE_TYPE (ptr1)) != TYPE_MODE (char_type_node)
	  || !tree_fits_shwi_p (src1))
	return false;
      ptr1 = build_fold_addr_expr (ptr1);
      STRIP_USELESS_TYPE_CONVERSION (ptr1);
      callee1 = NULL_TREE;
      len1 = size_one_node;
      lhs1 = NULL_TREE;
      off1 = size_zero_node;
      str1 = NULL_TREE;
    }
  else
    return false;

  diff = constant_pointer_difference (ptr1, ptr2);
  if (diff == NULL && lhs1 != NULL)
    {
      diff = constant_pointer_difference (lhs1, ptr2);
      if (DECL_FUNCTION_CODE (callee1) == BUILT_IN_MEMPCPY
	  && diff != NULL)
	diff = size_binop (PLUS_EXPR, diff,
			   fold_convert (sizetype, len1));
    }
  /* If the difference between the second and first destination pointer
     is not constant, or is bigger than memcpy length, bail out.  */
  if (diff == NULL
      || !tree_fits_uhwi_p (diff)
      || tree_int_cst_lt (len1, diff)
      || compare_tree_int (diff, 1024) == 1)
    return false;

  /* Use maximum of difference plus memset length and memcpy length
     as the new memcpy length, if it is too big, bail out.  */
  src_len = tree_to_uhwi (diff);
  src_len += tree_to_uhwi (len2);
  if (src_len < tree_to_uhwi (len1))
    src_len = tree_to_uhwi (len1);
  if (src_len > 1024)
    return false;

  /* If mempcpy value is used elsewhere, bail out, as mempcpy
     with bigger length will return different result.  */
  if (lhs1 != NULL_TREE
      && DECL_FUNCTION_CODE (callee1) == BUILT_IN_MEMPCPY
      && (TREE_CODE (lhs1) != SSA_NAME
	  || !single_imm_use (lhs1, &use_p, &use_stmt)
	  || use_stmt != stmt2))
    return false;

  /* If anything reads memory in between memcpy and memset
     call, the modified memcpy call might change it.  */
  vdef = gimple_vdef (stmt1);
  if (vdef != NULL
      && (!single_imm_use (vdef, &use_p, &use_stmt)
	  || use_stmt != stmt2))
    return false;

  ptr1_align = get_pointer_alignment (ptr1);
  /* Construct the new source string literal.  */
  src_buf = XALLOCAVEC (char, src_len + 1);
  if (callee1)
    memcpy (src_buf,
	    TREE_STRING_POINTER (str1) + tree_to_uhwi (off1),
	    tree_to_uhwi (len1));
  else
    src_buf[0] = tree_to_shwi (src1);
  memset (src_buf + tree_to_uhwi (diff),
	  tree_to_shwi (val2), tree_to_uhwi (len2));
  src_buf[src_len] = '\0';
  /* Neither builtin_strncpy_read_str nor builtin_memcpy_read_str
     handle embedded '\0's.  */
  if (strlen (src_buf) != src_len)
    return false;
  rtl_profile_for_bb (gimple_bb (stmt2));
  /* If the new memcpy wouldn't be emitted by storing the literal
     by pieces, this optimization might enlarge .rodata too much,
     as commonly used string literals couldn't be shared any
     longer.  */
  if (!can_store_by_pieces (src_len,
			    builtin_strncpy_read_str,
			    src_buf, ptr1_align, false))
    return false;

  new_str_cst = build_string_literal (src_len, src_buf);
  if (callee1)
    {
      /* If STMT1 is a mem{,p}cpy call, adjust it and remove
	 memset call.  */
      if (lhs1 && DECL_FUNCTION_CODE (callee1) == BUILT_IN_MEMPCPY)
	gimple_call_set_lhs (stmt1, NULL_TREE);
      gimple_call_set_arg (stmt1, 1, new_str_cst);
      gimple_call_set_arg (stmt1, 2,
			   build_int_cst (TREE_TYPE (len1), src_len));
      update_stmt (stmt1);
      unlink_stmt_vdef (stmt2);
      gsi_replace (gsi_p, gimple_build_nop (), false);
      fwprop_invalidate_lattice (gimple_get_lhs (stmt2));
      release_defs (stmt2);
      if (lhs1 && DECL_FUNCTION_CODE (callee1) == BUILT_IN_MEMPCPY)
	{
	  fwprop_invalidate_lattice (lhs1);
	  release_ssa_name (lhs1);
	}
      return true;
    }
  else
    {
      /* Otherwise, if STMT1 is length 1 memcpy optimized into
	 assignment, remove STMT1 and change memset call into
	 memcpy call.  */
      gimple_stmt_iterator gsi = gsi_for_stmt (stmt1);

      if (!is_gimple_val (ptr1))
	ptr1 = force_gimple_operand_gsi (gsi_p, ptr1, true, NULL_TREE,
					 true, GSI_SAME_STMT);
      tree fndecl = builtin_decl_explicit (BUILT_IN_MEMCPY);
      gimple_call_set_fndecl (stmt2, fndecl);
      gimple_call_set_fntype (stmt2,
			      TREE_TYPE (fndecl));
      gimple_call_set_arg (stmt2, 0, ptr1);
      gimple_call_set_arg (stmt2, 1, new_str_cst);
      gimple_call_set_arg (stmt2, 2,
			   build_int_cst (TREE_TYPE (len2), src_len));
      unlink_stmt_vdef (stmt1);
      gsi_remove (&gsi, true);
      fwprop_invalidate_lattice (gimple_get_lhs (stmt1));
      release_defs (stmt1);
      update_stmt (stmt2);
      return false;
    }
}


/* Try to optimize out __builtin_stack_restore.  Optimize it out
   if there is another __builtin_stack_restore in the same basic
   block and no calls or ASM_EXPRs are in between, or if this block's
   only outgoing edge is to EXIT_BLOCK and there are no calls or
   ASM_EXPRs after this __builtin_stack_restore.
   Note restore right before a noreturn function is not needed.
   And skip some cheap calls that will most likely become an instruction.
   Restoring the stack before a call is important to be able to keep
   stack usage down so that call does not run out of stack.  */


static bool
optimize_stack_restore (gimple_stmt_iterator *gsi, gimple *call)
{
  if (!fold_before_rtl_expansion_p ())
    return false;
  tree callee;
  gimple *stmt;

  basic_block bb = gsi_bb (*gsi);

  if (gimple_call_num_args (call) != 1
      || TREE_CODE (gimple_call_arg (call, 0)) != SSA_NAME
      || !POINTER_TYPE_P (TREE_TYPE (gimple_call_arg (call, 0))))
    return false;

  gimple_stmt_iterator i = *gsi;
  for (gsi_next (&i); !gsi_end_p (i); gsi_next (&i))
    {
      stmt = gsi_stmt (i);
      if (is_a<gasm*> (stmt))
	return false;
      gcall *call = dyn_cast<gcall*>(stmt);
      if (!call)
	continue;

      /* We can remove the restore in front of noreturn
	 calls.  Since the restore will happen either
	 via an unwind/longjmp or not at all. */
      if (gimple_call_noreturn_p (call))
	break;

      /* Internal calls are ok, to bypass
	 check first since fndecl will be null. */
      if (gimple_call_internal_p (call))
	continue;

      callee = gimple_call_fndecl (call);
      /* Non-builtin calls are not ok. */
      if (!callee
	  || !fndecl_built_in_p (callee))
	return false;

      /* Do not remove stack updates before strub leave.  */
      if (fndecl_built_in_p (callee, BUILT_IN___STRUB_LEAVE)
	  /* Alloca calls are not ok either. */
	  || fndecl_builtin_alloc_p (callee))
	return false;

      if (fndecl_built_in_p (callee, BUILT_IN_STACK_RESTORE))
	goto second_stack_restore;

      /* If not a simple or inexpensive builtin, then it is not ok either. */
      if (!is_simple_builtin (callee)
	  && !is_inexpensive_builtin (callee))
	return false;
    }

  /* Allow one successor of the exit block, or zero successors.  */
  switch (EDGE_COUNT (bb->succs))
    {
    case 0:
      break;
    case 1:
      if (single_succ_edge (bb)->dest != EXIT_BLOCK_PTR_FOR_FN (cfun))
	return false;
      break;
    default:
      return false;
    }
 second_stack_restore:

  /* If there's exactly one use, then zap the call to __builtin_stack_save.
     If there are multiple uses, then the last one should remove the call.
     In any case, whether the call to __builtin_stack_save can be removed
     or not is irrelevant to removing the call to __builtin_stack_restore.  */
  if (has_single_use (gimple_call_arg (call, 0)))
    {
      gimple *stack_save = SSA_NAME_DEF_STMT (gimple_call_arg (call, 0));
      if (is_gimple_call (stack_save))
	{
	  callee = gimple_call_fndecl (stack_save);
	  if (callee && fndecl_built_in_p (callee, BUILT_IN_STACK_SAVE))
	    {
	      gimple_stmt_iterator stack_save_gsi;
	      tree rhs;

	      stack_save_gsi = gsi_for_stmt (stack_save);
	      rhs = build_int_cst (TREE_TYPE (gimple_call_arg (call, 0)), 0);
	      replace_call_with_value (&stack_save_gsi, rhs);
	    }
	}
    }

  /* No effect, so the statement will be deleted.  */
  replace_call_with_value (gsi, NULL_TREE);
  return true;
}

/* Optimizes strlen (s) ==/!= 0 to *s ==/!= 0. */
static bool
optimize_strlen_comp (gimple_stmt_iterator *gsi, gimple *call)
{
  if (!fold_before_rtl_expansion_p ())
    return false;

  tree lhs = gimple_call_lhs (call);
  if (lhs == NULL_TREE || use_in_zero_equality (lhs, true) == NULL)
    return false;

  /* The string passed to strlen. */
  tree ptr = gimple_call_arg (call, 0);

  /* Dereference the string. */
  tree deref = fold_build2 (MEM_REF, char_type_node, ptr,
			    build_zero_cst (ptr_type_node));

  /* Perform a type conversion. */
  deref = fold_convert_loc (gimple_location (call),
			    TREE_TYPE (lhs),
			    deref);

  /* Replace the original call to strlen with the dereference we just built. */
  gimplify_and_update_call_from_tree (gsi, deref);

  return true;
}

/* *GSI_P is a GIMPLE_CALL to a builtin function.
   Optimize
   memcpy (p, "abcd", 4);
   memset (p + 4, ' ', 3);
   into
   memcpy (p, "abcd   ", 7);
   call if the latter can be stored by pieces during expansion.

   Optimize
   memchr ("abcd", a, 4) == 0;
   or
   memchr ("abcd", a, 4) != 0;
   to
   (a == 'a' || a == 'b' || a == 'c' || a == 'd') == 0
   or
   (a == 'a' || a == 'b' || a == 'c' || a == 'd') != 0

   Also canonicalize __atomic_fetch_op (p, x, y) op x
   to __atomic_op_fetch (p, x, y) or
   __atomic_op_fetch (p, x, y) iop x
   to __atomic_fetch_op (p, x, y) when possible (also __sync).  */

static bool
simplify_builtin_call (gimple_stmt_iterator *gsi_p, tree callee2, bool full_walk)
{
  gimple *stmt2 = gsi_stmt (*gsi_p);
  enum built_in_function other_atomic = END_BUILTINS;
  enum tree_code atomic_op = ERROR_MARK;

  switch (DECL_FUNCTION_CODE (callee2))
    {
    case BUILT_IN_STRLEN:
      return optimize_strlen_comp (gsi_p, as_a<gcall*>(stmt2));
    case BUILT_IN_STACK_RESTORE:
      return optimize_stack_restore (gsi_p, as_a<gcall*>(stmt2));
    case BUILT_IN_MEMCMP:
    case BUILT_IN_MEMCMP_EQ:
      return simplify_builtin_memcmp (gsi_p, as_a<gcall*>(stmt2));
    case BUILT_IN_MEMCHR:
      return simplify_builtin_memchr (gsi_p, as_a<gcall*>(stmt2));

    case BUILT_IN_MEMSET:
      if (gimple_call_num_args (stmt2) == 3)
	{
	  /* Try to prop the zeroing/value of the memset to memcpy
	     if the dest is an address and the value is a constant. */
	  optimize_aggr_zeroprop (stmt2, full_walk);
	}
      return simplify_builtin_memcpy_memset (gsi_p, as_a<gcall*>(stmt2));

 #define CASE_ATOMIC(NAME, OTHER, OP) \
    case BUILT_IN_##NAME##_1:						\
    case BUILT_IN_##NAME##_2:						\
    case BUILT_IN_##NAME##_4:						\
    case BUILT_IN_##NAME##_8:						\
    case BUILT_IN_##NAME##_16:						\
      atomic_op = OP;							\
      other_atomic							\
	= (enum built_in_function) (BUILT_IN_##OTHER##_1		\
				    + (DECL_FUNCTION_CODE (callee2)	\
				       - BUILT_IN_##NAME##_1));		\
      goto handle_atomic_fetch_op;

    CASE_ATOMIC (ATOMIC_FETCH_ADD, ATOMIC_ADD_FETCH, PLUS_EXPR)
    CASE_ATOMIC (ATOMIC_FETCH_SUB, ATOMIC_SUB_FETCH, MINUS_EXPR)
    CASE_ATOMIC (ATOMIC_FETCH_AND, ATOMIC_AND_FETCH, BIT_AND_EXPR)
    CASE_ATOMIC (ATOMIC_FETCH_XOR, ATOMIC_XOR_FETCH, BIT_XOR_EXPR)
    CASE_ATOMIC (ATOMIC_FETCH_OR, ATOMIC_OR_FETCH, BIT_IOR_EXPR)

    CASE_ATOMIC (SYNC_FETCH_AND_ADD, SYNC_ADD_AND_FETCH, PLUS_EXPR)
    CASE_ATOMIC (SYNC_FETCH_AND_SUB, SYNC_SUB_AND_FETCH, MINUS_EXPR)
    CASE_ATOMIC (SYNC_FETCH_AND_AND, SYNC_AND_AND_FETCH, BIT_AND_EXPR)
    CASE_ATOMIC (SYNC_FETCH_AND_XOR, SYNC_XOR_AND_FETCH, BIT_XOR_EXPR)
    CASE_ATOMIC (SYNC_FETCH_AND_OR, SYNC_OR_AND_FETCH, BIT_IOR_EXPR)

    CASE_ATOMIC (ATOMIC_ADD_FETCH, ATOMIC_FETCH_ADD, MINUS_EXPR)
    CASE_ATOMIC (ATOMIC_SUB_FETCH, ATOMIC_FETCH_SUB, PLUS_EXPR)
    CASE_ATOMIC (ATOMIC_XOR_FETCH, ATOMIC_FETCH_XOR, BIT_XOR_EXPR)

    CASE_ATOMIC (SYNC_ADD_AND_FETCH, SYNC_FETCH_AND_ADD, MINUS_EXPR)
    CASE_ATOMIC (SYNC_SUB_AND_FETCH, SYNC_FETCH_AND_SUB, PLUS_EXPR)
    CASE_ATOMIC (SYNC_XOR_AND_FETCH, SYNC_FETCH_AND_XOR, BIT_XOR_EXPR)

#undef CASE_ATOMIC

    handle_atomic_fetch_op:
      if (gimple_call_num_args (stmt2) >= 2 && gimple_call_lhs (stmt2))
	{
	  tree lhs2 = gimple_call_lhs (stmt2), lhsc = lhs2;
	  tree arg = gimple_call_arg (stmt2, 1);
	  gimple *use_stmt, *cast_stmt = NULL;
	  use_operand_p use_p;
	  tree ndecl = builtin_decl_explicit (other_atomic);

	  if (ndecl == NULL_TREE || !single_imm_use (lhs2, &use_p, &use_stmt))
	    break;

	  if (gimple_assign_cast_p (use_stmt))
	    {
	      cast_stmt = use_stmt;
	      lhsc = gimple_assign_lhs (cast_stmt);
	      if (lhsc == NULL_TREE
		  || !INTEGRAL_TYPE_P (TREE_TYPE (lhsc))
		  || (TYPE_PRECISION (TREE_TYPE (lhsc))
		      != TYPE_PRECISION (TREE_TYPE (lhs2)))
		  || !single_imm_use (lhsc, &use_p, &use_stmt))
		{
		  use_stmt = cast_stmt;
		  cast_stmt = NULL;
		  lhsc = lhs2;
		}
	    }

	  bool ok = false;
	  tree oarg = NULL_TREE;
	  enum tree_code ccode = ERROR_MARK;
	  tree crhs1 = NULL_TREE, crhs2 = NULL_TREE;
	  auto assign = dyn_cast<gassign *> (use_stmt);
	  if (assign && gimple_assign_rhs_code (assign) == atomic_op)
	    {
	      if (gimple_assign_rhs1 (assign) == lhsc)
		oarg = gimple_assign_rhs2 (assign);
	      else if (atomic_op != MINUS_EXPR)
		oarg = gimple_assign_rhs1 (assign);
	    }
	  else if (atomic_op == MINUS_EXPR
		   && assign
		   && gimple_assign_rhs_code (assign) == PLUS_EXPR
		   && TREE_CODE (arg) == INTEGER_CST
		   && (TREE_CODE (gimple_assign_rhs2 (assign))
		       == INTEGER_CST))
	    {
	      tree a = fold_convert (TREE_TYPE (lhs2), arg);
	      tree o = fold_convert (TREE_TYPE (lhs2),
				     gimple_assign_rhs2 (assign));
	      if (wi::to_wide (a) == wi::neg (wi::to_wide (o)))
		ok = true;
	    }
	  else if (atomic_op == BIT_AND_EXPR || atomic_op == BIT_IOR_EXPR)
	    ;
	  else if (gimple_code (use_stmt) == GIMPLE_COND)
	    {
	      ccode = gimple_cond_code (use_stmt);
	      crhs1 = gimple_cond_lhs (use_stmt);
	      crhs2 = gimple_cond_rhs (use_stmt);
	    }
	  else if (auto assign = dyn_cast<gassign *> (use_stmt))
	    {
	      if (gimple_assign_rhs_class (assign) == GIMPLE_BINARY_RHS)
		{
		  ccode = gimple_assign_rhs_code (assign);
		  crhs1 = gimple_assign_rhs1 (assign);
		  crhs2 = gimple_assign_rhs2 (assign);
		}
	    }
	  if (ccode == EQ_EXPR || ccode == NE_EXPR)
	    {
	      /* Deal with x - y == 0 or x ^ y == 0
		 being optimized into x == y and x + cst == 0
		 into x == -cst.  */
	      tree o = NULL_TREE;
	      if (crhs1 == lhsc)
		o = crhs2;
	      else if (crhs2 == lhsc)
		o = crhs1;
	      if (o && atomic_op != PLUS_EXPR)
		oarg = o;
	      else if (o
		       && TREE_CODE (o) == INTEGER_CST
		       && TREE_CODE (arg) == INTEGER_CST)
		{
		  tree a = fold_convert (TREE_TYPE (lhs2), arg);
		  o = fold_convert (TREE_TYPE (lhs2), o);
		  if (wi::to_wide (a) == wi::neg (wi::to_wide (o)))
		    ok = true;
		}
	    }
	  if (oarg && !ok)
	    {
	      if (operand_equal_p (arg, oarg, 0))
		ok = true;
	      else if (TREE_CODE (arg) == SSA_NAME
		       && TREE_CODE (oarg) == SSA_NAME)
		{
		  tree oarg2 = oarg;
		  if (gimple_assign_cast_p (SSA_NAME_DEF_STMT (oarg)))
		    {
		      gimple *g = SSA_NAME_DEF_STMT (oarg);
		      oarg2 = gimple_assign_rhs1 (g);
		      if (TREE_CODE (oarg2) != SSA_NAME
			  || !INTEGRAL_TYPE_P (TREE_TYPE (oarg2))
			  || (TYPE_PRECISION (TREE_TYPE (oarg2))
			      != TYPE_PRECISION (TREE_TYPE (oarg))))
			oarg2 = oarg;
		    }
		  if (gimple_assign_cast_p (SSA_NAME_DEF_STMT (arg)))
		    {
		      gimple *g = SSA_NAME_DEF_STMT (arg);
		      tree rhs1 = gimple_assign_rhs1 (g);
		      /* Handle e.g.
			 x.0_1 = (long unsigned int) x_4(D);
			 _2 = __atomic_fetch_add_8 (&vlong, x.0_1, 0);
			 _3 = (long int) _2;
			 _7 = x_4(D) + _3;  */
		      if (rhs1 == oarg || rhs1 == oarg2)
			ok = true;
		      /* Handle e.g.
			 x.18_1 = (short unsigned int) x_5(D);
			 _2 = (int) x.18_1;
			 _3 = __atomic_fetch_xor_2 (&vshort, _2, 0);
			 _4 = (short int) _3;
			 _8 = x_5(D) ^ _4;
			 This happens only for char/short.  */
		      else if (TREE_CODE (rhs1) == SSA_NAME
			       && INTEGRAL_TYPE_P (TREE_TYPE (rhs1))
			       && (TYPE_PRECISION (TREE_TYPE (rhs1))
				   == TYPE_PRECISION (TREE_TYPE (lhs2))))
			{
			  g = SSA_NAME_DEF_STMT (rhs1);
			  if (gimple_assign_cast_p (g)
			      && (gimple_assign_rhs1 (g) == oarg
				  || gimple_assign_rhs1 (g) == oarg2))
			    ok = true;
			}
		    }
		  if (!ok && arg == oarg2)
		    /* Handle e.g.
		       _1 = __sync_fetch_and_add_4 (&v, x_5(D));
		       _2 = (int) _1;
		       x.0_3 = (int) x_5(D);
		       _7 = _2 + x.0_3;  */
		    ok = true;
		}
	    }

	  if (ok)
	    {
	      tree new_lhs = make_ssa_name (TREE_TYPE (lhs2));
	      gimple_call_set_lhs (stmt2, new_lhs);
	      gimple_call_set_fndecl (stmt2, ndecl);
	      gimple_stmt_iterator gsi = gsi_for_stmt (use_stmt);
	      if (ccode == ERROR_MARK)
		gimple_assign_set_rhs_with_ops (&gsi, cast_stmt
						? NOP_EXPR : SSA_NAME,
						new_lhs);
	      else
		{
		  crhs1 = new_lhs;
		  crhs2 = build_zero_cst (TREE_TYPE (lhs2));
		  if (gimple_code (use_stmt) == GIMPLE_COND)
		    {
		      gcond *cond_stmt = as_a <gcond *> (use_stmt);
		      gimple_cond_set_lhs (cond_stmt, crhs1);
		      gimple_cond_set_rhs (cond_stmt, crhs2);
		    }
		  else if (gimple_assign_rhs_class (use_stmt)
			   == GIMPLE_BINARY_RHS)
		    {
		      gimple_assign_set_rhs1 (use_stmt, crhs1);
		      gimple_assign_set_rhs2 (use_stmt, crhs2);
		    }
		}
	      update_stmt (use_stmt);
	      if (atomic_op != BIT_AND_EXPR
		  && atomic_op != BIT_IOR_EXPR
		  && !stmt_ends_bb_p (stmt2))
		{
		  /* For the benefit of debug stmts, emit stmt(s) to set
		     lhs2 to the value it had from the new builtin.
		     E.g. if it was previously:
		     lhs2 = __atomic_fetch_add_8 (ptr, arg, 0);
		     emit:
		     new_lhs = __atomic_add_fetch_8 (ptr, arg, 0);
		     lhs2 = new_lhs - arg;
		     We also keep cast_stmt if any in the IL for
		     the same reasons.
		     These stmts will be DCEd later and proper debug info
		     will be emitted.
		     This is only possible for reversible operations
		     (+/-/^) and without -fnon-call-exceptions.  */
		  gsi = gsi_for_stmt (stmt2);
		  tree type = TREE_TYPE (lhs2);
		  if (TREE_CODE (arg) == INTEGER_CST)
		    arg = fold_convert (type, arg);
		  else if (!useless_type_conversion_p (type, TREE_TYPE (arg)))
		    {
		      tree narg = make_ssa_name (type);
		      gimple *g = gimple_build_assign (narg, NOP_EXPR, arg);
		      gsi_insert_after (&gsi, g, GSI_NEW_STMT);
		      arg = narg;
		    }
		  enum tree_code rcode;
		  switch (atomic_op)
		    {
		    case PLUS_EXPR: rcode = MINUS_EXPR; break;
		    case MINUS_EXPR: rcode = PLUS_EXPR; break;
		    case BIT_XOR_EXPR: rcode = atomic_op; break;
		    default: gcc_unreachable ();
		    }
		  gimple *g = gimple_build_assign (lhs2, rcode, new_lhs, arg);
		  gsi_insert_after (&gsi, g, GSI_NEW_STMT);
		  update_stmt (stmt2);
		}
	      else
		{
		  /* For e.g.
		     lhs2 = __atomic_fetch_or_8 (ptr, arg, 0);
		     after we change it to
		     new_lhs = __atomic_or_fetch_8 (ptr, arg, 0);
		     there is no way to find out the lhs2 value (i.e.
		     what the atomic memory contained before the operation),
		     values of some bits are lost.  We have checked earlier
		     that we don't have any non-debug users except for what
		     we are already changing, so we need to reset the
		     debug stmts and remove the cast_stmt if any.  */
		  imm_use_iterator iter;
		  FOR_EACH_IMM_USE_STMT (use_stmt, iter, lhs2)
		    if (use_stmt != cast_stmt)
		      {
			gcc_assert (is_gimple_debug (use_stmt));
			gimple_debug_bind_reset_value (use_stmt);
			update_stmt (use_stmt);
		      }
		  if (cast_stmt)
		    {
		      gsi = gsi_for_stmt (cast_stmt);
		      gsi_remove (&gsi, true);
		    }
		  update_stmt (stmt2);
		  release_ssa_name (lhs2);
		}
	    }
	}
      break;

    default:
      break;
    }
  return false;
}

/* Given a ssa_name in NAME see if it was defined by an assignment and
   set CODE to be the code and ARG1 to the first operand on the rhs and ARG2
   to the second operand on the rhs. */

static inline void
defcodefor_name (tree name, enum tree_code *code, tree *arg1, tree *arg2)
{
  enum tree_code code1;
  tree arg11;
  tree arg21;
  tree arg31;
  enum gimple_rhs_class grhs_class;

  code1 = TREE_CODE (name);
  arg11 = name;
  arg21 = NULL_TREE;
  arg31 = NULL_TREE;
  grhs_class = get_gimple_rhs_class (code1);

  if (code1 == SSA_NAME)
    {
      auto def = safe_dyn_cast<gassign *> (SSA_NAME_DEF_STMT (name));

      if (def && can_propagate_from (def))
	{
	  code1 = gimple_assign_rhs_code (def);
	  arg11 = gimple_assign_rhs1 (def);
          arg21 = gimple_assign_rhs2 (def);
          arg31 = gimple_assign_rhs3 (def);
	}
    }
  else if (grhs_class != GIMPLE_SINGLE_RHS)
    code1 = ERROR_MARK;

  *code = code1;
  *arg1 = arg11;
  if (arg2)
    *arg2 = arg21;
  if (arg31)
    *code = ERROR_MARK;
}


/* Recognize rotation patterns.  Return true if a transformation
   applied, otherwise return false.

   We are looking for X with unsigned type T with bitsize B, OP being
   +, | or ^, some type T2 wider than T.  For:
   (X << CNT1) OP (X >> CNT2)				iff CNT1 + CNT2 == B
   ((T) ((T2) X << CNT1)) OP ((T) ((T2) X >> CNT2))	iff CNT1 + CNT2 == B

   transform these into:
   X r<< CNT1

   Or for:
   (X << Y) OP (X >> (B - Y))
   (X << (int) Y) OP (X >> (int) (B - Y))
   ((T) ((T2) X << Y)) OP ((T) ((T2) X >> (B - Y)))
   ((T) ((T2) X << (int) Y)) OP ((T) ((T2) X >> (int) (B - Y)))
   (X << Y) | (X >> ((-Y) & (B - 1)))
   (X << (int) Y) | (X >> (int) ((-Y) & (B - 1)))
   ((T) ((T2) X << Y)) | ((T) ((T2) X >> ((-Y) & (B - 1))))
   ((T) ((T2) X << (int) Y)) | ((T) ((T2) X >> (int) ((-Y) & (B - 1))))

   transform these into (last 2 only if ranger can prove Y < B
   or Y = N * B):
   X r<< Y
   or
   X r<< (& & (B - 1))
   The latter for the forms with T2 wider than T if ranger can't prove Y < B.

   Or for:
   (X << (Y & (B - 1))) | (X >> ((-Y) & (B - 1)))
   (X << (int) (Y & (B - 1))) | (X >> (int) ((-Y) & (B - 1)))
   ((T) ((T2) X << (Y & (B - 1)))) | ((T) ((T2) X >> ((-Y) & (B - 1))))
   ((T) ((T2) X << (int) (Y & (B - 1)))) \
     | ((T) ((T2) X >> (int) ((-Y) & (B - 1))))

   transform these into:
   X r<< (Y & (B - 1))

   Note, in the patterns with T2 type, the type of OP operands
   might be even a signed type, but should have precision B.
   Expressions with & (B - 1) should be recognized only if B is
   a power of 2.  */

static bool
simplify_rotate (gimple_stmt_iterator *gsi)
{
  gimple *stmt = gsi_stmt (*gsi);
  tree arg[2], rtype, rotcnt = NULL_TREE;
  tree def_arg1[2], def_arg2[2];
  enum tree_code def_code[2];
  tree lhs;
  int i;
  bool swapped_p = false;
  gimple *g;
  gimple *def_arg_stmt[2] = { NULL, NULL };
  int wider_prec = 0;
  bool add_masking = false;

  arg[0] = gimple_assign_rhs1 (stmt);
  arg[1] = gimple_assign_rhs2 (stmt);
  rtype = TREE_TYPE (arg[0]);

  /* Only create rotates in complete modes.  Other cases are not
     expanded properly.  */
  if (!INTEGRAL_TYPE_P (rtype)
      || !type_has_mode_precision_p (rtype))
    return false;

  for (i = 0; i < 2; i++)
    {
      defcodefor_name (arg[i], &def_code[i], &def_arg1[i], &def_arg2[i]);
      if (TREE_CODE (arg[i]) == SSA_NAME)
	def_arg_stmt[i] = SSA_NAME_DEF_STMT (arg[i]);
    }

  /* Look through narrowing (or same precision) conversions.  */
  if (CONVERT_EXPR_CODE_P (def_code[0])
      && CONVERT_EXPR_CODE_P (def_code[1])
      && INTEGRAL_TYPE_P (TREE_TYPE (def_arg1[0]))
      && INTEGRAL_TYPE_P (TREE_TYPE (def_arg1[1]))
      && TYPE_PRECISION (TREE_TYPE (def_arg1[0]))
	 == TYPE_PRECISION (TREE_TYPE (def_arg1[1]))
      && TYPE_PRECISION (TREE_TYPE (def_arg1[0])) >= TYPE_PRECISION (rtype)
      && has_single_use (arg[0])
      && has_single_use (arg[1]))
    {
      wider_prec = TYPE_PRECISION (TREE_TYPE (def_arg1[0]));
      for (i = 0; i < 2; i++)
	{
	  arg[i] = def_arg1[i];
	  defcodefor_name (arg[i], &def_code[i], &def_arg1[i], &def_arg2[i]);
	  if (TREE_CODE (arg[i]) == SSA_NAME)
	    def_arg_stmt[i] = SSA_NAME_DEF_STMT (arg[i]);
	}
    }
  else
    {
      /* Handle signed rotate; the RSHIFT_EXPR has to be done
	 in unsigned type but LSHIFT_EXPR could be signed.  */
      i = (def_code[0] == LSHIFT_EXPR || def_code[0] == RSHIFT_EXPR);
      if (CONVERT_EXPR_CODE_P (def_code[i])
	  && (def_code[1 - i] == LSHIFT_EXPR || def_code[1 - i] == RSHIFT_EXPR)
	  && INTEGRAL_TYPE_P (TREE_TYPE (def_arg1[i]))
	  && TYPE_PRECISION (rtype) == TYPE_PRECISION (TREE_TYPE (def_arg1[i]))
	  && has_single_use (arg[i]))
	{
	  arg[i] = def_arg1[i];
	  defcodefor_name (arg[i], &def_code[i], &def_arg1[i], &def_arg2[i]);
	  if (TREE_CODE (arg[i]) == SSA_NAME)
	    def_arg_stmt[i] = SSA_NAME_DEF_STMT (arg[i]);
	}
    }

  /* One operand has to be LSHIFT_EXPR and one RSHIFT_EXPR.  */
  for (i = 0; i < 2; i++)
    if (def_code[i] != LSHIFT_EXPR && def_code[i] != RSHIFT_EXPR)
      return false;
    else if (!has_single_use (arg[i]))
      return false;
  if (def_code[0] == def_code[1])
    return false;

  /* If we've looked through narrowing conversions before, look through
     widening conversions from unsigned type with the same precision
     as rtype here.  */
  if (TYPE_PRECISION (TREE_TYPE (def_arg1[0])) != TYPE_PRECISION (rtype))
    for (i = 0; i < 2; i++)
      {
	tree tem;
	enum tree_code code;
	defcodefor_name (def_arg1[i], &code, &tem, NULL);
	if (!CONVERT_EXPR_CODE_P (code)
	    || !INTEGRAL_TYPE_P (TREE_TYPE (tem))
	    || TYPE_PRECISION (TREE_TYPE (tem)) != TYPE_PRECISION (rtype))
	  return false;
	def_arg1[i] = tem;
      }
  /* Both shifts have to use the same first operand.  */
  if (!operand_equal_for_phi_arg_p (def_arg1[0], def_arg1[1])
      || !types_compatible_p (TREE_TYPE (def_arg1[0]),
			      TREE_TYPE (def_arg1[1])))
    {
      if ((TYPE_PRECISION (TREE_TYPE (def_arg1[0]))
	   != TYPE_PRECISION (TREE_TYPE (def_arg1[1])))
	  || (TYPE_UNSIGNED (TREE_TYPE (def_arg1[0]))
	      == TYPE_UNSIGNED (TREE_TYPE (def_arg1[1]))))
	return false;

      /* Handle signed rotate; the RSHIFT_EXPR has to be done
	 in unsigned type but LSHIFT_EXPR could be signed.  */
      i = def_code[0] != RSHIFT_EXPR;
      if (!TYPE_UNSIGNED (TREE_TYPE (def_arg1[i])))
	return false;

      tree tem;
      enum tree_code code;
      defcodefor_name (def_arg1[i], &code, &tem, NULL);
      if (!CONVERT_EXPR_CODE_P (code)
	  || !INTEGRAL_TYPE_P (TREE_TYPE (tem))
	  || TYPE_PRECISION (TREE_TYPE (tem)) != TYPE_PRECISION (rtype))
	return false;
      def_arg1[i] = tem;
      if (!operand_equal_for_phi_arg_p (def_arg1[0], def_arg1[1])
	  || !types_compatible_p (TREE_TYPE (def_arg1[0]),
				  TREE_TYPE (def_arg1[1])))
	return false;
    }
  else if (!TYPE_UNSIGNED (TREE_TYPE (def_arg1[0])))
    return false;

  /* CNT1 + CNT2 == B case above.  */
  if (tree_fits_uhwi_p (def_arg2[0])
      && tree_fits_uhwi_p (def_arg2[1])
      && tree_to_uhwi (def_arg2[0])
	 + tree_to_uhwi (def_arg2[1]) == TYPE_PRECISION (rtype))
    rotcnt = def_arg2[0];
  else if (TREE_CODE (def_arg2[0]) != SSA_NAME
	   || TREE_CODE (def_arg2[1]) != SSA_NAME)
    return false;
  else
    {
      tree cdef_arg1[2], cdef_arg2[2], def_arg2_alt[2];
      enum tree_code cdef_code[2];
      gimple *def_arg_alt_stmt[2] = { NULL, NULL };
      int check_range = 0;
      gimple *check_range_stmt = NULL;
      /* Look through conversion of the shift count argument.
	 The C/C++ FE cast any shift count argument to integer_type_node.
	 The only problem might be if the shift count type maximum value
	 is equal or smaller than number of bits in rtype.  */
      for (i = 0; i < 2; i++)
	{
	  def_arg2_alt[i] = def_arg2[i];
	  defcodefor_name (def_arg2[i], &cdef_code[i],
			   &cdef_arg1[i], &cdef_arg2[i]);
	  if (CONVERT_EXPR_CODE_P (cdef_code[i])
	      && INTEGRAL_TYPE_P (TREE_TYPE (cdef_arg1[i]))
	      && TYPE_PRECISION (TREE_TYPE (cdef_arg1[i]))
		 > floor_log2 (TYPE_PRECISION (rtype))
	      && type_has_mode_precision_p (TREE_TYPE (cdef_arg1[i])))
	    {
	      def_arg2_alt[i] = cdef_arg1[i];
	      if (TREE_CODE (def_arg2[i]) == SSA_NAME)
		def_arg_alt_stmt[i] = SSA_NAME_DEF_STMT (def_arg2[i]);
	      defcodefor_name (def_arg2_alt[i], &cdef_code[i],
			       &cdef_arg1[i], &cdef_arg2[i]);
	    }
	  else
	    def_arg_alt_stmt[i] = def_arg_stmt[i];
	}
      for (i = 0; i < 2; i++)
	/* Check for one shift count being Y and the other B - Y,
	   with optional casts.  */
	if (cdef_code[i] == MINUS_EXPR
	    && tree_fits_shwi_p (cdef_arg1[i])
	    && tree_to_shwi (cdef_arg1[i]) == TYPE_PRECISION (rtype)
	    && TREE_CODE (cdef_arg2[i]) == SSA_NAME)
	  {
	    tree tem;
	    enum tree_code code;

	    if (cdef_arg2[i] == def_arg2[1 - i]
		|| cdef_arg2[i] == def_arg2_alt[1 - i])
	      {
		rotcnt = cdef_arg2[i];
		check_range = -1;
		if (cdef_arg2[i] == def_arg2[1 - i])
		  check_range_stmt = def_arg_stmt[1 - i];
		else
		  check_range_stmt = def_arg_alt_stmt[1 - i];
		break;
	      }
	    defcodefor_name (cdef_arg2[i], &code, &tem, NULL);
	    if (CONVERT_EXPR_CODE_P (code)
		&& INTEGRAL_TYPE_P (TREE_TYPE (tem))
		&& TYPE_PRECISION (TREE_TYPE (tem))
		   > floor_log2 (TYPE_PRECISION (rtype))
		&& type_has_mode_precision_p (TREE_TYPE (tem))
		&& (tem == def_arg2[1 - i]
		    || tem == def_arg2_alt[1 - i]))
	      {
		rotcnt = tem;
		check_range = -1;
		if (tem == def_arg2[1 - i])
		  check_range_stmt = def_arg_stmt[1 - i];
		else
		  check_range_stmt = def_arg_alt_stmt[1 - i];
		break;
	      }
	  }
	/* The above sequence isn't safe for Y being 0,
	   because then one of the shifts triggers undefined behavior.
	   This alternative is safe even for rotation count of 0.
	   One shift count is Y and the other (-Y) & (B - 1).
	   Or one shift count is Y & (B - 1) and the other (-Y) & (B - 1).  */
	else if (cdef_code[i] == BIT_AND_EXPR
		 && pow2p_hwi (TYPE_PRECISION (rtype))
		 && tree_fits_shwi_p (cdef_arg2[i])
		 && tree_to_shwi (cdef_arg2[i])
		    == TYPE_PRECISION (rtype) - 1
		 && TREE_CODE (cdef_arg1[i]) == SSA_NAME
		 && gimple_assign_rhs_code (stmt) == BIT_IOR_EXPR)
	  {
	    tree tem;
	    enum tree_code code;

	    defcodefor_name (cdef_arg1[i], &code, &tem, NULL);
	    if (CONVERT_EXPR_CODE_P (code)
		&& INTEGRAL_TYPE_P (TREE_TYPE (tem))
		&& TYPE_PRECISION (TREE_TYPE (tem))
		   > floor_log2 (TYPE_PRECISION (rtype))
		&& type_has_mode_precision_p (TREE_TYPE (tem)))
	      defcodefor_name (tem, &code, &tem, NULL);

	    if (code == NEGATE_EXPR)
	      {
		if (tem == def_arg2[1 - i] || tem == def_arg2_alt[1 - i])
		  {
		    rotcnt = tem;
		    check_range = 1;
		    if (tem == def_arg2[1 - i])
		      check_range_stmt = def_arg_stmt[1 - i];
		    else
		      check_range_stmt = def_arg_alt_stmt[1 - i];
		    break;
		  }
		tree tem2;
		defcodefor_name (tem, &code, &tem2, NULL);
		if (CONVERT_EXPR_CODE_P (code)
		    && INTEGRAL_TYPE_P (TREE_TYPE (tem2))
		    && TYPE_PRECISION (TREE_TYPE (tem2))
		       > floor_log2 (TYPE_PRECISION (rtype))
		    && type_has_mode_precision_p (TREE_TYPE (tem2)))
		  {
		    if (tem2 == def_arg2[1 - i]
			|| tem2 == def_arg2_alt[1 - i])
		      {
			rotcnt = tem2;
			check_range = 1;
			if (tem2 == def_arg2[1 - i])
			  check_range_stmt = def_arg_stmt[1 - i];
			else
			  check_range_stmt = def_arg_alt_stmt[1 - i];
			break;
		      }
		  }
		else
		  tem2 = NULL_TREE;

		if (cdef_code[1 - i] == BIT_AND_EXPR
		    && tree_fits_shwi_p (cdef_arg2[1 - i])
		    && tree_to_shwi (cdef_arg2[1 - i])
		       == TYPE_PRECISION (rtype) - 1
		    && TREE_CODE (cdef_arg1[1 - i]) == SSA_NAME)
		  {
		    if (tem == cdef_arg1[1 - i]
			|| tem2 == cdef_arg1[1 - i])
		      {
			rotcnt = def_arg2[1 - i];
			break;
		      }
		    tree tem3;
		    defcodefor_name (cdef_arg1[1 - i], &code, &tem3, NULL);
		    if (CONVERT_EXPR_CODE_P (code)
			&& INTEGRAL_TYPE_P (TREE_TYPE (tem3))
			&& TYPE_PRECISION (TREE_TYPE (tem3))
			   > floor_log2 (TYPE_PRECISION (rtype))
			&& type_has_mode_precision_p (TREE_TYPE (tem3)))
		      {
			if (tem == tem3 || tem2 == tem3)
			  {
			    rotcnt = def_arg2[1 - i];
			    break;
			  }
		      }
		  }
	      }
	  }
      if (check_range && wider_prec > TYPE_PRECISION (rtype))
	{
	  if (TREE_CODE (rotcnt) != SSA_NAME)
	    return false;
	  int_range_max r;
	  range_query *q = get_range_query (cfun);
	  if (q == get_global_range_query ())
	    q = enable_ranger (cfun);
	  if (!q->range_of_expr (r, rotcnt, check_range_stmt))
	    {
	      if (check_range > 0)
		return false;
	      r.set_varying (TREE_TYPE (rotcnt));
	    }
	  int prec = TYPE_PRECISION (TREE_TYPE (rotcnt));
	  signop sign = TYPE_SIGN (TREE_TYPE (rotcnt));
	  wide_int min = wide_int::from (TYPE_PRECISION (rtype), prec, sign);
	  wide_int max = wide_int::from (wider_prec - 1, prec, sign);
	  if (check_range < 0)
	    max = min;
	  int_range<1> r2 (TREE_TYPE (rotcnt), min, max);
	  r.intersect (r2);
	  if (!r.undefined_p ())
	    {
	      if (check_range > 0)
		{
		  int_range_max r3;
		  for (int i = TYPE_PRECISION (rtype) + 1; i < wider_prec;
		       i += TYPE_PRECISION (rtype))
		    {
		      int j = i + TYPE_PRECISION (rtype) - 2;
		      min = wide_int::from (i, prec, sign);
		      max = wide_int::from (MIN (j, wider_prec - 1),
					    prec, sign);
		      int_range<1> r4 (TREE_TYPE (rotcnt), min, max);
		      r3.union_ (r4);
		    }
		  r.intersect (r3);
		  if (!r.undefined_p ())
		    return false;
		}
	      add_masking = true;
	    }
	}
      if (rotcnt == NULL_TREE)
	return false;
      swapped_p = i != 1;
    }

  if (!useless_type_conversion_p (TREE_TYPE (def_arg2[0]),
				  TREE_TYPE (rotcnt)))
    {
      g = gimple_build_assign (make_ssa_name (TREE_TYPE (def_arg2[0])),
			       NOP_EXPR, rotcnt);
      gsi_insert_before (gsi, g, GSI_SAME_STMT);
      rotcnt = gimple_assign_lhs (g);
    }
  if (add_masking)
    {
      g = gimple_build_assign (make_ssa_name (TREE_TYPE (rotcnt)),
			       BIT_AND_EXPR, rotcnt,
			       build_int_cst (TREE_TYPE (rotcnt),
					      TYPE_PRECISION (rtype) - 1));
      gsi_insert_before (gsi, g, GSI_SAME_STMT);
      rotcnt = gimple_assign_lhs (g);
    }
  lhs = gimple_assign_lhs (stmt);
  if (!useless_type_conversion_p (rtype, TREE_TYPE (def_arg1[0])))
    lhs = make_ssa_name (TREE_TYPE (def_arg1[0]));
  g = gimple_build_assign (lhs,
			   ((def_code[0] == LSHIFT_EXPR) ^ swapped_p)
			   ? LROTATE_EXPR : RROTATE_EXPR, def_arg1[0], rotcnt);
  if (!useless_type_conversion_p (rtype, TREE_TYPE (def_arg1[0])))
    {
      gsi_insert_before (gsi, g, GSI_SAME_STMT);
      g = gimple_build_assign (gimple_assign_lhs (stmt), NOP_EXPR, lhs);
    }
  gsi_replace (gsi, g, false);
  return true;
}


/* Check whether an array contains a valid table according to VALIDATE_FN.  */
template<typename ValidateFn>
static bool
check_table_array (tree ctor, HOST_WIDE_INT &zero_val, unsigned bits,
		  ValidateFn validate_fn)
{
  tree elt, idx;
  unsigned HOST_WIDE_INT i, raw_idx = 0;
  unsigned matched = 0;

  zero_val = 0;

  FOR_EACH_CONSTRUCTOR_ELT (CONSTRUCTOR_ELTS (ctor), i, idx, elt)
    {
      if (!tree_fits_shwi_p (idx))
	return false;
      if (!tree_fits_shwi_p (elt) && TREE_CODE (elt) != RAW_DATA_CST)
	return false;

      unsigned HOST_WIDE_INT index = tree_to_shwi (idx);
      HOST_WIDE_INT val;

      if (TREE_CODE (elt) == INTEGER_CST)
	val = tree_to_shwi (elt);
      else
	{
	  if (raw_idx == (unsigned) RAW_DATA_LENGTH (elt))
	    {
	      raw_idx = 0;
	      continue;
	    }
	  if (TYPE_UNSIGNED (TREE_TYPE (elt)))
	    val = RAW_DATA_UCHAR_ELT (elt, raw_idx);
	  else
	    val = RAW_DATA_SCHAR_ELT (elt, raw_idx);
	  index += raw_idx;
	  raw_idx++;
	  i--;
	}

      if (index > bits * 2)
	return false;

      if (index == 0)
	{
	  zero_val = val;
	  matched++;
	}

      if (val >= 0 && val < bits && validate_fn (val, index))
	matched++;

      if (matched > bits)
	return true;
    }

  return false;
}

/* Check whether a string contains a valid table according to VALIDATE_FN.  */
template<typename ValidateFn>
static bool
check_table_string (tree string, HOST_WIDE_INT &zero_val,unsigned bits,
		    ValidateFn validate_fn)
{
  unsigned HOST_WIDE_INT len = TREE_STRING_LENGTH (string);
  unsigned matched = 0;
  const unsigned char *p = (const unsigned char *) TREE_STRING_POINTER (string);

  if (len < bits || len > bits * 2)
    return false;

  zero_val = p[0];

  for (unsigned i = 0; i < len; i++)
    if (p[i] < bits && validate_fn (p[i], i))
      matched++;

  return matched == bits;
}

/* Check whether CTOR contains a valid table according to VALIDATE_FN.  */
template<typename ValidateFn>
static bool
check_table (tree ctor, tree type, HOST_WIDE_INT &zero_val, unsigned bits,
	     ValidateFn validate_fn)
{
  if (TREE_CODE (ctor) == CONSTRUCTOR)
    return check_table_array (ctor, zero_val, bits, validate_fn);
  else if (TREE_CODE (ctor) == STRING_CST
	   && TYPE_PRECISION (type) == CHAR_TYPE_SIZE)
    return check_table_string (ctor, zero_val, bits, validate_fn);
  return false;
}

/* Match.pd function to match the ctz expression.  */
extern bool gimple_ctz_table_index (tree, tree *, tree (*)(tree));
extern bool gimple_clz_table_index (tree, tree *, tree (*)(tree));
extern bool gimple_clz_msb_iso_table_index (tree, tree *, tree (*)(tree));

/* Recognize count leading and trailing zeroes idioms.
   The canonical form is array[((x & -x) * C) >> SHIFT] where C is a magic
   constant which when multiplied by a power of 2 creates a unique value
   in the top 5 or 6 bits.  This is then indexed into a table which maps it
   to the number of trailing zeroes.  Array[0] is returned so the caller can
   emit an appropriate sequence depending on whether ctz (0) is defined on
   the target.  */

static bool
simplify_count_zeroes (gimple_stmt_iterator *gsi)
{
  gimple *stmt = gsi_stmt (*gsi);
  tree array_ref = gimple_assign_rhs1 (stmt);
  tree res_ops[3];

  gcc_checking_assert (TREE_CODE (array_ref) == ARRAY_REF);

  internal_fn fn = IFN_LAST;
  /* When true, the matched idiom is a CLZ using DeBruijn CTZ on the
     isolated MSB -- see clz_msb_iso_table_index in match.pd.  The
     table stores MSB positions and must satisfy the direct CTZ
     DeBruijn property, so we validate it with the CTZ checkfn even
     though we emit IFN_CLZ code.  */
  bool clz_via_ctz = false;
  /* For CTZ we recognize ((x & -x) * C) >> SHIFT where the array data
     represents the number of trailing zeros.  */
  if (gimple_ctz_table_index (TREE_OPERAND (array_ref, 1), &res_ops[0], NULL))
    fn = IFN_CTZ;
  /* For CLZ we recognize
       x |= x >> 1;
       x |= x >> 2;
       x |= x >> 4;
       x |= x >> 8;
       x |= x >> 16;
       (x * C) >> SHIFT
     where 31 minus the array data represents the number of leading zeros.  */
  else if (gimple_clz_table_index (TREE_OPERAND (array_ref, 1), &res_ops[0],
				   NULL))
    fn = IFN_CLZ;
  /* Variant CLZ idiom: after the OR-cascade sets all bits from 0 to
     the original MSB, (value - (value >> 1)) isolates the MSB as a
     power of two (2^k), and the subsequent DeBruijn multiply-and-shift
     is a CTZ-style lookup on 2^k.  The table stores MSB positions
     directly.  */
  else if (gimple_clz_msb_iso_table_index (TREE_OPERAND (array_ref, 1),
					   &res_ops[0], NULL))
    {
      fn = IFN_CLZ;
      clz_via_ctz = true;
    }
  else
    return false;

  HOST_WIDE_INT zero_val;
  tree type = TREE_TYPE (array_ref);
  tree array = TREE_OPERAND (array_ref, 0);
  tree input_type = TREE_TYPE (res_ops[0]);
  unsigned input_bits = tree_to_shwi (TYPE_SIZE (input_type));

  /* Check the array element type is integral and not wider than 64 bits,
     and the input is an unsigned 32-bit or 64-bit type.  The table values
     are bit positions in [0, input_bits - 1], so any integer element type
     with at least 6 bits of precision suffices; the cap is just to keep
     the transformation simple.  */
  if (!INTEGRAL_TYPE_P (type) || TYPE_PRECISION (type) > 64
      || !TYPE_UNSIGNED (input_type))
    return false;
  if (input_bits != 32 && input_bits != 64)
    return false;

  if (!direct_internal_fn_supported_p (fn, input_type, OPTIMIZE_FOR_BOTH))
    return false;

  /* Check the lower bound of the array is zero.  */
  tree low = array_ref_low_bound (array_ref);
  if (!low || !integer_zerop (low))
    return false;

  /* Check the shift extracts the top 5..7 bits.  */
  unsigned shiftval = tree_to_shwi (res_ops[2]);
  if (shiftval < input_bits - 7 || shiftval > input_bits - 5)
    return false;

  tree ctor = ctor_for_folding (array);
  if (!ctor)
    return false;
  unsigned HOST_WIDE_INT mulval = tree_to_uhwi (res_ops[1]);
  /* CTZ and the MSB-isolation CLZ variant both use the direct CTZ
     DeBruijn check (table[(magic << data) >> shift] == data).  */
  if (fn == IFN_CTZ || clz_via_ctz)
    {
      auto checkfn = [&](unsigned data, unsigned i) -> bool
	{
	  unsigned HOST_WIDE_INT mask
	    = ((HOST_WIDE_INT_1U << (input_bits - shiftval)) - 1) << shiftval;
	  return (((mulval << data) & mask) >> shiftval) == i;
	};
      if (!check_table (ctor, type, zero_val, input_bits, checkfn))
	return false;
    }
  else if (fn == IFN_CLZ)
    {
      auto checkfn = [&](unsigned data, unsigned i) -> bool
	{
	  unsigned HOST_WIDE_INT mask
	    = ((HOST_WIDE_INT_1U << (input_bits - shiftval)) - 1) << shiftval;
	  /* The OR-cascade produces a value with all bits from 0 to the
	     original MSB set.  Compute (1 << (data + 1)) - 1 to simulate
	     that value.  When data + 1 equals HOST_BITS_PER_WIDE_INT
	     (i.e. data is the MSB position of a 64-bit input) the shift
	     is undefined behavior, so handle that case explicitly using
	     all-ones.  Without this, any well-formed 64-bit DeBruijn CLZ
	     table is rejected because its entry for the all-ones input
	     correctly maps to the MSB (e.g. table[...] == 63).
	     PR tree-optimization/122569.  */
	  unsigned HOST_WIDE_INT all_bits_below
	    = (data + 1 == HOST_BITS_PER_WIDE_INT)
	      ? HOST_WIDE_INT_M1U
	      : ((HOST_WIDE_INT_1U << (data + 1)) - 1);
	  return (((all_bits_below * mulval) & mask) >> shiftval) == i;
	};
    if (!check_table (ctor, type, zero_val, input_bits, checkfn))
      return false;
    }

  /* The sequence below computes the result in int, for a CLZ as
     INPUT_BITS - 1 minus the count.  If the table entry for zero does not
     survive that, select it in TYPE after the conversion instead.  */
  HOST_WIDE_INT table_zero = zero_val;
  bool late_select
    = (!wi::fits_to_tree_p (zero_val, integer_type_node)
       || (fn == IFN_CLZ
	   && !wi::fits_to_tree_p (input_bits - 1 - zero_val,
				 integer_type_node)));

  HOST_WIDE_INT ctz_val = -1;
  bool zero_ok;
  if (fn == IFN_CTZ)
    {
      ctz_val = 0;
      zero_ok = CTZ_DEFINED_VALUE_AT_ZERO (SCALAR_INT_TYPE_MODE (input_type),
					   ctz_val) == 2;
    }
  else if (fn == IFN_CLZ)
    {
      ctz_val = 32;
      zero_ok = CLZ_DEFINED_VALUE_AT_ZERO (SCALAR_INT_TYPE_MODE (input_type),
					   ctz_val) == 2;
      if (!late_select)
	zero_val = input_bits - 1 - zero_val;
    }
  /* Pass the value at zero only if the target defines it; otherwise the
     COND_EXPR below supplies the result for zero.  */
  int nargs = zero_ok ? 2 : 1;

  /* If the input value can't be zero, don't special case ctz (0).  */
  range_query *q = get_range_query (cfun);
  if (q == get_global_range_query ())
    q = enable_ranger (cfun);
  int_range_max vr;
  if (q->range_of_expr (vr, res_ops[0], stmt)
      && !range_includes_zero_p (vr))
    {
      zero_ok = true;
      zero_val = 0;
      ctz_val = 0;
      nargs = 1;
      late_select = false;
    }

  gimple_seq seq = NULL;
  gimple *g;
  gcall *call = gimple_build_call_internal (fn, nargs, res_ops[0],
					    nargs == 1 ? NULL_TREE
					    : build_int_cst (integer_type_node,
							     ctz_val));
  gimple_set_location (call, gimple_location (stmt));
  gimple_set_lhs (call, make_ssa_name (integer_type_node));
  gimple_seq_add_stmt (&seq, call);

  tree prev_lhs = gimple_call_lhs (call);

  if (late_select || (zero_ok && zero_val == ctz_val))
    ;
  /* Emit ctz (x) & 31 if ctz (0) is 32 but we need to return 0.  */
  else if (zero_ok && zero_val == 0 && ctz_val == input_bits)
    {
      g = gimple_build_assign (make_ssa_name (integer_type_node),
			       BIT_AND_EXPR, prev_lhs,
			       build_int_cst (integer_type_node,
					      input_bits - 1));
      gimple_set_location (g, gimple_location (stmt));
      gimple_seq_add_stmt (&seq, g);
      prev_lhs = gimple_assign_lhs (g);
    }
  /* As fallback emit a conditional move.  */
  else
    {
      g = gimple_build_assign (make_ssa_name (boolean_type_node), EQ_EXPR,
			       res_ops[0], build_zero_cst (input_type));
      gimple_set_location (g, gimple_location (stmt));
      gimple_seq_add_stmt (&seq, g);
      tree cond = gimple_assign_lhs (g);
      g = gimple_build_assign (make_ssa_name (integer_type_node),
			       COND_EXPR, cond,
			       build_int_cst (integer_type_node, zero_val),
			       prev_lhs);
      gimple_set_location (g, gimple_location (stmt));
      gimple_seq_add_stmt (&seq, g);
      prev_lhs = gimple_assign_lhs (g);
    }

  if (fn == IFN_CLZ)
    {
      g = gimple_build_assign (make_ssa_name (integer_type_node),
			       MINUS_EXPR,
			       build_int_cst (integer_type_node,
					      input_bits - 1),
			       prev_lhs);
      gimple_set_location (g, gimple_location (stmt));
      gimple_seq_add_stmt (&seq, g);
      prev_lhs = gimple_assign_lhs (g);
    }

  if (late_select)
    {
      g = gimple_build_assign (make_ssa_name (type), NOP_EXPR, prev_lhs);
      gimple_set_location (g, gimple_location (stmt));
      gimple_seq_add_stmt (&seq, g);
      prev_lhs = gimple_assign_lhs (g);
      g = gimple_build_assign (make_ssa_name (boolean_type_node), EQ_EXPR,
			       res_ops[0], build_zero_cst (input_type));
      gimple_set_location (g, gimple_location (stmt));
      gimple_seq_add_stmt (&seq, g);
      g = gimple_build_assign (gimple_assign_lhs (stmt), COND_EXPR,
			       gimple_assign_lhs (g),
			       build_int_cst (type, table_zero), prev_lhs);
    }
  else
    g = gimple_build_assign (gimple_assign_lhs (stmt), NOP_EXPR, prev_lhs);
  gimple_seq_add_stmt (&seq, g);
  gsi_replace_with_seq (gsi, seq, true);
  return true;
}

/* Long-multiply fold framework.

   Walks the outer addition or bit_ior chain on a candidate statement,
   classifies each summand against the atom match patterns from
   match.pd, and looks the resulting multiset of (kind, extract) tuples
   up in a table.  On a hit, three cross-summand consistency checks
   decide whether the wide multiply is emitted.  */

/* Match.pd recognizers for the conditional carry-add pattern. */

extern bool gimple_cond_carry_add (tree, tree *, tree (*)(tree));

/* Match.pd functions to match long multiplication.  */

extern bool gimple_mul_hi (tree, tree *, tree (*)(tree));
extern bool gimple_mul_lo (tree, tree *, tree (*)(tree));
extern bool gimple_mul_hilo (tree, tree *, tree (*)(tree));
extern bool gimple_mul_lolo (tree, tree *, tree (*)(tree));
extern bool gimple_mul_hihi (tree, tree *, tree (*)(tree));
extern bool gimple_mul_cross_sum (tree, tree *, tree (*)(tree));
extern bool gimple_mul_low_sum (tree, tree *, tree (*)(tree));
extern bool gimple_mul_low_accum (tree, tree *, tree (*)(tree));
extern bool gimple_mul_carry_cross_sum (tree, tree *, tree (*)(tree));
extern bool gimple_mul_carry_low_sum (tree, tree *, tree (*)(tree));
extern bool gimple_mul_carry_low (tree, tree *, tree (*)(tree));
extern bool gimple_mul_ladder_sum1 (tree, tree *, tree (*)(tree));
extern bool gimple_mul_ladder_sum2 (tree, tree *, tree (*)(tree));
extern bool gimple_mul_ladder_sum3 (tree, tree *, tree (*)(tree));
extern bool gimple_mul_ladder_part_sum (tree, tree *, tree (*)(tree));

/* Append to SEQ statements assigning DEST the high-part multiply of
   OP1 and OP2, emitted as
     (N)(((2N) op1 * (2N) op2) >> N).
   pass_optimize_widening_mul's convert_mult_to_widen and
   convert_mult_to_highpart later rewrite this to a single
   WIDEN_MULT_EXPR or MULT_HIGHPART_EXPR when the target supports it,
   otherwise the 2N multiply expands directly.  Emitting the canonical
   widening shape keeps target-capability decisions in the layer that
   already owns them.  */

static void
build_mul_high_seq (tree op1, tree op2, tree dest, location_t loc,
		    gimple_seq *seq)
{
  tree op_type = TREE_TYPE (op1);
  unsigned int width = TYPE_PRECISION (op_type);
  tree wide_type = build_nonstandard_integer_type (width * 2, 1);

  tree wide_a = gimple_convert (seq, loc, wide_type, op1);
  tree wide_b = gimple_convert (seq, loc, wide_type, op2);
  tree wide_prod = gimple_build (seq, loc, MULT_EXPR, wide_type,
				 wide_a, wide_b);
  tree hi = gimple_build (seq, loc, RSHIFT_EXPR, wide_type, wide_prod,
			  build_int_cst (integer_type_node, width));

  gimple *prod = gimple_build_assign (dest, NOP_EXPR, hi);
  gimple_set_location (prod, loc);
  gimple_seq_add_stmt (seq, prod);
}

/* Append to SEQ statements combining ACC with each of EXTRAS under
   OUTER, the last one assigning to STMT's lhs.  EXTRAS are leaves of
   STMT's own chain, so any combining order is valid.  */

static void
long_mul_apply_extras (tree acc, const vec<tree> &extras, tree_code outer,
		       gassign *stmt, gimple_seq *seq)
{
  location_t loc = gimple_location (stmt);
  tree lhs = gimple_assign_lhs (stmt);
  for (unsigned i = 0; i + 1 < extras.length (); i++)
    acc = gimple_build (seq, loc, outer, TREE_TYPE (lhs), acc, extras[i]);
  gimple *last = gimple_build_assign (lhs, outer, acc, extras.last ());
  gimple_set_location (last, loc);
  gimple_seq_add_stmt (seq, last);
}

/* Replace STMT with a high-part multiply of OP1 and OP2, combining any
   EXTRAS back on top under OUTER.  */

static void
create_mul_high_seq (tree op1, tree op2, gassign *stmt,
		     const vec<tree> &extras, tree_code outer)
{
  gimple_seq seq = NULL;
  tree lhs = gimple_assign_lhs (stmt);
  tree dest = extras.is_empty () ? lhs : make_ssa_name (TREE_TYPE (lhs));
  build_mul_high_seq (op1, op2, dest, gimple_location (stmt), &seq);
  if (!extras.is_empty ())
    long_mul_apply_extras (dest, extras, outer, stmt, &seq);
  gimple_stmt_iterator gsi = gsi_for_stmt (stmt);
  gsi_replace_with_seq (&gsi, seq, true);
}

/* Replace STMT with a low-part multiply of OP1 and OP2, combining any
   EXTRAS back on top under OUTER.  */

static void
create_mul_low_seq (tree op1, tree op2, gassign *stmt,
		    const vec<tree> &extras, tree_code outer)
{
  gimple_seq seq = NULL;
  tree lhs = gimple_assign_lhs (stmt);
  tree dest = extras.is_empty () ? lhs : make_ssa_name (TREE_TYPE (lhs));
  gimple *prod = gimple_build_assign (dest, MULT_EXPR, op1, op2);
  gimple_set_location (prod, gimple_location (stmt));
  gimple_seq_add_stmt (&seq, prod);
  if (!extras.is_empty ())
    long_mul_apply_extras (dest, extras, outer, stmt, &seq);
  gimple_stmt_iterator gsi = gsi_for_stmt (stmt);
  gsi_replace_with_seq (&gsi, seq, true);
}

/* Widest match.pd atom (mul_carry_low_sum) takes 7 captures; round up
   to 8 for the scratch buffers below.  */
static constexpr unsigned LONG_MUL_MAX_CAPTURES = 8;

/* Longest variant in long_mul_table has 4 summands.  */
static constexpr unsigned LONG_MUL_MAX_SUMMANDS = 4;

/* Cap on the leaves set aside as not part of the idiom, so an
   arbitrarily long unrelated chain still bails early.  */
static constexpr unsigned LONG_MUL_MAX_EXTRAS = 4;

namespace {

enum long_mul_kind : unsigned char {
  LMK_INVALID,
  LMK_MUL_HIHI,
  LMK_MUL_LOLO,
  LMK_MUL_HILO,
  LMK_CROSS_SUM,
  LMK_LOW_ACCUM,
  LMK_LOW_SUM,
  LMK_LADDER_SUM1,
  LMK_LADDER_SUM2,
  LMK_LADDER_SUM3,
  LMK_LADDER_PART_SUM,
  LMK_CARRY_LOW,
  LMK_CARRY_CROSS_SUM,
  LMK_CARRY_LOW_SUM,
};

/* How the leaf wraps its inner kind.  Carry kinds use LMX_NONE: their
   match.pd pattern bakes the lshift in, so the leaf is already the
   complete carry expression.  */

enum long_mul_extract : unsigned char  {
  LMX_NONE,
  LMX_HI,
  LMX_LO,
  LMX_SHL_N,
};

struct long_mul_summand {
  long_mul_summand () {}
  long_mul_summand (tree);
  long_mul_summand (const long_mul_summand &) = default;
  long_mul_kind kind = LMK_INVALID;
  long_mul_extract extract = LMX_NONE;
  tree op0 = NULL_TREE, op1 = NULL_TREE;
  tree hilo[3] = { NULL_TREE, NULL_TREE, NULL_TREE };
  tree carry_a = NULL_TREE, carry_b = NULL_TREE;
  unsigned HOST_WIDE_INT shift = 0;
  operator bool () { return kind != LMK_INVALID; }
private:
  bool classify_carry (tree leaf);
  bool classify_hi_extract (tree, unsigned HOST_WIDE_INT);
  bool classify_lo_extract (tree);
  bool classify_shl_extract (tree, unsigned HOST_WIDE_INT);
  bool classify_plus_kinds (tree);
  bool classify_bare (tree);
  void set (long_mul_kind kind, const tree *res_ops);
};

}

/* Walk the OUTER addition or BIT_IOR chain rooted at STMT and collect
   the leaf operands into LEAVES.  Descends through single-use
   intermediate stmts of the same code.  Returns false once the leaf
   count exceeds LONG_MUL_MAX_SUMMANDS + LONG_MUL_MAX_EXTRAS, so an
   overlong chain bails mid-walk instead of after a full traversal.

   If SHARED_DEF_OUT is non-NULL, record there the first inner stmt that
   shares the outer code but has more than one use -- descending into it
   would change semantics, so it stays as a leaf.  Such a leaf often
   classifies as something no row matches, silently disabling the fold;
   the caller surfaces this as a dump-file hint.  */

static bool
long_mul_linearize_chain (gassign *stmt, tree_code outer, vec<tree> &leaves,
			  gimple **shared_def_out = NULL)
{
  auto_vec<tree, 8> stack;
  stack.safe_push (gimple_assign_rhs2 (stmt));
  stack.safe_push (gimple_assign_rhs1 (stmt));

  while (!stack.is_empty ())
    {
      tree t = stack.pop ();
      if (TREE_CODE (t) == SSA_NAME)
	{
	  auto *def = safe_dyn_cast<gassign *> (SSA_NAME_DEF_STMT (t));
	  if (def && gimple_assign_rhs_code (def) == outer)
	    {
	      if (has_single_use (t))
		{
		  stack.safe_push (gimple_assign_rhs2 (def));
		  stack.safe_push (gimple_assign_rhs1 (def));
		  continue;
		}
	      if (shared_def_out && !*shared_def_out)
		*shared_def_out = def;
	    }
	}
      leaves.safe_push (t);
      if (leaves.length () > LONG_MUL_MAX_SUMMANDS + LONG_MUL_MAX_EXTRAS)
	return false;
    }
  return !leaves.is_empty ();
}

/* If EXPR is defined by LSHIFT_EXPR with a uhwi-valued amount, return
   the shifted input via *INNER_OUT and the amount via *SHIFT_OUT.  */

static bool
long_mul_is_lshift_def (tree expr, tree *inner_out,
			unsigned HOST_WIDE_INT *shift_out)
{
  if (TREE_CODE (expr) != SSA_NAME)
    return false;
  auto *def = safe_dyn_cast<gassign *> (SSA_NAME_DEF_STMT (expr));
  if (!def || gimple_assign_rhs_code (def) != LSHIFT_EXPR)
    return false;
  tree amount = gimple_assign_rhs2 (def);
  if (!tree_fits_uhwi_p (amount))
    return false;
  *inner_out = gimple_assign_rhs1 (def);
  *shift_out = tree_to_uhwi (amount);
  return true;
}

/* Fill THIS's kind plus the captures from RES_OPS that the kind requires.
   The kind itself determines how many (op0, op1) and hilo captures to
   pick up from RES_OPS, and whether a baked-in shift is present.  */

void
long_mul_summand::set (long_mul_kind kind, const tree *res_ops)
{
  this->kind = kind;
  unsigned n_ops = 0;
  unsigned n_hilos = 0;
  int shift_idx = -1;
  switch (kind)
    {
    default:
      gcc_unreachable ();
    case LMK_MUL_HIHI:
    case LMK_MUL_LOLO:
    case LMK_MUL_HILO:
      n_ops = 2;
      break;
    case LMK_CROSS_SUM:
      n_hilos = 2;
      break;
    case LMK_LOW_ACCUM:
    case LMK_LOW_SUM:
    case LMK_LADDER_SUM1:
    case LMK_LADDER_SUM2:
    case LMK_LADDER_SUM3:
      n_ops = 2;
      n_hilos = 2;
      break;
    case LMK_LADDER_PART_SUM:
      n_ops = 2;
      n_hilos = 1;
      break;
    case LMK_CARRY_CROSS_SUM:
      n_hilos = 3;
      break;
    case LMK_CARRY_LOW_SUM:
      n_ops = 2;
      n_hilos = 3;
      shift_idx = 5;
      break;
    case LMK_CARRY_LOW:
      this->carry_a = res_ops[0];
      this->carry_b = res_ops[1];
      return;
    }
  if (n_ops >= 1)
    this->op0 = res_ops[0];
  if (n_ops >= 2)
    this->op1 = res_ops[1];
  gcc_checking_assert (n_hilos <= 3);
  for (unsigned i = 0; i < n_hilos; i++)
    this->hilo[i] = res_ops[n_ops + i];
  if (shift_idx >= 0)
    /* The carry atoms (mul_carry_cross_sum, mul_carry_low_sum) capture the
       shift since it is always less than TYPE_PRECISION, using tree_to_uhwi is safe.  */
    this->shift = tree_to_uhwi (res_ops[shift_idx]);
}

/* Classify LEAF as a carry-kind summand.  The lshift amount is baked
   into mul_carry_cross_sum / mul_carry_low_sum, so they're tried before
   any branch that looks for a generic (X >> N) or (X << N) wrapper.  */

bool
long_mul_summand::classify_carry (tree leaf)
{
  tree res_ops[LONG_MUL_MAX_CAPTURES];
  /* mul_carry_low_sum's inner is constrained to mul_low_sum (cross_sum
     + mul_hi(mul_lolo)); mul_carry_cross_sum's inner is just
     mul_cross_sum (any plus); mul_carry_low matches gt:c (@0, plus(@0,
     @1)) without a baked-in shift.  Most specific first, so the
     less-constrained pattern doesn't shadow the more-constrained one.  */
  if (gimple_mul_carry_low_sum (leaf, res_ops, NULL))
    {
      set (LMK_CARRY_LOW_SUM, res_ops);
      return true;
    }
  if (gimple_mul_carry_cross_sum (leaf, res_ops, NULL))
    {
      set (LMK_CARRY_CROSS_SUM, res_ops);
      return true;
    }
  if (gimple_mul_carry_low (leaf, res_ops, NULL))
    {
      set (LMK_CARRY_LOW, res_ops);
      return true;
    }
  return false;
}

/* Plus-based summand kinds shared by the (X >> SHIFT) and (X << SHIFT)
   classifiers.  Order is by specificity: mul_low_sum's first arm is any
   plus, so mul_ladder_sum1/3 (which constrain that arm to a plus
   containing a mul_lo) and mul_low_accum (which constrains both arms)
   shadow it and must come first.  */

bool
long_mul_summand::classify_plus_kinds (tree inner)
{
  tree res_ops[LONG_MUL_MAX_CAPTURES];
  if (gimple_mul_low_accum (inner, res_ops, NULL))
    {
      set (LMK_LOW_ACCUM, res_ops);
      return true;
    }
  if (gimple_mul_ladder_sum3 (inner, res_ops, NULL))
    {
      set (LMK_LADDER_SUM3, res_ops);
      return true;
    }
  if (gimple_mul_ladder_sum1 (inner, res_ops, NULL))
    {
      set (LMK_LADDER_SUM1, res_ops);
      return true;
    }
  if (gimple_mul_low_sum (inner, res_ops, NULL))
    {
      set (LMK_LOW_SUM, res_ops);
      return true;
    }
  if (gimple_mul_ladder_sum2 (inner, res_ops, NULL))
    {
      set (LMK_LADDER_SUM2, res_ops);
      return true;
    }
  return false;
}

/* Classify INNER -- already unwrapped from an outer (X >> SHIFT) -- as
   a high-half-extracted summand.  mul_hilo (mult-shape) is orthogonal
   to the plus-based kinds and is tried first; ladder_part_sum (one arm
   unconstrained) and mul_cross_sum (any plus) are the fallbacks after
   the shared plus-based ladder.  */

bool
long_mul_summand::classify_hi_extract (tree inner, unsigned HOST_WIDE_INT shift)
{
  tree res_ops[LONG_MUL_MAX_CAPTURES];
  this->extract = LMX_HI;
  this->shift = shift;
  if (gimple_mul_hilo (inner, res_ops, NULL))
    {
      set (LMK_MUL_HILO, res_ops);
      return true;
    }
  if (classify_plus_kinds (inner))
    return true;
  if (gimple_mul_ladder_part_sum (inner, res_ops, NULL))
    {
      set (LMK_LADDER_PART_SUM, res_ops);
      return true;
    }
  if (gimple_mul_cross_sum (inner, res_ops, NULL))
    {
      set (LMK_CROSS_SUM, res_ops);
      return true;
    }
  return false;
}

/* Classify INNER -- already unwrapped from an outer (X & MASK) -- as
   a low-half-masked summand.  */

bool
long_mul_summand::classify_lo_extract (tree inner)
{
  tree res_ops[LONG_MUL_MAX_CAPTURES];
  this->extract = LMX_LO;
  if (gimple_mul_lolo (inner, res_ops, NULL))
    {
      set (LMK_MUL_LOLO, res_ops);
      return true;
    }
  return false;
}

/* Classify INNER -- already unwrapped from an outer (X << SHIFT) -- as
   a left-shifted summand.  No mul_hilo / ladder_part_sum here -- those
   shapes appear only under (X >> SHIFT).  */

bool
long_mul_summand::classify_shl_extract (tree inner,
					unsigned HOST_WIDE_INT shift)
{
  tree res_ops[LONG_MUL_MAX_CAPTURES];
  this->extract = LMX_SHL_N;
  this->shift = shift;
  if (classify_plus_kinds (inner))
    return true;
  if (gimple_mul_cross_sum (inner, res_ops, NULL))
    {
      set (LMK_CROSS_SUM, res_ops);
      return true;
    }
  return false;
}

/* Classify LEAF as one of the bare-kind summands (no extraction
   wrapper): mul_hihi or mul_lolo standing on their own.  */

bool
long_mul_summand::classify_bare (tree leaf)
{
  tree res_ops[LONG_MUL_MAX_CAPTURES];
  if (gimple_mul_hihi (leaf, res_ops, NULL))
    {
      set (LMK_MUL_HIHI, res_ops);
      return true;
    }
  if (gimple_mul_lolo (leaf, res_ops, NULL))
    {
      set (LMK_MUL_LOLO, res_ops);
      return true;
    }
  return false;
}

/* Classify LEAF as one of the long-multiply summand shapes.  On success,
   fill *INFO with the kind, extract, captured operands and shift.
   Dispatches to per-extract helpers; the order matters because the
   carry kinds bake an lshift into the pattern and would otherwise be
   misread by the (X << N) branch.  */

long_mul_summand::long_mul_summand (tree leaf)
 : long_mul_summand()
{
  tree res_ops[LONG_MUL_MAX_CAPTURES];

  if (classify_carry (leaf))
    return;

  if (gimple_mul_hi (leaf, res_ops, NULL))
    {
      classify_hi_extract (res_ops[0], tree_to_uhwi (res_ops[1]));
      return;
    }

  if (gimple_mul_lo (leaf, res_ops, NULL))
    {
      classify_lo_extract (res_ops[0]);
      return;
    }

  tree inner;
  unsigned HOST_WIDE_INT shift;
  if (long_mul_is_lshift_def (leaf, &inner, &shift))
    {
      classify_shl_extract (inner, shift);
      return;
    }

  classify_bare (leaf);
}

/* qsort comparator: sort summands by (kind, extract) to put a multiset
   into canonical order for table lookup.  Unstable sort within a tie is
   harmless: no row in long_mul_table pairs distinct subterms under the
   same (kind, extract), and long_mul_check_consistency cross-validates
   that matching summands share one canonical (op0, op1).  */

static int
long_mul_summand_compare (const void *a, const void *b)
{
  const long_mul_summand *sa = (const long_mul_summand *) a;
  const long_mul_summand *sb = (const long_mul_summand *) b;
  gcc_checking_assert (sa->kind != LMK_INVALID);
  gcc_checking_assert (sb->kind != LMK_INVALID);
  if (sa->kind != sb->kind)
    return (int) sa->kind - (int) sb->kind;
  return (int) sa->extract - (int) sb->extract;
}

/* One row of the long-multiply variant table.  COUNT is how many entries
   of SIG carry the row's signature (2 to LONG_MUL_MAX_SUMMANDS); a row
   with fewer summands leaves the remaining SIG entries zero-initialized.
   Those zeros are not a terminator -- {LMK_MUL_HIHI, LMX_NONE} is itself a
   valid signature -- so long_mul_signature_matches is bounded by COUNT,
   never by a sentinel entry.  */

struct long_mul_row {
  enum long_mul_row_part { HIGH_PART, LOW_PART } part;
  tree_code outer;
  unsigned char count;
  struct {
    long_mul_kind kind;
    long_mul_extract extract;
  } sig[LONG_MUL_MAX_SUMMANDS];
  bool (*extra_check) (const vec<long_mul_summand> &, gimple *);
};

/* True if (A, B) is the same pair as (OP0, OP1) in either order.  */

static inline bool
long_mul_same_ops (tree a, tree b, tree op0, tree op1)
{
  return (a == op0 && b == op1) || (a == op1 && b == op0);
}

/* True if H is a cross-half product of (OP0, OP1) -- gimple_mul_hilo
   recognizes it and its captured operands match the pair.  */

static bool
long_mul_is_cross_half (tree h, tree op0, tree op1)
{
  tree scratch[LONG_MUL_MAX_CAPTURES];
  return gimple_mul_hilo (h, scratch, NULL)
	 && long_mul_same_ops (scratch[0], scratch[1], op0, op1);
}

/* Orientation of the mul_hilo capture H relative to (OP0, OP1):
   returns 0 for high(OP0)*low(OP1), 1 for high(OP1)*low(OP0), or -1
   if H does not decompose that way.  A cross-sum of two mul_hilos must
   see one of each orientation -- otherwise a doubled factor would fold
   to the wrong value.  (In a self-multiply the two orientations
   coincide; see the OP0 == OP1 bypass in long_mul_check_consistency.)  */

static int
long_mul_hilo_orientation (tree h, tree op0, tree op1)
{
  tree scratch[LONG_MUL_MAX_CAPTURES];
  if (!gimple_mul_hilo (h, scratch, NULL))
    return -1;
  if (scratch[0] == op0 && scratch[1] == op1)
    return 0;
  if (scratch[0] == op1 && scratch[1] == op0)
    return 1;
  return -1;
}

/* Find the first summand that carries operand captures, and return its
   (op0, op1) pair in *OP0_OUT / *OP1_OUT.  Returns false if no summand
   provides them.  */

static bool
long_mul_canonical_ops (const vec<long_mul_summand> &summands,
			tree *op0_out, tree *op1_out)
{
  for (const long_mul_summand &s : summands)
    if (s.op0)
      {
	*op0_out = s.op0;
	*op1_out = s.op1;
	return true;
      }
  return false;
}

/* Return the first summand in SUMMANDS whose kind matches KIND, or NULL.  */

static const long_mul_summand *
long_mul_find_summand (const vec<long_mul_summand> &summands,
		       long_mul_kind kind)
{
  gcc_checking_assert (kind != LMK_INVALID);
  for (const long_mul_summand &s : summands)
    if (s.kind == kind)
      return &s;
  return NULL;
}

/* Run the cross-summand validation invariants and return the canonical
   (op0, op1).  Returns false unless all summands that carry operands use
   the same (op0, op1) pair (in either order), every LMX_HI/LMX_SHL_N shift
   equals halfwidth, every captured hilo is a true cross-half product of
   (op0, op1), and every cross-half pair (both those inside a single
   mul_cross_sum-bearing summand and those spread across separate
   LMK_MUL_HILO summands) contains one of each orientation.  */

static bool
long_mul_check_consistency (const vec<long_mul_summand> &summands,
		   tree *op0_out, tree *op1_out)
{
  tree op0, op1;
  if (!long_mul_canonical_ops (summands, &op0, &op1))
    return false;

  tree op_type = TREE_TYPE (op0);
  if (!INTEGRAL_TYPE_P (op_type)
      || TYPE_PRECISION (op_type) % 2 != 0)
    return false;
  unsigned int halfwidth = TYPE_PRECISION (op_type) / 2;

  /* Self-multiply (x*x) collapses the two cross-halves onto one value,
     so the complementarity constraint is a trivial no-op there.  */
  bool need_orient = op0 != op1;
  int mul_hilo_orient[2] = { 0, 0 };

  for (const long_mul_summand &s : summands)
    {
      if (s.op0 && !long_mul_same_ops (s.op0, s.op1, op0, op1))
	return false;
      if ((s.extract == LMX_HI || s.extract == LMX_SHL_N)
	  && s.shift != halfwidth)
	return false;
      for (tree h : s.hilo)
	if (h && !long_mul_is_cross_half (h, op0, op1))
	  return false;

      if (!need_orient)
	continue;

      /* The two cross-sum operands are the last two non-null hilos:
	 (hilo[1], hilo[2]) for the CARRY_*_SUM kinds, (hilo[0], hilo[1]) for
	 the CROSS_SUM / SUM / ACCUM / LADDER_SUM kinds, none for the
	 rest.  */
      tree a = NULL_TREE;
      tree b = NULL_TREE;
      if (s.hilo[2])
	{
	  a = s.hilo[1];
	  b = s.hilo[2];
	}
      else if (s.hilo[1])
	{
	  a = s.hilo[0];
	  b = s.hilo[1];
	}
      if (a && b
	  && (long_mul_hilo_orientation (a, op0, op1)
	      == long_mul_hilo_orientation (b, op0, op1)))
	return false;

      /* Two LMK_MUL_HILO summands (the two-hilos ladder form) stand for
	 the two cross-halves separately; count orientations and require
	 the pair to be complementary.  s.op0/op1 is already validated to
	 match (op0, op1) in some order above.  */
      if (s.kind == LMK_MUL_HILO && s.op0)
	mul_hilo_orient[s.op0 == op1]++;
    }

  if (mul_hilo_orient[0] + mul_hilo_orient[1] >= 2
      && (mul_hilo_orient[0] == 0 || mul_hilo_orient[1] == 0))
    return false;

  *op0_out = op0;
  *op1_out = op1;
  return true;
}

/* Compare the (already-sorted) SUMMANDS multiset against ROW.sig.  */

static bool
long_mul_signature_matches (const vec<long_mul_summand> &summands,
		   const long_mul_row &row)
{
  if (row.count != summands.length ())
    return false;
  for (unsigned i = 0; i < row.count; i++)
    if (summands[i].kind != row.sig[i].kind
	|| summands[i].extract != row.sig[i].extract)
      return false;
  return true;
}

/* Extra check for the two-carries high-part row: the LMK_CARRY_LOW summand's
   two operands (carry_a, carry_b) must be a (cross_shifted, mul_lolo) pair
   consistent with the multiset's canonical (op0, op1).  */

static bool
long_mul_check_two_carries (const vec<long_mul_summand> &summands,
			    gimple *)
{
  tree op0, op1;
  if (!long_mul_canonical_ops (summands, &op0, &op1))
    return false;
  unsigned int halfwidth = TYPE_PRECISION (TREE_TYPE (op0)) / 2;

  const long_mul_summand *cl = long_mul_find_summand (summands, LMK_CARRY_LOW);
  if (!cl)
    return false;

  /* The two carry_low operands must be (cross_shifted, mul_lolo) in either
     order.  cross_shifted = LSHIFT_EXPR (mul_cross_sum, halfwidth).  */
  tree cs = cl->carry_a, lolo = cl->carry_b;
  tree inner;
  unsigned HOST_WIDE_INT shift;
  if (!long_mul_is_lshift_def (cs, &inner, &shift))
    {
      std::swap (cs, lolo);
      if (!long_mul_is_lshift_def (cs, &inner, &shift))
	return false;
    }
  if (shift != halfwidth)
    return false;

  tree scratch[LONG_MUL_MAX_CAPTURES];
  if (!gimple_mul_cross_sum (inner, scratch, NULL))
    return false;
  int orient0 = long_mul_hilo_orientation (scratch[0], op0, op1);
  int orient1 = long_mul_hilo_orientation (scratch[1], op0, op1);
  if (orient0 < 0 || orient1 < 0 || (op0 != op1 && orient0 == orient1))
    return false;
  if (!gimple_mul_lolo (lolo, scratch, NULL)
      || !long_mul_same_ops (scratch[0], scratch[1], op0, op1))
    return false;

  return true;
}

/* Extra check for xh*yh + (hilo >> N) + (ladder_sum1 >> N).  hilo must be
   the product that ladder_sum1 masks, since the high half of the unmasked
   one is already in the sum.  */

static bool
long_mul_check_ladder_sum1 (const vec<long_mul_summand> &summands,
			    gimple *)
{
  const long_mul_summand *hilo
    = long_mul_find_summand (summands, LMK_MUL_HILO);
  const long_mul_summand *sum
    = long_mul_find_summand (summands, LMK_LADDER_SUM1);
  return long_mul_hilo_orientation (sum->hilo[0], hilo->op0, hilo->op1) == 0;
}

/* Likewise for xh*yh + (ladder_sum2 >> N) + (ladder_part_sum >> N):
   ladder_part_sum must hold the product that ladder_sum2 masks.  */

static bool
long_mul_check_ladder_sum2 (const vec<long_mul_summand> &summands,
			    gimple *)
{
  const long_mul_summand *part
    = long_mul_find_summand (summands, LMK_LADDER_PART_SUM);
  const long_mul_summand *sum
    = long_mul_find_summand (summands, LMK_LADDER_SUM2);
  tree masked[LONG_MUL_MAX_CAPTURES];
  return (gimple_mul_hilo (sum->hilo[0], masked, NULL)
	  && (long_mul_hilo_orientation (part->hilo[0], masked[0], masked[1])
	      == 0));
}

/* The lolo + cross_shifted shape is also the low half of a two-carry
   long-multiply, where an unsigned overflow compare against one of
   the PLUS operands is the low-carry term consumed by the matching
   high-part fold.  Folding to mul_lo here destroys cross_shifted,
   which both the compare and the high-part match still need; defer
   so the high-part fold runs first.  After it does, the compare is
   dead and the surviving lolo + cross_shifted is picked up by this
   row in the next forwprop instance.  Returns false to defer.  */

static bool
long_mul_check_low_plus_defer (const vec<long_mul_summand> &, gimple *stmt)
{
  /* The PHI entry passes its gphi as the candidate but commits only to
     HIGH_PART rows, so a LOW_PART row never folds from there.  Guard the
     gimple_assign accessors regardless, so this stays correct if a future
     PLUS-shaped row reachable from the PHI path uses it.  */
  gassign *assign = dyn_cast<gassign *> (stmt);
  if (!assign)
    return false;

  tree lhs = gimple_assign_lhs (assign);
  tree rhs1 = gimple_assign_rhs1 (assign);
  tree rhs2 = gimple_assign_rhs2 (assign);

  imm_use_iterator iter;
  gimple *use_stmt;
  FOR_EACH_IMM_USE_STMT (use_stmt, iter, lhs)
    {
      tree cmp_op1 = NULL_TREE, cmp_op2 = NULL_TREE;
      enum tree_code use_code = ERROR_MARK;
      if (auto assign = dyn_cast<gassign *> (use_stmt))
	{
	  use_code = gimple_assign_rhs_code (assign);
	  cmp_op1 = gimple_assign_rhs1 (assign);
	  cmp_op2 = gimple_assign_rhs2 (assign);
	}
      else if (gcond *cond = dyn_cast<gcond *> (use_stmt))
	{
	  use_code = gimple_cond_code (cond);
	  cmp_op1 = gimple_cond_lhs (cond);
	  cmp_op2 = gimple_cond_rhs (cond);
	}
      if (use_code == GT_EXPR || use_code == LT_EXPR
	  || use_code == GE_EXPR || use_code == LE_EXPR)
	{
	  tree other = (cmp_op1 == lhs) ? cmp_op2
		     : (cmp_op2 == lhs) ? cmp_op1 : NULL_TREE;
	  if (other && (other == rhs1 || other == rhs2))
	    return false;
	}
    }
  return true;
}

/* Long-multiply variant table.  Each row enumerates the multiset of
   (kind, extract) summands that compose one long-multiply form.  Rows
   are sorted by long_mul_summand_compare, matching the input summands'
   sort order, so a plain element-wise compare suffices.  Rows describe
   unsigned schoolbook expansions on an even-width 2N-bit type split at
   half-width N; EXTRA_CHECK carries invariants the (kind, extract)
   signature cannot express.

   The formula on each row uses xh, xl, yh, yl for the half-width pieces
   of x and y, cross_sum for xh*yl + xl*yh, and hilo for either cross-half
   product (consumers validate the operand shape).  */

static const long_mul_row long_mul_table[] = {
  /* HIGH-PART folds.  */
  /* xh*yh + (low_sum >> N) + ((hilo > low_sum) << N),
     low_sum = cross_sum + (xl*yl >> N).  */
  { long_mul_row::HIGH_PART, PLUS_EXPR, 3,
    { { LMK_MUL_HIHI, LMX_NONE },
      { LMK_LOW_SUM, LMX_HI },
      { LMK_CARRY_LOW_SUM, LMX_NONE } },
    NULL },
  /* xh*yh + (low_accum >> N) + (cross_sum >> N) + ((hilo > cross_sum) << N),
     low_accum = (xl*yl >> N) + (cross_sum & mask).  */
  { long_mul_row::HIGH_PART, PLUS_EXPR, 4,
    { { LMK_MUL_HIHI, LMX_NONE },
      { LMK_CROSS_SUM, LMX_HI },
      { LMK_LOW_ACCUM, LMX_HI },
      { LMK_CARRY_CROSS_SUM, LMX_NONE } },
    NULL },
  /* xh*yh + (cross_sum >> N) + carry_low + ((hilo > cross_sum) << N),
     carry_low = (xl*yl + (cross_sum << N)) < (cross_sum << N).  */
  { long_mul_row::HIGH_PART, PLUS_EXPR, 4,
    { { LMK_MUL_HIHI, LMX_NONE },
      { LMK_CROSS_SUM, LMX_HI },
      { LMK_CARRY_LOW, LMX_NONE },
      { LMK_CARRY_CROSS_SUM, LMX_NONE } },
    long_mul_check_two_carries },
  /* xh*yh + (hilo >> N) + (ladder_sum1 >> N),
     ladder_sum1 = (hilo & mask) + hilo' + (xl*yl >> N),
     hilo, hilo' the two cross-half products.  */
  { long_mul_row::HIGH_PART, PLUS_EXPR, 3,
    { { LMK_MUL_HIHI, LMX_NONE },
      { LMK_MUL_HILO, LMX_HI },
      { LMK_LADDER_SUM1, LMX_HI } },
    long_mul_check_ladder_sum1 },
  /* xh*yh + (ladder_sum2 >> N) + (ladder_part_sum >> N),
     ladder_part_sum = (xl*yl >> N) + hilo,
     ladder_sum2 = (ladder_part_sum & mask) + hilo'.  */
  { long_mul_row::HIGH_PART, PLUS_EXPR, 3,
    { { LMK_MUL_HIHI, LMX_NONE },
      { LMK_LADDER_SUM2, LMX_HI },
      { LMK_LADDER_PART_SUM, LMX_HI } },
    long_mul_check_ladder_sum2 },
  /* xh*yh + (hilo >> N) + (hilo' >> N) + (ladder_sum3 >> N),
     ladder_sum3 = (hilo & mask) + (hilo' & mask) + (xl*yl >> N).  */
  { long_mul_row::HIGH_PART, PLUS_EXPR, 4,
    { { LMK_MUL_HIHI, LMX_NONE },
      { LMK_MUL_HILO, LMX_HI },
      { LMK_MUL_HILO, LMX_HI },
      { LMK_LADDER_SUM3, LMX_HI } },
    NULL },
  /* LOW-PART folds.  Recover the lower 2N bits from xl*yl plus a
     shifted cross-half term.  */
  /* xl*yl + (cross_sum << N).  */
  { long_mul_row::LOW_PART, PLUS_EXPR, 2,
    { { LMK_MUL_LOLO, LMX_NONE },
      { LMK_CROSS_SUM, LMX_SHL_N } },
    long_mul_check_low_plus_defer },
  /* (xl*yl & mask) | (low_accum << N),
     low_accum = (xl*yl >> N) + (cross_sum & mask).  */
  { long_mul_row::LOW_PART, BIT_IOR_EXPR, 2,
    { { LMK_MUL_LOLO, LMX_LO },
      { LMK_LOW_ACCUM, LMX_SHL_N } },
    NULL },
  /* (xl*yl & mask) | (low_sum << N),
     low_sum = cross_sum + (xl*yl >> N).  */
  { long_mul_row::LOW_PART, BIT_IOR_EXPR, 2,
    { { LMK_MUL_LOLO, LMX_LO },
      { LMK_LOW_SUM, LMX_SHL_N } },
    NULL },
  /* (xl*yl & mask) | (ladder_sum1 << N),
     ladder_sum1 as in the high ladder row above.  */
  { long_mul_row::LOW_PART, BIT_IOR_EXPR, 2,
    { { LMK_MUL_LOLO, LMX_LO },
      { LMK_LADDER_SUM1, LMX_SHL_N } },
    NULL },
  /* (xl*yl & mask) | (ladder_sum2 << N),
     ladder_sum2 as in the high ladder row above.  */
  { long_mul_row::LOW_PART, BIT_IOR_EXPR, 2,
    { { LMK_MUL_LOLO, LMX_LO },
      { LMK_LADDER_SUM2, LMX_SHL_N } },
    NULL },
  /* (xl*yl & mask) | (ladder_sum3 << N),
     ladder_sum3 as in the high ladder-long row above.  */
  { long_mul_row::LOW_PART, BIT_IOR_EXPR, 2,
    { { LMK_MUL_LOLO, LMX_LO },
      { LMK_LADDER_SUM3, LMX_SHL_N } },
    NULL },
};

/* If a multi-used inner addition (sharing the chain's outer code) blocked
   linearization of a long-mul candidate, emit a dump-file hint pointing
   at it.  */

static void
long_mul_hint_shared_intermediate (gimple *shared_def)
{
  if (!shared_def || !dump_file || !(dump_flags & TDF_DETAILS))
    return;
  fprintf (dump_file, "long-mul fold rejected: shared intermediate at ");
  print_gimple_stmt (dump_file, shared_def, 0, TDF_SLIM);
}

/* Search long_mul_table for a row whose multiset matches SUMMANDS for
   outer kind OUTER on a result of type LHS_TYPE.  CANDIDATE_STMT is
   passed to per-row extra_check predicates.  On a hit, returns the
   matching row and writes the half-width operands via OUT_OP0/OUT_OP1.
   No IR mutation.  */

static const long_mul_row *
long_mul_classify_match (const vec<long_mul_summand> &summands,
			 tree lhs_type, tree_code outer,
			 gimple *candidate_stmt,
			 tree *out_op0, tree *out_op1)
{
  /* HIGH_PART rows emit a 2N-bit multiply that pass_optimize_widening_mul
     consumes -- either via WIDEN_MULT_EXPR / MULT_HIGHPART conversion when
     the target has a native 2N multiply, or via lower_long_mul_high_chain
     when it does not.  LOW_PART rows emit a plain MULT_EXPR.  Emission
     needs a 2N mode to exist in the mode table AND the widening_mul pass
     to be active: without the pass, the emit could reach RTL expand as an
     unexpandable 2N multiply (e.g. OImode).  BITINT_TYPE is
     refused -- the long_mul_high_chain atom excludes it.  */
  scalar_int_mode mode, wide_mode;
  bool can_emit_high
    = optimize_widening_mul_active_p ()
      && TREE_CODE (lhs_type) != BITINT_TYPE
      && is_a <scalar_int_mode> (TYPE_MODE (lhs_type), &mode)
      && GET_MODE_2XWIDER_MODE (mode).exists (&wide_mode);

  for (const long_mul_row &row : long_mul_table)
    {
      if (row.outer != outer
	  || (row.part == long_mul_row::HIGH_PART && !can_emit_high)
	  || !long_mul_signature_matches (summands, row))
	continue;

      tree op0, op1;
      if (!long_mul_check_consistency (summands, &op0, &op1))
	continue;

      /* Do not emit the wide chain when an operand is subject to
	 abnormal coalescing: the widening_mul-side consumers refuse
	 such operands (see convert_mult_to_widen), which would leave
	 the chain without a consumer.  */
      if (row.part == long_mul_row::HIGH_PART
	  && ((TREE_CODE (op0) == SSA_NAME
	       && SSA_NAME_OCCURS_IN_ABNORMAL_PHI (op0))
	      || (TREE_CODE (op1) == SSA_NAME
		  && SSA_NAME_OCCURS_IN_ABNORMAL_PHI (op1))))
	continue;

      if (row.extra_check && !row.extra_check (summands, candidate_stmt))
	continue;

      *out_op0 = op0;
      *out_op1 = op1;
      return &row;
    }
  return NULL;
}

/* Walk STMT's outer chain (kind OUTER), classify each leaf as a
   long-multiply summand, optionally add the already-classified EXTRA,
   and look the multiset up in long_mul_table for a result of type
   LHS_TYPE.  CANDIDATE is passed to per-row extra_check predicates.

   If EXTRAS_OUT is non-NULL, leaves matching no summand are set aside
   there instead of failing the match, and the caller must re-apply
   them on top of the folded multiply.  A leaf that does match is
   always consumed: if that makes the signature miss every row the
   match fails, rather than retrying with the leaf demoted to an extra
   (subset search would be exponential).

   Returns the matched row and the half-width operands via
   OUT_OP0/OUT_OP1, or NULL on a miss.  No IR mutation.  */

static const long_mul_row *
long_mul_classify_chain (gassign *stmt, tree_code outer, tree lhs_type,
			 gimple *candidate, const long_mul_summand *extra,
			 vec<tree> *extras_out,
			 tree *out_op0, tree *out_op1)
{
  auto_vec<tree, LONG_MUL_MAX_SUMMANDS + LONG_MUL_MAX_EXTRAS> leaves;
  gimple *shared_def = NULL;
  if (!long_mul_linearize_chain (stmt, outer, leaves, &shared_def))
    return NULL;

  auto_vec<long_mul_summand,
	   LONG_MUL_MAX_SUMMANDS + LONG_MUL_MAX_EXTRAS + 1> summands;
  for (tree leaf : leaves)
    {
      if (long_mul_summand s{leaf})
	{
	  gcc_checking_assert (s.kind != LMK_INVALID);
	  summands.quick_push (s);
	}
      else if (extras_out && extras_out->length () < LONG_MUL_MAX_EXTRAS)
	extras_out->safe_push (leaf);
      else
	{
	  long_mul_hint_shared_intermediate (shared_def);
	  return NULL;
	}
    }
  if (extra)
    {
      gcc_checking_assert (extra->kind != LMK_INVALID);
      summands.quick_push (*extra);
    }
  if (summands.length () < 2
      || summands.length () > LONG_MUL_MAX_SUMMANDS)
    return NULL;
  summands.qsort (long_mul_summand_compare);

  const long_mul_row *row
    = long_mul_classify_match (summands, lhs_type, outer, candidate,
			       out_op0, out_op1);
  if (!row)
    long_mul_hint_shared_intermediate (shared_def);
  return row;
}

/* Top-level entry for long-multiply folding.  Walks STMT's outer
   addition or BIT_IOR chain, classifies the summands, and dispatches
   to create_mul_high_seq / create_mul_low_seq if the multiset matches
   a known long-multiply form.  Returns true on success.  */

static bool
match_long_mul (gassign *stmt)
{
  tree_code outer = gimple_assign_rhs_code (stmt);
  if (outer != PLUS_EXPR && outer != BIT_IOR_EXPR)
    return false;

  /* Skip non-candidate adds (signed, pointer, odd-width) before walking the
     chain.  No legitimate long-mul leaf has a type the atoms would reject.
     This just avoids the linearize/classify work on every other PLUS/IOR.  */
  tree lhs_type = TREE_TYPE (gimple_assign_lhs (stmt));
  if (!INTEGRAL_TYPE_P (lhs_type)
      || !TYPE_UNSIGNED (lhs_type)
      || TYPE_PRECISION (lhs_type) % 2 != 0)
    return false;

  /* Only start at the end of a chain: a consumer with the same code
     linearizes through this statement anyway, so starting here is
     redundant.  A consumer in another block does not count -- folding
     at the later use could sink a loop-invariant multiply into a
     loop.  */
  use_operand_p use_p;
  gimple *use_stmt;
  if (single_imm_use (gimple_assign_lhs (stmt), &use_p, &use_stmt)
      && is_gimple_assign (use_stmt)
      && gimple_assign_rhs_code (use_stmt) == outer
      && gimple_bb (use_stmt) == gimple_bb (stmt))
    return false;

  auto_vec<tree, LONG_MUL_MAX_EXTRAS> extras;
  tree op0, op1;
  const long_mul_row *row
    = long_mul_classify_chain (stmt, outer, lhs_type, stmt, NULL, &extras,
			       &op0, &op1);
  if (!row)
    return false;

  if (row->part == long_mul_row::HIGH_PART)
    {
      create_mul_high_seq (op0, op1, stmt, extras, outer);
      if (dump_file && (dump_flags & TDF_DETAILS))
	fprintf (dump_file, "Long multiplication high part folded.\n");
      return true;
    }
  create_mul_low_seq (op0, op1, stmt, extras, outer);
  if (dump_file && (dump_flags & TDF_DETAILS))
    fprintf (dump_file, "Long multiplication low part folded.\n");
  return true;
}

/* PHI-driven entry for long-multiply folding.  When PHI's value
   flattens to base + (carry << N), probe sum to classify the carry
   kind, linearize base for the remaining high-part summands, and run
   the long-multiply table.  On a hit, emit a 2N-bit multiply at the
   top of the join block with PHI_RES as its LHS and remove the PHI.
   Otherwise leave the IR untouched.  Only HIGH_PART rows are
   reachable.  LOW_PART rows are BIT_IOR-shaped and never produce a
   carry PHI.  */

static bool
match_long_mul_phi (gphi *phi)
{
  tree phi_res = gimple_phi_result (phi);
  tree lhs_type = TREE_TYPE (phi_res);
  if (!INTEGRAL_TYPE_P (lhs_type) || !TYPE_UNSIGNED (lhs_type)
      || TYPE_PRECISION (lhs_type) % 2 != 0)
    return false;

  tree cca_ops[4];
  if (!gimple_cond_carry_add (phi_res, cca_ops, NULL))
    return false;
  tree cmp_lhs = cca_ops[0];
  tree sum = cca_ops[1];
  tree base = cca_ops[2];

  /* Classify sum and populate the carry summand directly.  Most
     specific first, mirroring long_mul_classify_carry's order.  */
  long_mul_summand carry{};
  tree sum_ops[LONG_MUL_MAX_CAPTURES];
  unsigned HOST_WIDE_INT shift_amt
    = wi::exact_log2 (wi::to_wide (cca_ops[3]));
  unsigned HOST_WIDE_INT halfwidth = TYPE_PRECISION (lhs_type) / 2;
  carry.shift = shift_amt;

  if (shift_amt == halfwidth
      && gimple_mul_low_sum (sum, sum_ops, NULL))
    {
      /* mul_carry_low_sum's flat form ties the outer lshift amount to
	 the inner mul_hi's INTEGER_CST@0 via match.pd capture re-use;
	 the PHI form has no such tie, so gate on shift_amt explicitly.  */
      carry.kind = LMK_CARRY_LOW_SUM;
      carry.op0 = sum_ops[0];
      carry.op1 = sum_ops[1];
      carry.hilo[0] = cmp_lhs;
      carry.hilo[1] = sum_ops[2];
      carry.hilo[2] = sum_ops[3];
    }
  else if (shift_amt == halfwidth
	   && gimple_mul_cross_sum (sum, sum_ops, NULL))
    {
      /* mul_cross_sum is just (plus:c @0 @1) with no half-width
	 constraint.  Gate here to mirror mul_carry_cross_sum;
	 a mismatch falls through to the LMK_CARRY_LOW branch.  */
      carry.kind = LMK_CARRY_CROSS_SUM;
      carry.hilo[0] = cmp_lhs;
      carry.hilo[1] = sum_ops[0];
      carry.hilo[2] = sum_ops[1];
    }
  else if (shift_amt == 0 && TREE_CODE (sum) == SSA_NAME)
    {
      auto *def = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (sum));
      if (!def || gimple_assign_rhs_code (def) != PLUS_EXPR)
	return false;
      tree p1 = gimple_assign_rhs1 (def);
      tree p2 = gimple_assign_rhs2 (def);
      if (p1 != cmp_lhs && p2 != cmp_lhs)
	return false;
      carry.kind = LMK_CARRY_LOW;
      carry.carry_a = cmp_lhs;
      carry.carry_b = p1 == cmp_lhs ? p2 : p1;
    }
  else
    return false;

  /* Linearize base, the rest of the high-part chain.  */
  if (TREE_CODE (base) != SSA_NAME)
    return false;
  auto *base_def = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (base));
  if (!base_def || gimple_assign_rhs_code (base_def) != PLUS_EXPR)
    return false;

  tree op0, op1;
  const long_mul_row *row
    = long_mul_classify_chain (base_def, PLUS_EXPR, lhs_type, phi, &carry,
			       NULL, &op0, &op1);
  if (!row || row->part != long_mul_row::HIGH_PART)
    return false;

  gimple_seq seq = NULL;
  build_mul_high_seq (op0, op1, phi_res, gimple_location (phi), &seq);
  gimple_stmt_iterator gsi = gsi_after_labels (gimple_bb (phi));
  gsi_insert_seq_before (&gsi, seq, GSI_SAME_STMT);
  gimple_stmt_iterator psi = gsi_for_stmt (phi);
  remove_phi_node (&psi, false);
  if (dump_file && (dump_flags & TDF_DETAILS))
    fprintf (dump_file,
	     "Long multiplication high part folded (carry PHI).\n");
  return true;
}

/* Verify if we have the following structure:

   iftmp1 = PHI <pow2a, pow2b, pow2c, ...>
   _ssa1 = _ssa2 MOD|DIV iftmp1;
   _ssa3 = _ssa1 EQ|NE 0;

   And, if the right conditions are met, change the PHI args
   and "_ssa1" stmt to a cheaper alternative.

   - for MOD, if either "_ssa2" is known to be positive or
   "_ssa1" is used just in zero comparisons:

   iftmp1 = PHI <(pow2a - 1), (pow2b - 1), (pow2c - 1), ...>
   _ssa1 = _ssa2 & iftmp1;

   - for DIV, if "_ssa2" is known to be positive:

   iftmp1 = PHI <log2 (pow2a), log2 (pow2b), log2 (pow2c), ...>
   _ssa1 = _ssa2 >> iftmp1;  */
static bool
simplify_phi_result_movdiv (gimple *stmt, tree_code code)
{
  tree rhs1 = gimple_assign_rhs1 (stmt);
  tree_code new_code;
  bool needs_reset = false;

  /* Skip complex types (PR127163) */
  if (!INTEGRAL_TYPE_P (TREE_TYPE (rhs1)))
    return false;

  switch (code)
    {
      case TRUNC_MOD_EXPR:
      case FLOOR_MOD_EXPR:
	if (!tree_expr_nonnegative_p (rhs1))
	  {
	    /* For a negative X, the truncating X % 2^k and X & (2^k - 1)
	       differ (e.g. -3 % 4 is -3 but -3 & 3 is 1), though both are
	       zero for the same X.  That is enough when the result is only
	       compared with zero, but the range recorded for the MOD result
	       no longer holds for the AND, so reset it.  */
	    needs_reset = true;
	    if (!use_in_zero_equality (gimple_assign_lhs (stmt), true))
	      return false;
	  }

	new_code = BIT_AND_EXPR;
	break;

      case TRUNC_DIV_EXPR:
      case FLOOR_DIV_EXPR:
      case EXACT_DIV_EXPR:
	if (!tree_expr_nonnegative_p (rhs1))
	  return false;

	new_code = RSHIFT_EXPR;
	break;

     default:
	return false;
    }

  gphi *phi = as_a<gphi *> (SSA_NAME_DEF_STMT (gimple_assign_rhs2 (stmt)));

  for (unsigned int i = 0; i < gimple_phi_num_args (phi); i++)
    if (!integer_pow2p (gimple_phi_arg_def (phi, i))
	|| tree_int_cst_sgn (gimple_phi_arg_def (phi, i)) < 0)
      return false;

  tree type = TREE_TYPE (gimple_phi_result (phi));
  tree new_phires = make_ssa_name (type);
  gphi *new_phi = create_phi_node (new_phires, phi->bb);

  for (unsigned int i = 0; i < gimple_phi_num_args (phi); i++)
    {
      tree phi_arg = gimple_phi_arg_def (phi, i);
      edge e = gimple_phi_arg_edge (phi, i);
      tree arg;

      if (new_code == RSHIFT_EXPR)
	arg = wide_int_to_tree (type, wi::exact_log2 (wi::to_wide (phi_arg)));
      else
	arg = wide_int_to_tree (type, wi::to_wide (phi_arg) - 1);

      add_phi_arg (new_phi, arg, e,
		   gimple_phi_arg_location (phi, e->dest_idx));
    }

  /* Add a gimple_convert to integer_type_node for new_phires
     since it might be a long long which we want to convert
     into an integer or a bit_int that we want to convert into
     an integer.  */
  gimple_stmt_iterator gsi;
  if (new_code == RSHIFT_EXPR)
    {
      gsi = gsi_for_stmt (stmt);
      new_phires = gimple_convert (&gsi, true, GSI_SAME_STMT,
				   gimple_location (stmt),
				   integer_type_node, new_phires);
    }

  gimple_assign_set_rhs2 (stmt, new_phires);
  gimple_assign_set_rhs_code (stmt, new_code);
  if (needs_reset)
    reset_flow_sensitive_info (gimple_assign_lhs (stmt));
  update_stmt (stmt);

  gsi = gsi_for_phi (phi);
  remove_phi_node (&gsi, true);

  return true;
}

/* Determine whether applying the 2 permutations (mask1 then mask2)
   gives back one of the input.  */

static int
is_combined_permutation_identity (tree mask1, tree mask2)
{
  tree mask;
  unsigned HOST_WIDE_INT nelts, i, j;
  bool maybe_identity1 = true;
  bool maybe_identity2 = true;

  gcc_checking_assert (TREE_CODE (mask1) == VECTOR_CST
		       && TREE_CODE (mask2) == VECTOR_CST);

  /* For VLA masks, check for the following pattern:
     v1 = VEC_PERM_EXPR (v0, ..., mask1)
     v2 = VEC_PERM_EXPR (v1, ..., mask2)
     -->
     v2 = v0
     if mask1 == mask2 == {nelts - 1, nelts - 2, ...}.  */

  if (operand_equal_p (mask1, mask2, 0)
      && !VECTOR_CST_NELTS (mask1).is_constant ())
    {
      vec_perm_builder builder;
      if (tree_to_vec_perm_builder (&builder, mask1))
	{
	  poly_uint64 nelts = TYPE_VECTOR_SUBPARTS (TREE_TYPE (mask1));
	  vec_perm_indices sel (builder, 1, nelts);
	  if (sel.series_p (0, 1, nelts - 1, -1))
	    return 1;
	}
    }

  mask = fold_ternary (VEC_PERM_EXPR, TREE_TYPE (mask1), mask1, mask1, mask2);
  if (mask == NULL_TREE || TREE_CODE (mask) != VECTOR_CST)
    return 0;

  if (!VECTOR_CST_NELTS (mask).is_constant (&nelts))
    return 0;
  for (i = 0; i < nelts; i++)
    {
      tree val = VECTOR_CST_ELT (mask, i);
      gcc_assert (TREE_CODE (val) == INTEGER_CST);
      j = TREE_INT_CST_LOW (val) & (2 * nelts - 1);
      if (j == i)
	maybe_identity2 = false;
      else if (j == i + nelts)
	maybe_identity1 = false;
      else
	return 0;
    }
  return maybe_identity1 ? 1 : maybe_identity2 ? 2 : 0;
}

/* Combine a shuffle with its arguments.  Returns true if there were any
   changes made.  */

static bool
simplify_permutation (gimple_stmt_iterator *gsi)
{
  gimple *stmt = gsi_stmt (*gsi);
  gimple *def_stmt = NULL;
  tree op0, op1, op2, op3, arg0, arg1;
  enum tree_code code, code2 = ERROR_MARK;
  bool single_use_op0 = false;

  gcc_checking_assert (gimple_assign_rhs_code (stmt) == VEC_PERM_EXPR);

  op0 = gimple_assign_rhs1 (stmt);
  op1 = gimple_assign_rhs2 (stmt);
  op2 = gimple_assign_rhs3 (stmt);

  if (TREE_CODE (op2) != VECTOR_CST)
    return false;

  if (TREE_CODE (op0) == VECTOR_CST)
    {
      code = VECTOR_CST;
      arg0 = op0;
    }
  else if (TREE_CODE (op0) == SSA_NAME)
    {
      def_stmt = get_prop_source_stmt (op0, false, &single_use_op0);
      if (!def_stmt)
	return false;
      code = gimple_assign_rhs_code (def_stmt);
      if (code == VIEW_CONVERT_EXPR)
	{
	  tree rhs = gimple_assign_rhs1 (def_stmt);
	  tree name = TREE_OPERAND (rhs, 0);
	  if (TREE_CODE (name) != SSA_NAME)
	    return false;
	  if (!has_single_use (name))
	    single_use_op0 = false;
	  /* Here we update the def_stmt through this VIEW_CONVERT_EXPR,
	     but still keep the code to indicate it comes from
	     VIEW_CONVERT_EXPR.  */
	  def_stmt = safe_dyn_cast<gassign *> (SSA_NAME_DEF_STMT (name));
	  if (!def_stmt)
	    return false;
	  if (gimple_assign_rhs_code (def_stmt) != CONSTRUCTOR)
	    return false;
	}
      if (!can_propagate_from (def_stmt))
	return false;
      arg0 = gimple_assign_rhs1 (def_stmt);
    }
  else
    return false;

  /* Two consecutive shuffles.  */
  if (code == VEC_PERM_EXPR)
    {
      tree orig;
      int ident;

      if (op0 != op1)
	return false;
      op3 = gimple_assign_rhs3 (def_stmt);
      if (TREE_CODE (op3) != VECTOR_CST)
	return false;
      /* is_combined_permutation_identity assumes that both permutes and
	 their inputs have the same number of elements.  Mixed widths are
	 left to the match.pd VEC_PERM merge patterns.  */
      if (maybe_ne (TYPE_VECTOR_SUBPARTS (TREE_TYPE (op2)),
		    TYPE_VECTOR_SUBPARTS (TREE_TYPE (op3)))
	  || maybe_ne (TYPE_VECTOR_SUBPARTS (TREE_TYPE (op0)),
		       TYPE_VECTOR_SUBPARTS
			 (TREE_TYPE (gimple_assign_rhs1 (def_stmt)))))
	return false;
      ident = is_combined_permutation_identity (op3, op2);
      if (!ident)
	return false;
      orig = (ident == 1) ? gimple_assign_rhs1 (def_stmt)
			  : gimple_assign_rhs2 (def_stmt);
      gimple_assign_set_rhs1 (stmt, unshare_expr (orig));
      gimple_assign_set_rhs_code (stmt, TREE_CODE (orig));
      gimple_set_num_ops (stmt, 2);
      update_stmt (stmt);
      remove_prop_source_from_use (op0);
      return true;
    }
  else if (code == CONSTRUCTOR
	   || code == VECTOR_CST
	   || code == VIEW_CONVERT_EXPR)
    {
      if (op0 != op1)
	{
	  if (TREE_CODE (op0) == SSA_NAME && !single_use_op0)
	    return false;

	  if (TREE_CODE (op1) == VECTOR_CST)
	    arg1 = op1;
	  else if (TREE_CODE (op1) == SSA_NAME)
	    {
	      gimple *def_stmt2 = get_prop_source_stmt (op1, true, NULL);
	      if (!def_stmt2)
		return false;
	      code2 = gimple_assign_rhs_code (def_stmt2);
	      if (code2 == VIEW_CONVERT_EXPR)
		{
		  tree rhs = gimple_assign_rhs1 (def_stmt2);
		  tree name = TREE_OPERAND (rhs, 0);
		  if (TREE_CODE (name) != SSA_NAME)
		    return false;
		  if (!has_single_use (name))
		    return false;
		  def_stmt2
		    = safe_dyn_cast<gassign *> (SSA_NAME_DEF_STMT (name));
		  if (!def_stmt2)
		    return false;
		  if (gimple_assign_rhs_code (def_stmt2) != CONSTRUCTOR)
		    return false;
		}
	      else if (code2 != CONSTRUCTOR && code2 != VECTOR_CST)
		return false;
	      if (!can_propagate_from (def_stmt2))
		return false;
	      arg1 = gimple_assign_rhs1 (def_stmt2);
	    }
	  else
	    return false;
	}
      else
	{
	  /* Already used twice in this statement.  */
	  if (TREE_CODE (op0) == SSA_NAME && num_imm_uses (op0) > 2)
	    return false;
	  arg1 = arg0;
	}

      /* If there are any VIEW_CONVERT_EXPRs found when finding permutation
	 operands source, check whether it's valid to transform and prepare
	 the required new operands.  */
      if (code == VIEW_CONVERT_EXPR || code2 == VIEW_CONVERT_EXPR)
	{
	  /* Figure out the target vector type to which operands should be
	     converted.  If both are CONSTRUCTOR, the types should be the
	     same, otherwise, use the one of CONSTRUCTOR.  */
	  tree tgt_type = NULL_TREE;
	  if (code == VIEW_CONVERT_EXPR)
	    {
	      gcc_assert (gimple_assign_rhs_code (def_stmt) == CONSTRUCTOR);
	      code = CONSTRUCTOR;
	      tgt_type = TREE_TYPE (arg0);
	    }
	  if (code2 == VIEW_CONVERT_EXPR)
	    {
	      tree arg1_type = TREE_TYPE (arg1);
	      if (tgt_type == NULL_TREE)
		tgt_type = arg1_type;
	      else if (tgt_type != arg1_type)
		return false;
	    }

	  if (!VECTOR_TYPE_P (tgt_type))
	    return false;
	  tree op2_type = TREE_TYPE (op2);

	  /* Figure out the shrunk factor.  */
	  poly_uint64 tgt_units = TYPE_VECTOR_SUBPARTS (tgt_type);
	  poly_uint64 op2_units = TYPE_VECTOR_SUBPARTS (op2_type);
	  if (maybe_gt (tgt_units, op2_units))
	    return false;
	  unsigned int factor;
	  if (!constant_multiple_p (op2_units, tgt_units, &factor))
	    return false;

	  /* Build the new permutation control vector as target vector.  */
	  vec_perm_builder builder;
	  if (!tree_to_vec_perm_builder (&builder, op2))
	    return false;
	  vec_perm_indices indices (builder, 2, op2_units);
	  vec_perm_indices new_indices;
	  if (new_indices.new_shrunk_vector (indices, factor))
	    {
	      tree mask_type = tgt_type;
	      if (!VECTOR_INTEGER_TYPE_P (mask_type))
		{
		  tree elem_type = TREE_TYPE (mask_type);
		  unsigned elem_size = TREE_INT_CST_LOW (TYPE_SIZE (elem_type));
		  tree int_type = build_nonstandard_integer_type (elem_size, 0);
		  mask_type = build_vector_type (int_type, tgt_units);
		}
	      op2 = vec_perm_indices_to_tree (mask_type, new_indices);
	    }
	  else
	    return false;

	  /* Convert the VECTOR_CST to the appropriate vector type.  */
	  if (tgt_type != TREE_TYPE (arg0))
	    arg0 = fold_build1 (VIEW_CONVERT_EXPR, tgt_type, arg0);
	  else if (tgt_type != TREE_TYPE (arg1))
	    arg1 = fold_build1 (VIEW_CONVERT_EXPR, tgt_type, arg1);
	}

      /* VIEW_CONVERT_EXPR should be updated to CONSTRUCTOR before.  */
      gcc_assert (code == CONSTRUCTOR || code == VECTOR_CST);

      /* Shuffle of a constructor.  */
      tree res_type
	= build_vector_type (TREE_TYPE (TREE_TYPE (arg0)),
			     TYPE_VECTOR_SUBPARTS (TREE_TYPE (op2)));
      tree opt = fold_ternary (VEC_PERM_EXPR, res_type, arg0, arg1, op2);
      if (!opt
	  || (TREE_CODE (opt) != CONSTRUCTOR && TREE_CODE (opt) != VECTOR_CST))
	return false;
      /* Found VIEW_CONVERT_EXPR before, need one explicit conversion.  */
      if (res_type != TREE_TYPE (op0))
	{
	  tree name = make_ssa_name (TREE_TYPE (opt));
	  gimple *ass_stmt = gimple_build_assign (name, opt);
	  gsi_insert_before (gsi, ass_stmt, GSI_SAME_STMT);
	  opt = build1 (VIEW_CONVERT_EXPR, TREE_TYPE (op0), name);
	}
      gimple_assign_set_rhs_from_tree (gsi, opt);
      update_stmt (gsi_stmt (*gsi));
      if (TREE_CODE (op0) == SSA_NAME)
	remove_prop_source_from_use (op0);
      if (op0 != op1 && TREE_CODE (op1) == SSA_NAME)
	remove_prop_source_from_use (op1);
      return true;
    }

  return false;
}

/* Get the BIT_FIELD_REF definition of VAL, if any, looking through
   conversions with code CONV_CODE or update it if still ERROR_MARK.
   Return NULL_TREE if no such matching def was found.  */

static tree
get_bit_field_ref_def (tree val, enum tree_code &conv_code)
{
  if (TREE_CODE (val) != SSA_NAME)
    return NULL_TREE ;
  gimple *def_stmt = get_prop_source_stmt (val, false, NULL);
  if (!def_stmt)
    return NULL_TREE;
  enum tree_code code = gimple_assign_rhs_code (def_stmt);
  if (code == FLOAT_EXPR
      || code == FIX_TRUNC_EXPR
      || CONVERT_EXPR_CODE_P (code))
    {
      tree op1 = gimple_assign_rhs1 (def_stmt);
      if (conv_code == ERROR_MARK)
	conv_code = code;
      else if (conv_code != code)
	return NULL_TREE;
      if (TREE_CODE (op1) != SSA_NAME)
	return NULL_TREE;
      def_stmt = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (op1));
      if (!def_stmt)
	return NULL_TREE;
      code = gimple_assign_rhs_code (def_stmt);
    }
  if (code != BIT_FIELD_REF)
    return NULL_TREE;
  return gimple_assign_rhs1 (def_stmt);
}

/* Rewrite a chain of BIT_INSERT_EXPRs that each insert one element into
   a vector, like
     v_1 = BIT_INSERT_EXPR <v_0, a_2, 0>;
     v_3 = BIT_INSERT_EXPR <v_1, b_4, 32>;
     ...
   into a single CONSTRUCTOR {a_2, b_4, ...} (or a VECTOR_CST) when the
   inserts overwrite every element of the vector, or when the vector at
   the start of the chain is a VECTOR_CST or a CONSTRUCTOR that provides
   the remaining elements.  A CONSTRUCTOR is expanded with vec_init, which
   for instance turns a broadcast written element by element into a single
   splat instruction.  The statements of the chain that become dead are
   queued in SIMPLE_DCE_WORKLIST.  Returns true if there were any
   changes.  */

static bool
simplify_bit_insert_chain (gimple_stmt_iterator *gsi,
			   bitmap simple_dce_worklist)
{
  gassign *stmt = as_a <gassign *> (gsi_stmt (*gsi));
  tree lhs = gimple_assign_lhs (stmt);
  tree type = TREE_TYPE (lhs);
  unsigned HOST_WIDE_INT nelts;

  if (TREE_CODE (type) != VECTOR_TYPE
      || VECTOR_BOOLEAN_TYPE_P (type)
      || !TYPE_VECTOR_SUBPARTS (type).is_constant (&nelts))
    return false;

  /* Handle the chain once, from its last statement.  */
  use_operand_p use_p;
  gimple *use_stmt;
  if (single_imm_use (lhs, &use_p, &use_stmt)
      && is_gimple_assign (use_stmt)
      && gimple_assign_rhs_code (use_stmt) == BIT_INSERT_EXPR
      && gimple_assign_rhs1 (use_stmt) == lhs)
    return false;

  tree elt_type = TREE_TYPE (type);
  unsigned HOST_WIDE_INT elt_bits = vector_element_bits (type);
  auto_vec<tree, 16> elts;
  elts.safe_grow_cleared (nelts, true);
  unsigned HOST_WIDE_INT filled = 0;
  unsigned HOST_WIDE_INT ninserts = 0;
  gassign *def = stmt;
  tree base = NULL_TREE;
  do
    {
      tree val = gimple_assign_rhs2 (def);
      tree pos = gimple_assign_rhs3 (def);
      if (!types_compatible_p (TREE_TYPE (val), elt_type)
	  || !tree_fits_uhwi_p (pos)
	  || tree_to_uhwi (pos) % elt_bits != 0)
	break;
      unsigned HOST_WIDE_INT lane = tree_to_uhwi (pos) / elt_bits;
      if (lane >= nelts)
	break;
      /* A later insert into the same lane wins.  */
      if (!elts[lane])
	{
	  elts[lane] = val;
	  filled++;
	}
      ninserts++;
      base = gimple_assign_rhs1 (def);
      /* Continue with the previous insert of the chain while some lanes
	 are still unknown.  Only look through inserts used by the chain
	 alone, the others have to stay anyway.  */
      def = NULL;
      if (filled < nelts && TREE_CODE (base) == SSA_NAME)
	{
	  /* Bound the walk if the same lanes are written many times.  */
	  if (ninserts >= 2 * nelts)
	    return false;
	  gassign *prev = dyn_cast <gassign *> (SSA_NAME_DEF_STMT (base));
	  if (prev
	      && gimple_assign_rhs_code (prev) == BIT_INSERT_EXPR
	      && has_single_use (base))
	    def = prev;
	}
    }
  while (def);
  /* A single insert is already a single operation, and other
     simplifications (like extracting part of the inserted value with a
     BIT_FIELD_REF) only handle BIT_INSERT_EXPR.  Requiring two inserts
     also means that the first operand of STMT is defined by an insert of
     the chain, which is what is queued for DCE below.  */
  if (ninserts < 2)
    return false;

  /* Take the elements that are not overwritten from the start of the
     chain.  */
  if (filled < nelts)
    {
      if (TREE_CODE (base) == VECTOR_CST)
	{
	  for (unsigned HOST_WIDE_INT i = 0; i < nelts; i++)
	    if (!elts[i])
	      elts[i] = VECTOR_CST_ELT (base, i);
	}
      else if (TREE_CODE (base) == SSA_NAME)
	{
	  gassign *bdef = dyn_cast <gassign *> (SSA_NAME_DEF_STMT (base));
	  if (!bdef || gimple_assign_rhs_code (bdef) != CONSTRUCTOR)
	    return false;
	  tree ctor = gimple_assign_rhs1 (bdef);
	  if (!types_compatible_p (TREE_TYPE (ctor), type))
	    return false;
	  /* Elements that are vectors themselves are not handled.  */
	  if (CONSTRUCTOR_NELTS (ctor) != 0
	      && TREE_CODE (TREE_TYPE (CONSTRUCTOR_ELT (ctor, 0)->value))
		 == VECTOR_TYPE)
	    return false;
	  for (unsigned HOST_WIDE_INT i = 0; i < nelts; i++)
	    if (!elts[i])
	      {
		if (i < CONSTRUCTOR_NELTS (ctor))
		  {
		    constructor_elt *ce = CONSTRUCTOR_ELT (ctor, i);
		    if (ce->index
			&& (!tree_fits_uhwi_p (ce->index)
			    || tree_to_uhwi (ce->index) != i))
		      return false;
		    elts[i] = ce->value;
		  }
		else
		  /* Trailing elements of a CONSTRUCTOR are zero.  */
		  elts[i] = build_zero_cst (elt_type);
	      }
	}
      else
	return false;
    }

  /* The CONSTRUCTOR uses the elements at the place of the last insert,
     which can extend their live range.  Do not do that for SSA names
     that occur in abnormal PHIs.  */
  bool all_constant = true;
  for (tree elt : elts)
    if (TREE_CODE (elt) == SSA_NAME
	&& SSA_NAME_OCCURS_IN_ABNORMAL_PHI (elt))
      return false;
    else if (!CONSTANT_CLASS_P (elt))
      all_constant = false;

  tree new_rhs;
  if (all_constant)
    {
      tree_vector_builder builder (type, nelts, 1);
      for (tree elt : elts)
	builder.quick_push (elt);
      new_rhs = builder.build ();
    }
  else
    {
      vec<constructor_elt, va_gc> *ce;
      vec_alloc (ce, nelts);
      for (tree elt : elts)
	CONSTRUCTOR_APPEND_ELT (ce, NULL_TREE, elt);
      new_rhs = build_constructor (type, ce);
    }

  tree old_vec = gimple_assign_rhs1 (stmt);
  if (TREE_CODE (old_vec) == SSA_NAME)
    bitmap_set_bit (simple_dce_worklist, SSA_NAME_VERSION (old_vec));
  gimple_assign_set_rhs_from_tree (gsi, new_rhs);
  update_stmt (gsi_stmt (*gsi));
  return true;
}

/* Recognize a VEC_PERM_EXPR.  Returns true if there were any changes.  */

static bool
simplify_vector_constructor (gimple_stmt_iterator *gsi)
{
  gimple *stmt = gsi_stmt (*gsi);
  tree op, orig[2], type;
  unsigned i;
  unsigned HOST_WIDE_INT nelts;
  unsigned HOST_WIDE_INT refnelts;
  enum tree_code conv_code;
  constructor_elt *elt;

  op = gimple_assign_rhs1 (stmt);
  type = TREE_TYPE (op);
  gcc_checking_assert (TREE_CODE (op) == CONSTRUCTOR
		       && TREE_CODE (type) == VECTOR_TYPE);

  if (!TYPE_VECTOR_SUBPARTS (type).is_constant (&nelts))
    return false;

  orig[0] = NULL;
  orig[1] = NULL;
  tree orig_elem_type = NULL_TREE;
  bool elem_sign_mismatch = false;
  conv_code = ERROR_MARK;
  bool maybe_ident = true;
  bool maybe_blend[2] = { true, true };
  tree one_constant = NULL_TREE;
  tree one_nonconstant = NULL_TREE;
  tree subelt;
  auto_vec<tree> constants;
  constants.safe_grow_cleared (nelts, true);
  auto_vec<std::pair<unsigned, unsigned>, 64> elts;
  unsigned int tsubelts = 0;
  FOR_EACH_VEC_SAFE_ELT (CONSTRUCTOR_ELTS (op), i, elt)
    {
      tree ref, op1;
      unsigned int elem, src_elem_size;
      unsigned HOST_WIDE_INT nsubelts = 1;

      if (i >= nelts)
	return false;

      /* Look for elements extracted and possibly converted from
         another vector.  */
      op1 = get_bit_field_ref_def (elt->value, conv_code);
      if (op1
	  && TREE_CODE ((ref = TREE_OPERAND (op1, 0))) == SSA_NAME
	  /* Do not extend the live range of an SSA name that occurs in an
	     abnormal PHI.  */
	  && !SSA_NAME_OCCURS_IN_ABNORMAL_PHI (ref)
	  && VECTOR_TYPE_P (TREE_TYPE (ref))
	  && (tree_nop_conversion_p (TREE_TYPE (op1),
				     TREE_TYPE (TREE_TYPE (ref)))
	      || (VECTOR_TYPE_P (TREE_TYPE (op1))
		  && tree_nop_conversion_p (TREE_TYPE (TREE_TYPE (op1)),
					    TREE_TYPE (TREE_TYPE (ref)))
		  && TYPE_VECTOR_SUBPARTS (TREE_TYPE (op1))
			.is_constant (&nsubelts)))
	  && constant_multiple_p (bit_field_size (op1), nsubelts,
				  &src_elem_size)
	  && constant_multiple_p (bit_field_offset (op1), src_elem_size, &elem)
	  && TYPE_VECTOR_SUBPARTS (TREE_TYPE (ref)).is_constant (&refnelts))
	{
	  unsigned int j;
	  for (j = 0; j < 2; ++j)
	    {
	      if (!orig[j])
		{
		  if (j == 0
		      || useless_type_conversion_p (TREE_TYPE (orig[0]),
						    TREE_TYPE (ref)))
		    break;
		}
	      else if (ref == orig[j])
		break;
	    }
	  /* Found a suitable vector element.  */
	  if (j < 2)
	    {
	      orig[j] = ref;
	      /* Track what element type was actually extracted (which may
		 differ in signedness from the vector's element type due to
		 tree_nop_conversion_p).  The first extraction is always
		 from ORIG[0]; remember whether a later one, from either
		 vector, differs in signedness.  A vector type has the
		 signedness of its element type.  */
	      if (!orig_elem_type)
		orig_elem_type = TREE_TYPE (op1);
	      else if (TYPE_UNSIGNED (TREE_TYPE (op1))
		       != TYPE_UNSIGNED (orig_elem_type))
		elem_sign_mismatch = true;
	      if (elem != i || j != 0)
		maybe_ident = false;
	      if (elem != i)
		maybe_blend[j] = false;
	      for (unsigned int k = 0; k < nsubelts; ++k)
		elts.safe_push (std::make_pair (j, elem + k));
	      tsubelts += nsubelts;
	      continue;
	    }
	  /* Else fallthru.  */
	}
      /* Handle elements not extracted from a vector.
          1. constants by permuting with constant vector
	  2. a unique non-constant element by permuting with a splat vector  */
      if (orig[1]
	  && orig[1] != error_mark_node)
	return false;
      orig[1] = error_mark_node;
      if (VECTOR_TYPE_P (TREE_TYPE (elt->value))
	  && !TYPE_VECTOR_SUBPARTS (TREE_TYPE (elt->value))
			.is_constant (&nsubelts))
	return false;
      if (CONSTANT_CLASS_P (elt->value))
	{
	  if (one_nonconstant)
	    return false;
	  if (!one_constant)
	    one_constant = TREE_CODE (elt->value) == VECTOR_CST
			   ? VECTOR_CST_ELT (elt->value, 0)
			   : elt->value;
	  if (TREE_CODE (elt->value) == VECTOR_CST)
	    {
	      for (unsigned int k = 0; k < nsubelts; k++)
		constants[tsubelts + k] = VECTOR_CST_ELT (elt->value, k);
	    }
	  else
	    constants[tsubelts] = elt->value;
	}
      else
	{
	  if (one_constant)
	    return false;
	  subelt = VECTOR_TYPE_P (TREE_TYPE (elt->value))
		   ? ssa_uniform_vector_p (elt->value)
		   : elt->value;
	  if (!subelt
	      /* The splat of the element of a uniform vector is a new use
		 of that element.  Do not extend the live range of an SSA
		 name that occurs in an abnormal PHI.  */
	      || (VECTOR_TYPE_P (TREE_TYPE (elt->value))
		  && TREE_CODE (subelt) == SSA_NAME
		  && SSA_NAME_OCCURS_IN_ABNORMAL_PHI (subelt)))
	    return false;
	  if (!one_nonconstant)
	    one_nonconstant = subelt;
	  else if (!operand_equal_p (one_nonconstant, subelt, 0))
	    return false;
	}
      for (unsigned int k = 0; k < nsubelts; ++k)
	elts.safe_push (std::make_pair (1, tsubelts + k));
      tsubelts += nsubelts;
      maybe_ident = false;
    }

  if (elts.length () < nelts)
    return false;

  if (! orig[0]
      || ! VECTOR_TYPE_P (TREE_TYPE (orig[0])))
    return false;

  /* A conversion of the permuted vector converts every element with the
     signedness of ORIG_ELEM_TYPE, which is wrong if the elements were
     extracted with different signedness.  */
  if (conv_code != ERROR_MARK && elem_sign_mismatch)
    return false;
  refnelts = TYPE_VECTOR_SUBPARTS (TREE_TYPE (orig[0])).to_constant ();
  /* We currently do not handle larger destination vectors.  */
  if (refnelts < nelts)
    return false;

  /* Determine the element type for the conversion source.
     As orig_elem_type keeps track of the original type, check
     if we need to perform a sign swap after permuting.
     We need to be able to construct a vector type from the element
     type which is not possible for e.g. BitInt or pointers
     so pun with an integer type if needed.   */
  tree perm_eltype = TREE_TYPE (TREE_TYPE (orig[0]));
  bool sign_change_p = false;
  if (conv_code != ERROR_MARK
      && orig_elem_type
      && TYPE_SIGN (orig_elem_type) != TYPE_SIGN (perm_eltype))
    {
      perm_eltype = signed_or_unsigned_type_for
	(TYPE_UNSIGNED (orig_elem_type), perm_eltype);
      sign_change_p = true;
    }
  tree conv_src_type = build_vector_type (perm_eltype, nelts);

  if (maybe_ident)
    {
      /* When there is no conversion, use the target type directly.  */
      if (conv_code == ERROR_MARK && nelts != refnelts)
	conv_src_type = type;
      if (conv_code != ERROR_MARK
	  && !supportable_convert_operation (conv_code, type, conv_src_type))
	{
	  /* Only few targets implement direct conversion patterns so try
	     some simple special cases via VEC_[UN]PACK[_FLOAT]_LO_EXPR.  */
	  optab optab;
	  insn_code icode;
	  tree halfvectype, dblvectype;
	  enum tree_code unpack_op;

	  if (!BYTES_BIG_ENDIAN)
	    unpack_op = (FLOAT_TYPE_P (TREE_TYPE (type))
			 ? VEC_UNPACK_FLOAT_LO_EXPR
			 : VEC_UNPACK_LO_EXPR);
	  else
	    unpack_op = (FLOAT_TYPE_P (TREE_TYPE (type))
			 ? VEC_UNPACK_FLOAT_HI_EXPR
			 : VEC_UNPACK_HI_EXPR);

	  /* Conversions between DFP and FP have no special tree code
	     but we cannot handle those since all relevant vector conversion
	     optabs only have a single mode.  */
	  if (CONVERT_EXPR_CODE_P (conv_code)
	      && FLOAT_TYPE_P (TREE_TYPE (type))
	      && (DECIMAL_FLOAT_TYPE_P (TREE_TYPE (type))
		  != DECIMAL_FLOAT_TYPE_P (TREE_TYPE (conv_src_type))))
	    return false;

	  if (CONVERT_EXPR_CODE_P (conv_code)
	      && (2 * TYPE_PRECISION (TREE_TYPE (TREE_TYPE (orig[0])))
		  == TYPE_PRECISION (TREE_TYPE (type)))
	      && orig_elem_type
	      && useless_type_conversion_p (orig_elem_type,
					    TREE_TYPE (TREE_TYPE (orig[0])))
	      && mode_for_vector (as_a <scalar_mode>
				  (TYPE_MODE (TREE_TYPE (TREE_TYPE (orig[0])))),
				  nelts * 2).exists ()
	      && (dblvectype
		  = build_vector_type (TREE_TYPE (TREE_TYPE (orig[0])),
				       nelts * 2))
	      /* Only use it for vector modes or for vector booleans
		 represented as scalar bitmasks.  See PR95528.  */
	      && (VECTOR_MODE_P (TYPE_MODE (dblvectype))
		  || VECTOR_BOOLEAN_TYPE_P (dblvectype))
	      && (optab = optab_for_tree_code (unpack_op,
					       dblvectype,
					       optab_default))
	      && ((icode = optab_handler (optab, TYPE_MODE (dblvectype)))
		  != CODE_FOR_nothing)
	      && (insn_data[icode].operand[0].mode == TYPE_MODE (type)))
	    {
	      gimple_seq stmts = NULL;
	      tree dbl;
	      if (refnelts == nelts)
		{
		  /* ???  Paradoxical subregs don't exist, so insert into
		     the lower half of a wider zero vector.  */
		  dbl = gimple_build (&stmts, BIT_INSERT_EXPR, dblvectype,
				      build_zero_cst (dblvectype), orig[0],
				      bitsize_zero_node);
		}
	      else if (refnelts == 2 * nelts)
		dbl = orig[0];
	      else
		dbl = gimple_build (&stmts, BIT_FIELD_REF, dblvectype,
				    orig[0], TYPE_SIZE (dblvectype),
				    bitsize_zero_node);
	      gsi_insert_seq_before (gsi, stmts, GSI_SAME_STMT);
	      gimple_assign_set_rhs_with_ops (gsi, unpack_op, dbl);
	    }
	  else if (CONVERT_EXPR_CODE_P (conv_code)
		   && (TYPE_PRECISION (TREE_TYPE (TREE_TYPE (orig[0])))
		       == 2 * TYPE_PRECISION (TREE_TYPE (type)))
		   && orig_elem_type
		   && useless_type_conversion_p (orig_elem_type,
						 TREE_TYPE (TREE_TYPE (orig[0])))
		   && mode_for_vector (as_a <scalar_mode>
				         (TYPE_MODE
					   (TREE_TYPE (TREE_TYPE (orig[0])))),
				       nelts / 2).exists ()
		   && (halfvectype
		         = build_vector_type (TREE_TYPE (TREE_TYPE (orig[0])),
					      nelts / 2))
		   /* Only use it for vector modes or for vector booleans
		      represented as scalar bitmasks.  See PR95528.  */
		   && (VECTOR_MODE_P (TYPE_MODE (halfvectype))
		       || VECTOR_BOOLEAN_TYPE_P (halfvectype))
		   && (optab = optab_for_tree_code (VEC_PACK_TRUNC_EXPR,
						    halfvectype,
						    optab_default))
		   && ((icode = optab_handler (optab, TYPE_MODE (halfvectype)))
		       != CODE_FOR_nothing)
		   && (insn_data[icode].operand[0].mode == TYPE_MODE (type)))
	    {
	      gimple_seq stmts = NULL;
	      tree low = gimple_build (&stmts, BIT_FIELD_REF, halfvectype,
				       orig[0], TYPE_SIZE (halfvectype),
				       bitsize_zero_node);
	      tree hig = gimple_build (&stmts, BIT_FIELD_REF, halfvectype,
				       orig[0], TYPE_SIZE (halfvectype),
				       TYPE_SIZE (halfvectype));
	      gsi_insert_seq_before (gsi, stmts, GSI_SAME_STMT);
	      gimple_assign_set_rhs_with_ops (gsi, VEC_PACK_TRUNC_EXPR,
					      low, hig);
	    }
	  else
	    return false;
	  update_stmt (gsi_stmt (*gsi));
	  return true;
	}
      if (nelts != refnelts)
	{
	  gassign *lowpart
	    = gimple_build_assign (make_ssa_name (conv_src_type),
				   build3 (BIT_FIELD_REF, conv_src_type,
					   orig[0], TYPE_SIZE (conv_src_type),
					   bitsize_zero_node));
	  gsi_insert_before (gsi, lowpart, GSI_SAME_STMT);
	  orig[0] = gimple_assign_lhs (lowpart);
	}
      else if (sign_change_p)
	{
	  gassign *conv
	    = gimple_build_assign (make_ssa_name (conv_src_type),
				   build1 (VIEW_CONVERT_EXPR, conv_src_type,
					   orig[0]));
	  gsi_insert_before (gsi, conv, GSI_SAME_STMT);
	  orig[0] = gimple_assign_lhs (conv);
	}
      if (conv_code == ERROR_MARK)
	{
	  tree src_type = TREE_TYPE (orig[0]);
	  if (!useless_type_conversion_p (type, src_type))
	    {
	      gcc_assert (known_eq (TYPE_VECTOR_SUBPARTS (type),
				    TYPE_VECTOR_SUBPARTS (src_type))
			  && tree_nop_conversion_p (TREE_TYPE (type),
						    TREE_TYPE (src_type)));
	      tree rhs = build1 (VIEW_CONVERT_EXPR, type, orig[0]);
	      orig[0] = make_ssa_name (type);
	      gassign *assign = gimple_build_assign (orig[0], rhs);
	      gsi_insert_before (gsi, assign, GSI_SAME_STMT);
	    }
	  gimple_assign_set_rhs_from_tree (gsi, orig[0]);
	}
      else
	gimple_assign_set_rhs_with_ops (gsi, conv_code, orig[0],
					NULL_TREE, NULL_TREE);
    }
  else
    {
      /* If we combine a vector with a non-vector avoid cases where
	 we'll obviously end up with more GIMPLE stmts which is when
	 we'll later not fold this to a single insert into the vector
	 and we had a single extract originally.  See PR92819.  */
      if (nelts == 2
	  && refnelts > 2
	  && orig[1] == error_mark_node
	  && !maybe_blend[0])
	return false;
      tree mask_type, perm_type;
      perm_type = TREE_TYPE (orig[0]);
      if (conv_code != ERROR_MARK
	  && !supportable_convert_operation (conv_code, type, conv_src_type))
	return false;

      /* Now that we know the number of elements of the source build the
	 permute vector.
	 ???  When the second vector has constant values we can shuffle
	 it and its source indexes to make the permutation supported.
	 For now it mimics a blend.  */
      vec_perm_builder sel (refnelts, refnelts, 1);
      bool all_same_p = true;
      for (i = 0; i < elts.length (); ++i)
	{
	  sel.quick_push (elts[i].second + elts[i].first * refnelts);
	  all_same_p &= known_eq (sel[i], sel[0]);
	}
      /* And fill the tail with "something".  It's really don't care,
         and ideally we'd allow VEC_PERM to have a smaller destination
	 vector.  As a heuristic:

	 (a) if what we have so far duplicates a single element, make the
	     tail do the same

	 (b) otherwise preserve a uniform orig[0].  This facilitates
	     later pattern-matching of VEC_PERM_EXPR to a BIT_INSERT_EXPR.  */
      for (; i < refnelts; ++i)
	sel.quick_push (all_same_p
			? sel[0]
			: (elts[0].second == 0 && elts[0].first == 0
			   ? 0 : refnelts) + i);
      vec_perm_indices indices (sel, orig[1] ? 2 : 1, refnelts);
      machine_mode vmode = TYPE_MODE (perm_type);
      if ((cfun->curr_properties & PROP_gimple_lvec)
	  && !can_vec_perm_const_p (vmode, vmode, indices))
	return false;
      mask_type = build_vector_type (ssizetype, refnelts);
      tree op2 = vec_perm_indices_to_tree (mask_type, indices);
      bool converted_orig1 = false;
      gimple_seq stmts = NULL;
      if (!orig[1])
	orig[1] = orig[0];
      else if (orig[1] == error_mark_node
	       && one_nonconstant)
	{
	  /* ???  We can see if we can safely convert to the original
	     element type.  */
	  converted_orig1 = conv_code != ERROR_MARK;
	  tree target_type = converted_orig1 ? type : perm_type;
	  tree nonconstant_for_splat = one_nonconstant;
	  /* If there's a nop conversion between the target element type and
	     the nonconstant's type, convert it.  */
	  if (!useless_type_conversion_p (TREE_TYPE (target_type),
					  TREE_TYPE (one_nonconstant)))
	    nonconstant_for_splat
	      = gimple_build (&stmts, NOP_EXPR, TREE_TYPE (target_type),
			      one_nonconstant);
	  orig[1] = gimple_build_vector_from_val (&stmts, UNKNOWN_LOCATION,
						  target_type,
						  nonconstant_for_splat);
	}
      else if (orig[1] == error_mark_node)
	{
	  /* ???  See if we can convert the vector to the original type.  */
	  converted_orig1 = conv_code != ERROR_MARK;
	  unsigned n = converted_orig1 ? nelts : refnelts;
	  tree target_type = converted_orig1 ? type : perm_type;
	  tree_vector_builder vec (target_type, n, 1);
	  for (unsigned i = 0; i < n; ++i)
	    if (i < nelts && constants[i])
	      {
		tree constant = constants[i];
		/* If there's a nop conversion, convert the constant.  */
		if (!useless_type_conversion_p (TREE_TYPE (target_type),
						TREE_TYPE (constant)))
		  constant = fold_convert (TREE_TYPE (target_type), constant);
		vec.quick_push (constant);
	      }
	    else
	      {
		/* ??? Push a don't-care value.  */
		tree constant = one_constant;
		if (!useless_type_conversion_p (TREE_TYPE (target_type),
						TREE_TYPE (constant)))
		  constant = fold_convert (TREE_TYPE (target_type), constant);
		vec.quick_push (constant);
	      }
	  orig[1] = vec.build ();
	}
      tree blend_op2 = NULL_TREE;
      if (converted_orig1)
	{
	  /* Make sure we can do a blend in the target type.  */
	  vec_perm_builder sel (nelts, nelts, 1);
	  for (i = 0; i < elts.length (); ++i)
	    sel.quick_push (elts[i].first
			    ? elts[i].second + nelts : i);
	  vec_perm_indices indices (sel, 2, nelts);
	  machine_mode vmode = TYPE_MODE (type);
	  if ((cfun->curr_properties & PROP_gimple_lvec)
	      && !can_vec_perm_const_p (vmode, vmode, indices))
	    return false;
	  mask_type = build_vector_type (ssizetype, nelts);
	  blend_op2 = vec_perm_indices_to_tree (mask_type, indices);
	}

      /* For a real orig[1] (no splat, constant etc.) we might need to
	 nop-convert it.  Do so here.  */
      if (orig[1] && orig[1] != error_mark_node
	  && !converted_orig1
	  && !useless_type_conversion_p (perm_type, TREE_TYPE (orig[1]))
	  && tree_nop_conversion_p (TREE_TYPE (perm_type),
				    TREE_TYPE (TREE_TYPE (orig[1]))))
	orig[1] = gimple_build (&stmts, VIEW_CONVERT_EXPR, perm_type,
				orig[1]);

      tree orig1_for_perm
	= converted_orig1 ? build_zero_cst (perm_type) : orig[1];
      tree res = gimple_build (&stmts, VEC_PERM_EXPR, perm_type,
			       orig[0], orig1_for_perm, op2);
      /* If we're building a smaller vector, extract the element
	 with the proper type.  */
      if (nelts != refnelts)
	res = gimple_build (&stmts, BIT_FIELD_REF,
			    conv_code != ERROR_MARK ? conv_src_type : type,
			    res,
			    TYPE_SIZE (conv_code != ERROR_MARK ? conv_src_type
							       : type),
			    bitsize_zero_node);
      /* Otherwise, we can still have an intermediate sign change.
	 ??? In that case we have two subsequent conversions.
	 We should be able to merge them.  */
      else if (sign_change_p)
	res = gimple_build (&stmts, VIEW_CONVERT_EXPR, conv_src_type, res);
      /* Finally, apply the conversion.  */
      if (conv_code != ERROR_MARK)
	res = gimple_build (&stmts, conv_code, type, res);
      else if (!useless_type_conversion_p (type, TREE_TYPE (res)))
	{
	  gcc_assert (known_eq (TYPE_VECTOR_SUBPARTS (type),
				TYPE_VECTOR_SUBPARTS (perm_type))
		      && tree_nop_conversion_p (TREE_TYPE (type),
						TREE_TYPE (perm_type)));
	  res = gimple_build (&stmts, VIEW_CONVERT_EXPR, type, res);
	}
      /* Blend in the actual constant.  */
      if (converted_orig1)
	res = gimple_build (&stmts, VEC_PERM_EXPR, type,
			    res, orig[1], blend_op2);
      gsi_insert_seq_before (gsi, stmts, GSI_SAME_STMT);
      gimple_assign_set_rhs_with_ops (gsi, SSA_NAME, res);
    }
  update_stmt (gsi_stmt (*gsi));
  return true;
}

/* Prepare a TARGET_MEM_REF ref so that it can be subsetted as
   lvalue.  This splits out an address computation stmt before *GSI
   and returns a MEM_REF wrapping the address.  */

static tree
prepare_target_mem_ref_lvalue (tree ref, gimple_stmt_iterator *gsi)
{
  if (TREE_CODE (TREE_OPERAND (ref, 0)) == ADDR_EXPR)
    mark_addressable (TREE_OPERAND (TREE_OPERAND (ref, 0), 0));
  tree ptrtype = build_pointer_type (TREE_TYPE (ref));
  tree tem = make_ssa_name (ptrtype);
  gimple *new_stmt
    = gimple_build_assign (tem, build1 (ADDR_EXPR, TREE_TYPE (tem),
					unshare_expr (ref)));
  gsi_insert_before (gsi, new_stmt, GSI_SAME_STMT);
  ref = build2_loc (EXPR_LOCATION (ref),
		    MEM_REF, TREE_TYPE (ref), tem,
		    build_int_cst (TREE_TYPE (TREE_OPERAND (ref, 1)), 0));
  return ref;
}

/* Rewrite the vector load at *GSI to component-wise loads if the load
   is only used in BIT_FIELD_REF extractions with eventual intermediate
   widening.  */

static void
optimize_vector_load (gimple_stmt_iterator *gsi)
{
  gimple *stmt = gsi_stmt (*gsi);
  tree lhs = gimple_assign_lhs (stmt);
  tree rhs = gimple_assign_rhs1 (stmt);
  tree vuse = gimple_vuse (stmt);

  /* Gather BIT_FIELD_REFs to rewrite, looking through
     VEC_UNPACK_{LO,HI}_EXPR.  */
  use_operand_p use_p;
  imm_use_iterator iter;
  bool rewrite = true;
  bool scalar_use = false;
  bool unpack_use = false;
  auto_vec<gassign *, 8> bf_stmts;
  auto_vec<tree, 8> worklist;
  worklist.quick_push (lhs);
  do
    {
      tree def = worklist.pop ();
      unsigned HOST_WIDE_INT def_eltsize
	= TREE_INT_CST_LOW (TYPE_SIZE (TREE_TYPE (TREE_TYPE (def))));
      FOR_EACH_IMM_USE_FAST (use_p, iter, def)
	{
	  gimple *use_stmt = USE_STMT (use_p);
	  if (is_gimple_debug (use_stmt))
	    continue;
	  tree use_lhs;
	  gassign *use_a = dyn_cast<gassign *> (use_stmt);
	  if (!use_a
	      /* For alias reasons we move the use to the place of the
		 load.  Avoid this when abnormals are involved.  */
	      || ((TREE_CODE ((use_lhs = gimple_assign_lhs (use_a)))
		   == SSA_NAME)
		  && SSA_NAME_OCCURS_IN_ABNORMAL_PHI (use_lhs)))
	    {
	      rewrite = false;
	      break;
	    }
	  enum tree_code use_code = gimple_assign_rhs_code (use_a);
	  tree use_rhs = gimple_assign_rhs1 (use_a);
	  if (use_code == BIT_FIELD_REF
	      && TREE_OPERAND (use_rhs, 0) == def
	      /* If its on the VEC_UNPACK_{HI,LO}_EXPR
		 def need to verify it is element aligned.  */
	      && (def == lhs
		  || (known_eq (bit_field_size (use_rhs), def_eltsize)
		      && constant_multiple_p (bit_field_offset (use_rhs),
					      def_eltsize)
		      /* We can simulate the VEC_UNPACK_{HI,LO}_EXPR
			 via a NOP_EXPR only for integral types.
			 ???  Support VEC_UNPACK_FLOAT_{HI,LO}_EXPR.  */
		      && INTEGRAL_TYPE_P (TREE_TYPE (use_rhs)))))
	    {
	      if (!VECTOR_TYPE_P (TREE_TYPE (gimple_assign_lhs (use_a))))
		scalar_use = true;
	      bf_stmts.safe_push (use_a);
	      continue;
	    }
	  /* Walk through one level of VEC_UNPACK_{LO,HI}_EXPR.  */
	  if (def == lhs
	      && (use_code == VEC_UNPACK_HI_EXPR
		  || use_code == VEC_UNPACK_LO_EXPR)
	      && use_rhs == lhs)
	    {
	      unpack_use = true;
	      worklist.safe_push (gimple_assign_lhs (use_a));
	      continue;
	    }
	  rewrite = false;
	  break;
	}
      if (!rewrite)
	break;
    }
  while (!worklist.is_empty ());

  rewrite = rewrite && (scalar_use
			|| unpack_use
			|| !can_implement_p (mov_optab,
					     TYPE_MODE (TREE_TYPE (lhs))));
  if (!rewrite)
    {
      gsi_next (gsi);
      return;
    }
  /* We now have all ultimate uses of the load to rewrite in bf_stmts.  */

  /* Prepare the original ref to be wrapped in adjusted BIT_FIELD_REFs.
     For TARGET_MEM_REFs we have to separate the LEA from the reference.  */
  tree load_rhs = rhs;
  if (TREE_CODE (load_rhs) == TARGET_MEM_REF)
    load_rhs = prepare_target_mem_ref_lvalue (load_rhs, gsi);

  /* Rewrite the BIT_FIELD_REFs to be actual loads, re-emitting them at
     the place of the original load.  */
  for (gassign *use_stmt : bf_stmts)
    {
      tree bfr = gimple_assign_rhs1 (use_stmt);
      tree new_rhs = unshare_expr (load_rhs);
      if (TREE_OPERAND (bfr, 0) != lhs)
	{
	  /* When the BIT_FIELD_REF is on the promoted vector we have to
	     adjust it and emit a conversion afterwards.  */
	  gimple *def_stmt
	      = SSA_NAME_DEF_STMT (TREE_OPERAND (bfr, 0));
	  enum tree_code def_code
	      = gimple_assign_rhs_code (def_stmt);

	  /* The adjusted BIT_FIELD_REF is of the promotion source
	     vector size and at half of the offset...  */
	  new_rhs = fold_build3 (BIT_FIELD_REF,
				 TREE_TYPE (TREE_TYPE (lhs)),
				 new_rhs,
				 TYPE_SIZE (TREE_TYPE (TREE_TYPE (lhs))),
				 size_binop (EXACT_DIV_EXPR,
					     TREE_OPERAND (bfr, 2),
					     bitsize_int (2)));
	  /* ... and offsetted by half of the vector if VEC_UNPACK_HI_EXPR.  */
	  if (def_code == (!BYTES_BIG_ENDIAN
			   ? VEC_UNPACK_HI_EXPR : VEC_UNPACK_LO_EXPR))
	    TREE_OPERAND (new_rhs, 2)
	      = size_binop (PLUS_EXPR, TREE_OPERAND (new_rhs, 2),
			    size_binop (EXACT_DIV_EXPR,
					TYPE_SIZE (TREE_TYPE (lhs)),
					bitsize_int (2)));
	  tree tem = make_ssa_name (TREE_TYPE (TREE_TYPE (lhs)));
	  gimple *new_stmt = gimple_build_assign (tem, new_rhs);
	  location_t loc = gimple_location (use_stmt);
	  gimple_set_location (new_stmt, loc);
	  gimple_set_vuse (new_stmt, vuse);
	  gimple_set_uid (new_stmt, gimple_uid (stmt));
	  gsi_insert_before (gsi, new_stmt, GSI_SAME_STMT);
	  /* Perform scalar promotion.  */
	  new_stmt = gimple_build_assign (gimple_assign_lhs (use_stmt),
					  NOP_EXPR, tem);
	  gimple_set_location (new_stmt, loc);
	  gimple_set_uid (new_stmt, gimple_uid (stmt));
	  gsi_insert_before (gsi, new_stmt, GSI_SAME_STMT);
	}
      else
	{
	  /* When the BIT_FIELD_REF is on the original load result
	     we can just wrap that.  */
	  tree new_rhs = fold_build3 (BIT_FIELD_REF, TREE_TYPE (bfr),
				      unshare_expr (load_rhs),
				      TREE_OPERAND (bfr, 1),
				      TREE_OPERAND (bfr, 2));
	  gimple *new_stmt = gimple_build_assign (gimple_assign_lhs (use_stmt),
						  new_rhs);
	  location_t loc = gimple_location (use_stmt);
	  gimple_set_location (new_stmt, loc);
	  gimple_set_vuse (new_stmt, vuse);
	  gimple_set_uid (new_stmt, gimple_uid (stmt));
	  gsi_insert_before (gsi, new_stmt, GSI_SAME_STMT);
	}
      gimple_stmt_iterator gsi2 = gsi_for_stmt (use_stmt);
      unlink_stmt_vdef (use_stmt);
      gsi_remove (&gsi2, true);
    }

  /* Finally get rid of the intermediate stmts.  */
  gimple *use_stmt;
  FOR_EACH_IMM_USE_STMT (use_stmt, iter, lhs)
    {
      if (is_gimple_debug (use_stmt))
	{
	  if (gimple_debug_bind_p (use_stmt))
	    {
	      gimple_debug_bind_reset_value (use_stmt);
	      update_stmt (use_stmt);
	    }
	  continue;
	}
      gimple_stmt_iterator gsi2 = gsi_for_stmt (use_stmt);
      unlink_stmt_vdef (use_stmt);
      release_defs (use_stmt);
      gsi_remove (&gsi2, true);
    }
  /* And the original load.  */
  release_defs (stmt);
  gsi_remove (gsi, true);
}


/* Primitive "lattice" function for gimple_simplify.  */

static tree
fwprop_ssa_val (tree name)
{
  /* First valueize NAME.  */
  if (TREE_CODE (name) == SSA_NAME
      && SSA_NAME_VERSION (name) < lattice.length ())
    {
      tree val = lattice[SSA_NAME_VERSION (name)];
      if (val)
	name = val;
    }
  /* We continue matching along SSA use-def edges for SSA names
     that are not single-use.  Currently there are no patterns
     that would cause any issues with that.  */
  return name;
}

/* Search for opportunities to free half of the lanes in the following pattern:

     v_in = {e0, e1, e2, e3}
     v_1 = VEC_PERM <v_in, v_in, {0, 2, 0, 2}>
     // v_1 = {e0, e2, e0, e2}
     v_2 = VEC_PERM <v_in, v_in, {1, 3, 1, 3}>
     // v_2 = {e1, e3, e1, e3}

     v_x = v_1 + v_2
     // v_x = {e0+e1, e2+e3, e0+e1, e2+e3}
     v_y = v_1 - v_2
     // v_y = {e0-e1, e2-e3, e0-e1, e2-e3}

     v_out = VEC_PERM <v_x, v_y, {0, 1, 6, 7}>
     // v_out = {e0+e1, e2+e3, e0-e1, e2-e3}

   The last statement could be simplified to:
     v_out' = VEC_PERM <v_x, v_y, {0, 1, 4, 5}>
     // v_out' = {e0+e1, e2+e3, e0-e1, e2-e3}

   Characteristic properties:
   - v_1 and v_2 are created from the same input vector v_in and introduce the
     lane duplication (in the selection operand) that we can eliminate.
   - v_x and v_y are results from lane-preserving operations that use v_1 and
     v_2 as inputs.
   - v_out is created by selecting from duplicated lanes.  */

static bool
recognise_vec_perm_simplify_seq (gassign *stmt, vec_perm_simplify_seq *seq)
{
  unsigned HOST_WIDE_INT nelts;

  gcc_checking_assert (stmt);
  gcc_checking_assert (gimple_assign_rhs_code (stmt) == VEC_PERM_EXPR);
  basic_block bb = gimple_bb (stmt);

  /* Decompose the final vec permute statement.  */
  tree v_x = gimple_assign_rhs1 (stmt);
  tree v_y = gimple_assign_rhs2 (stmt);
  tree sel = gimple_assign_rhs3 (stmt);

  if (TREE_CODE (sel) != VECTOR_CST
      || !VECTOR_CST_NELTS (sel).is_constant (&nelts)
      || TREE_CODE (v_x) != SSA_NAME
      || TREE_CODE (v_y) != SSA_NAME
      || !has_single_use (v_x)
      || !has_single_use (v_y))
    return false;

  /* Don't analyse sequences with many lanes.  */
  if (nelts > 4)
    return false;

  /* Lookup the definition of v_x and v_y.  */
  gassign *v_x_stmt = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (v_x));
  gassign *v_y_stmt = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (v_y));
  if (!v_x_stmt || gimple_bb (v_x_stmt) != bb
      || !v_y_stmt || gimple_bb (v_y_stmt) != bb)
    return false;

  /* Check the operations that define v_x and v_y.  */
  if (TREE_CODE_CLASS (gimple_assign_rhs_code (v_x_stmt)) != tcc_binary
      || TREE_CODE_CLASS (gimple_assign_rhs_code (v_y_stmt)) != tcc_binary)
    return false;

  tree v_x_1 = gimple_assign_rhs1 (v_x_stmt);
  tree v_x_2 = gimple_assign_rhs2 (v_x_stmt);
  tree v_y_1 = gimple_assign_rhs1 (v_y_stmt);
  tree v_y_2 = gimple_assign_rhs2 (v_y_stmt);

  if (v_x_stmt == v_y_stmt
      || TREE_CODE (v_x_1) != SSA_NAME
      || TREE_CODE (v_x_2) != SSA_NAME
      || num_imm_uses (v_x_1) != 2
      || num_imm_uses (v_x_2) != 2)
    return false;

  if (v_x_1 != v_y_1 || v_x_2 != v_y_2)
    {
      /* Allow operands of commutative operators to swap.  */
      if (commutative_tree_code (gimple_assign_rhs_code (v_x_stmt)))
	{
	  /* Keep v_x_1 the first operand for non-commutative operators.  */
	  std::swap (v_x_1, v_x_2);
	  if (v_x_1 != v_y_1 || v_x_2 != v_y_2)
	    return false;
	}
      else if (commutative_tree_code (gimple_assign_rhs_code (v_y_stmt)))
	{
	  if (v_x_1 != v_y_2 || v_x_2 != v_y_1)
	    return false;
	}
      else
	return false;
    }
  gassign *v_1_stmt = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (v_x_1));
  gassign *v_2_stmt = dyn_cast<gassign *> (SSA_NAME_DEF_STMT (v_x_2));
  if (!v_1_stmt || gimple_bb (v_1_stmt) != bb
      || !v_2_stmt || gimple_bb (v_2_stmt) != bb)
    return false;

  if (gimple_assign_rhs_code (v_1_stmt) != VEC_PERM_EXPR
      || gimple_assign_rhs_code (v_2_stmt) != VEC_PERM_EXPR)
    return false;

  /* Decompose initial VEC_PERM_EXPRs.  */
  tree v_in = gimple_assign_rhs1 (v_1_stmt);
  tree v_1_sel = gimple_assign_rhs3 (v_1_stmt);
  tree v_2_sel = gimple_assign_rhs3 (v_2_stmt);
  if (v_in != gimple_assign_rhs2 (v_1_stmt)
      || v_in != gimple_assign_rhs1 (v_2_stmt)
      || v_in != gimple_assign_rhs2 (v_2_stmt)
      || !types_compatible_p (TREE_TYPE (v_in),
			      TREE_TYPE (gimple_assign_lhs (stmt))))
    return false;

  unsigned HOST_WIDE_INT v_1_nelts, v_2_nelts;
  if (TREE_CODE (v_1_sel) != VECTOR_CST
      || !VECTOR_CST_NELTS (v_1_sel).is_constant (&v_1_nelts)
      || TREE_CODE (v_2_sel) != VECTOR_CST
      || !VECTOR_CST_NELTS (v_2_sel).is_constant (&v_2_nelts))
    return false;

  if (nelts != v_1_nelts || nelts != v_2_nelts)
    return false;

  /* Create the new selector.  */
  vec_perm_builder new_sel_perm (nelts, nelts, 1);
  auto_vec<bool> lanes (nelts);
  lanes.quick_grow_cleared (nelts);
  for (unsigned int i = 0; i < nelts; i++)
    {
      /* Extract the i-th value from the selector.  */
      unsigned int sel_cst = TREE_INT_CST_LOW (VECTOR_CST_ELT (sel, i));
      unsigned int lane = sel_cst % nelts;
      unsigned int offs = sel_cst / nelts;

      /* Check what's in the lane.  */
      unsigned int e_1 = TREE_INT_CST_LOW (VECTOR_CST_ELT (v_1_sel, lane));
      unsigned int e_2 = TREE_INT_CST_LOW (VECTOR_CST_ELT (v_2_sel, lane));

      /* Reuse previous lane (if any).  */
      unsigned int l = 0;
      for (; l < lane; l++)
	{
	  if ((TREE_INT_CST_LOW (VECTOR_CST_ELT (v_1_sel, l)) == e_1)
	      && (TREE_INT_CST_LOW (VECTOR_CST_ELT (v_2_sel, l)) == e_2))
	    break;
	}

      /* Add to narrowed selector.  */
      new_sel_perm.quick_push (l + offs * nelts);

      /* Mark lane as used.  */
      lanes[l] = true;
    }

  /* Count how many lanes are need.  */
  unsigned int cnt = 0;
  for (unsigned int i = 0; i < nelts; i++)
    cnt += lanes[i];

  /* If more than (nelts/2) lanes are needed, skip the sequence.  */
  if (cnt > nelts / 2)
    return false;

  /* Check if the resulting permutation is cheap.  */
  vec_perm_indices new_indices (new_sel_perm, 2, nelts);
  tree vectype = TREE_TYPE (gimple_assign_lhs (stmt));
  machine_mode vmode = TYPE_MODE (vectype);
  if (!can_vec_perm_const_p (vmode, vmode, new_indices, false))
    return false;

  *seq = XNEW (struct _vec_perm_simplify_seq);
  (*seq)->stmt = stmt;
  (*seq)->v_1_stmt = v_1_stmt;
  (*seq)->v_2_stmt = v_2_stmt;
  (*seq)->v_x_stmt = v_x_stmt;
  (*seq)->v_y_stmt = v_y_stmt;
  (*seq)->nelts = nelts;
  (*seq)->new_sel = vect_gen_perm_mask_checked (vectype, new_indices);

  if (dump_file)
    {
      fprintf (dump_file, "Found vec perm simplify sequence ending with:\n\t");
      print_gimple_stmt (dump_file, stmt, 0);

      if (dump_flags & TDF_DETAILS)
	{
	  fprintf (dump_file, "\tNarrowed vec_perm selector: ");
	  print_generic_expr (dump_file, (*seq)->new_sel);
	  fprintf (dump_file, "\n");
	}
    }

  return true;
}

/* Reduce the lane consumption of a simplifiable vec perm sequence.  */

static void
narrow_vec_perm_simplify_seq (const vec_perm_simplify_seq &seq)
{
  gassign *stmt = seq->stmt;
  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Updating VEC_PERM statement:\n");
      fprintf (dump_file, "Old stmt: ");
      print_gimple_stmt (dump_file, stmt, 0);
    }

  /* Update the last VEC_PERM statement.  */
  gimple_assign_set_rhs3 (stmt, seq->new_sel);
  update_stmt (stmt);

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "New stmt: ");
      print_gimple_stmt (dump_file, stmt, 0);
    }
}

/* Return true if the input vector of SEQ1 can be used by both input
   permutes of SEQ2, which are in the same BB: it must be defined before
   them and must not occur in an abnormal PHI.  */

static bool
vec_perm_simplify_seq_v_in_before_p (vec_perm_simplify_seq seq1,
				     vec_perm_simplify_seq seq2)
{
  tree v_in = gimple_assign_rhs1 (seq1->v_1_stmt);
  if (TREE_CODE (v_in) != SSA_NAME
      || SSA_NAME_OCCURS_IN_ABNORMAL_PHI (v_in))
    return false;

  gimple *def = SSA_NAME_DEF_STMT (v_in);
  return (gimple_bb (def) != gimple_bb (seq2->v_1_stmt)
	  || gimple_code (def) == GIMPLE_PHI
	  || (gimple_uid (def) < gimple_uid (seq2->v_1_stmt)
	      && gimple_uid (def) < gimple_uid (seq2->v_2_stmt)));
}

/* Test if we can blend two simplifiable vec permute sequences.
   NEED_SWAP will be set, if sequences must be swapped for blending.  */

static bool
can_blend_vec_perm_simplify_seqs_p (vec_perm_simplify_seq seq1,
				    vec_perm_simplify_seq seq2,
				    bool *need_swap)
{
  unsigned int nelts = seq1->nelts;
  basic_block bb = gimple_bb (seq1->stmt);

  gcc_assert (gimple_bb (seq2->stmt) == bb);

  /* BBs and number of elements must be equal.  */
  if (gimple_bb (seq2->stmt) != bb || seq2->nelts != nelts)
    return false;

  /* We need vectors of the same type.  */
  if (TREE_TYPE (gimple_assign_lhs (seq1->stmt))
      != TREE_TYPE (gimple_assign_lhs (seq2->stmt)))
    return false;

  /* We require isomorphic operators.  */
  if (((gimple_assign_rhs_code (seq1->v_x_stmt)
	!= gimple_assign_rhs_code (seq2->v_x_stmt))
       || (gimple_assign_rhs_code (seq1->v_y_stmt)
	   != gimple_assign_rhs_code (seq2->v_y_stmt))))
    return false;

  /* We cannot have any dependencies between the sequences.

     For merging, we will reuse seq1->v_1_stmt and seq1->v_2_stmt.
     seq1's v_in is defined before these statements, but we need
     to check if seq2's v_in is defined before them as well.

     Further, we will reuse seq2->stmt.  We need to ensure that
     seq1->v_x_stmt and seq1->v_y_stmt are before it.

     All statements of both sequences are in the same BB; only v_in
     can be defined elsewhere.  */

  if (!vec_perm_simplify_seq_v_in_before_p (seq2, seq1)
      || (gimple_uid (seq1->v_x_stmt) > gimple_uid (seq2->stmt))
      || (gimple_uid (seq1->v_y_stmt) > gimple_uid (seq2->stmt)))
    {
      /* Let's try to see if we succeed when swapping the sequences.  */
      if (!vec_perm_simplify_seq_v_in_before_p (seq1, seq2)
	  || (gimple_uid (seq2->v_x_stmt) > gimple_uid (seq1->stmt))
	  || (gimple_uid (seq2->v_y_stmt) > gimple_uid (seq1->stmt)))
	return false;
      *need_swap = true;
    }
  else
    *need_swap = false;

  if (dump_file && (dump_flags & TDF_DETAILS))
    fprintf (dump_file, "Found vec perm simplify sequence pair.\n");

  return true;
}

/* Calculate the permutations for blending the two given vec permute
   sequences.  This may fail if the resulting permutation is not
   supported.  */

static bool
calc_perm_vec_perm_simplify_seqs (vec_perm_simplify_seq seq1,
				  vec_perm_simplify_seq seq2,
				  vec_perm_indices *seq2_stmt_indices,
				  vec_perm_indices *seq1_v_1_stmt_indices,
				  vec_perm_indices *seq1_v_2_stmt_indices)
{
  unsigned int i;
  unsigned int nelts = seq1->nelts;
  auto_vec<unsigned int> lane_assignment;
  lane_assignment.create (nelts);

  /* Mark all lanes as free.  */
  lane_assignment.quick_grow_cleared (nelts);

  /* Allocate lanes for seq1.  */
  for (i = 0; i < nelts; i++)
    {
      unsigned int l = TREE_INT_CST_LOW (VECTOR_CST_ELT (seq1->new_sel, i));
      l %= nelts;
      lane_assignment[l] = 1;
    }

  /* Allocate lanes for seq2 and calculate selector for seq2->stmt.  */
  vec_perm_builder seq2_stmt_sel_perm (nelts, nelts, 1);
  for (i = 0; i < nelts; i++)
    {
      unsigned int sel = TREE_INT_CST_LOW (VECTOR_CST_ELT (seq2->new_sel, i));
      unsigned int lane = sel % nelts;
      unsigned int offs = sel / nelts;
      unsigned int new_sel;

      /* Check if we already allocated the lane for seq2.  */
      unsigned int j = 0;
      for (; j < i; j++)
	{
	  unsigned int sel_old;
	  sel_old = TREE_INT_CST_LOW (VECTOR_CST_ELT (seq2->new_sel, j));
	  unsigned int lane_old = sel_old % nelts;
	  if (lane == lane_old)
	    {
	      new_sel = seq2_stmt_sel_perm[j].to_constant ();
	      new_sel = (new_sel % nelts) + offs * nelts;
	      break;
	    }
	}

      /* If the lane is not allocated, we need to do that now.  */
      if (j == i)
	{
	  unsigned int l_orig = lane;
	  while (lane_assignment[lane] != 0)
	    {
	      lane = (lane + 1) % nelts;

	      /* This should not happen if both sequences utilize no more than
		 half of the lanes.  Test anyway to guarantee termination.  */
	      if (lane == l_orig)
		return false;
	    }

	  /* Allocate lane.  */
	  lane_assignment[lane] = 2 + l_orig;
	  new_sel = lane + offs * nelts;
	}

      seq2_stmt_sel_perm.quick_push (new_sel);
    }

  /* Check if the resulting permutation is cheap.  */
  seq2_stmt_indices->new_vector (seq2_stmt_sel_perm, 2, nelts);
  tree vectype = TREE_TYPE (gimple_assign_lhs (seq2->stmt));
  machine_mode vmode = TYPE_MODE (vectype);
  if (!can_vec_perm_const_p (vmode, vmode, *seq2_stmt_indices, false))
    return false;

  /* Calculate selectors for seq1->v_1_stmt and seq1->v_2_stmt.  */
  vec_perm_builder seq1_v_1_stmt_sel_perm (nelts, nelts, 1);
  vec_perm_builder seq1_v_2_stmt_sel_perm (nelts, nelts, 1);
  for (i = 0; i < nelts; i++)
    {
      bool use_seq1 = lane_assignment[i] < 2;
      unsigned int l1, l2;

      if (use_seq1)
	{
	  /* Just reuse the selector indices.  */
	  tree s1 = gimple_assign_rhs3 (seq1->v_1_stmt);
	  tree s2 = gimple_assign_rhs3 (seq1->v_2_stmt);
	  l1 = TREE_INT_CST_LOW (VECTOR_CST_ELT (s1, i));
	  l2 = TREE_INT_CST_LOW (VECTOR_CST_ELT (s2, i));
	}
      else
	{
	  /* We moved the lanes for seq2, so we need to adjust for that.  */
	  tree s1 = gimple_assign_rhs3 (seq2->v_1_stmt);
	  tree s2 = gimple_assign_rhs3 (seq2->v_2_stmt);
	  l1 = TREE_INT_CST_LOW (VECTOR_CST_ELT (s1, lane_assignment[i] - 2));
	  l2 = TREE_INT_CST_LOW (VECTOR_CST_ELT (s2, lane_assignment[i] - 2));
	}

      l1 %= nelts;
      l2 %= nelts;
      seq1_v_1_stmt_sel_perm.quick_push (l1 + (use_seq1 ? 0 : nelts));
      seq1_v_2_stmt_sel_perm.quick_push (l2 + (use_seq1 ? 0 : nelts));
    }

  seq1_v_1_stmt_indices->new_vector (seq1_v_1_stmt_sel_perm, 2, nelts);
  vectype = TREE_TYPE (gimple_assign_lhs (seq1->v_1_stmt));
  vmode = TYPE_MODE (vectype);
  if (!can_vec_perm_const_p (vmode, vmode, *seq1_v_1_stmt_indices, false))
    return false;

  seq1_v_2_stmt_indices->new_vector (seq1_v_2_stmt_sel_perm, 2, nelts);
  vectype = TREE_TYPE (gimple_assign_lhs (seq1->v_2_stmt));
  vmode = TYPE_MODE (vectype);
  if (!can_vec_perm_const_p (vmode, vmode, *seq1_v_2_stmt_indices, false))
    return false;

  return true;
}

/* Blend the two given simplifiable vec permute sequences using the
   given permutations.  */

static void
blend_vec_perm_simplify_seqs (vec_perm_simplify_seq seq1,
			      vec_perm_simplify_seq seq2,
			      const vec_perm_indices &seq2_stmt_indices,
			      const vec_perm_indices &seq1_v_1_stmt_indices,
			      const vec_perm_indices &seq1_v_2_stmt_indices)
{
  /* We don't need to adjust seq1->stmt because its lanes consumption
     was already narrowed before entering this function.  */

  /* Adjust seq2->stmt: copy RHS1/RHS2 from seq1->stmt and set new sel.  */
  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Updating VEC_PERM statement:\n");
      fprintf (dump_file, "Old stmt: ");
      print_gimple_stmt (dump_file, seq2->stmt, 0);
    }

  gimple_assign_set_rhs1 (seq2->stmt, gimple_assign_rhs1 (seq1->stmt));
  gimple_assign_set_rhs2 (seq2->stmt, gimple_assign_rhs2 (seq1->stmt));
  tree vectype = TREE_TYPE (gimple_assign_lhs (seq2->stmt));
  tree sel = vect_gen_perm_mask_checked (vectype, seq2_stmt_indices);
  gimple_assign_set_rhs3 (seq2->stmt, sel);
  update_stmt (seq2->stmt);

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "New stmt: ");
      print_gimple_stmt (dump_file, seq2->stmt, 0);
    }

  /* Adjust seq1->v_1_stmt: copy RHS2 from seq2->v_1_stmt and set new sel.  */
  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Updating VEC_PERM statement:\n");
      fprintf (dump_file, "Old stmt: ");
      print_gimple_stmt (dump_file, seq1->v_1_stmt, 0);
    }

  gimple_assign_set_rhs2 (seq1->v_1_stmt, gimple_assign_rhs1 (seq2->v_1_stmt));
  vectype = TREE_TYPE (gimple_assign_lhs (seq1->v_1_stmt));
  sel = vect_gen_perm_mask_checked (vectype, seq1_v_1_stmt_indices);
  gimple_assign_set_rhs3 (seq1->v_1_stmt, sel);
  update_stmt (seq1->v_1_stmt);

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "New stmt: ");
      print_gimple_stmt (dump_file, seq1->v_1_stmt, 0);
    }

  /* Adjust seq1->v_2_stmt: copy RHS2 from seq2->v_2_stmt and set new sel.  */
  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "Updating VEC_PERM statement:\n");
      fprintf (dump_file, "Old stmt: ");
      print_gimple_stmt (dump_file, seq1->v_2_stmt, 0);
    }

  gimple_assign_set_rhs2 (seq1->v_2_stmt, gimple_assign_rhs1 (seq2->v_2_stmt));
  vectype = TREE_TYPE (gimple_assign_lhs (seq1->v_2_stmt));
  sel = vect_gen_perm_mask_checked (vectype, seq1_v_2_stmt_indices);
  gimple_assign_set_rhs3 (seq1->v_2_stmt, sel);
  update_stmt (seq1->v_2_stmt);

  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      fprintf (dump_file, "New stmt: ");
      print_gimple_stmt (dump_file, seq1->v_2_stmt, 0);
    }

  /* At this point, we have four unmodified seq2 stmts, which will be
     eliminated by DCE.  */

  if (dump_file)
    fprintf (dump_file, "Vec perm simplify sequences have been blended.\n\n");
}

/* Try to blend narrowed vec_perm_simplify_seqs pairwise.
   The provided list will be empty after this call.  */

static void
process_vec_perm_simplify_seq_list (vec<vec_perm_simplify_seq> *l)
{
  unsigned int i, j;
  vec_perm_simplify_seq seq1, seq2;

  if (l->is_empty ())
    return;

  if (dump_file && (dump_flags & TDF_DETAILS))
    fprintf (dump_file, "\nProcessing %u vec perm simplify sequences.\n",
	     l->length ());

  FOR_EACH_VEC_ELT (*l, i, seq1)
    {
      if (i + 1 < l->length ())
	{
	  FOR_EACH_VEC_ELT_FROM (*l, j, seq2, i + 1)
	    {
	      bool swap = false;
	      if (can_blend_vec_perm_simplify_seqs_p (seq1, seq2, &swap))
		{
		  vec_perm_indices seq2_stmt_indices;
		  vec_perm_indices seq1_v_1_stmt_indices;
		  vec_perm_indices seq1_v_2_stmt_indices;
		  if (calc_perm_vec_perm_simplify_seqs (swap ? seq2 : seq1,
							swap ? seq1 : seq2,
							&seq2_stmt_indices,
							&seq1_v_1_stmt_indices,
							&seq1_v_2_stmt_indices))
		    {
		      /* Narrow lane usage.  */
		      narrow_vec_perm_simplify_seq (seq1);
		      narrow_vec_perm_simplify_seq (seq2);

		      /* Blend sequences.  */
		      blend_vec_perm_simplify_seqs (swap ? seq2 : seq1,
						    swap ? seq1 : seq2,
						    seq2_stmt_indices,
						    seq1_v_1_stmt_indices,
						    seq1_v_2_stmt_indices);

		      /* We can use unordered_remove as we break the loop.  */
		      l->unordered_remove (j);
		      XDELETE (seq2);
		      break;
		    }
		}
	    }
	}

      /* We don't need to call l->remove for seq1.  */
      XDELETE (seq1);
    }

  l->truncate (0);
}

static void
append_vec_perm_simplify_seq_list (vec<vec_perm_simplify_seq> *l,
				   const vec_perm_simplify_seq &seq)
{
  /* If no space on list left, then process the list.  */
  if (!l->space (1))
      process_vec_perm_simplify_seq_list (l);

  l->quick_push (seq);
}

/* Main entry point for the forward propagation and statement combine
   optimizer.  */

namespace {

const pass_data pass_data_forwprop =
{
  GIMPLE_PASS, /* type */
  "forwprop", /* name */
  OPTGROUP_NONE, /* optinfo_flags */
  TV_TREE_FORWPROP, /* tv_id */
  ( PROP_cfg | PROP_ssa ), /* properties_required */
  0, /* properties_provided */
  0, /* properties_destroyed */
  0, /* todo_flags_start */
  0, /* todo_flags_finish */
};

class pass_forwprop : public gimple_opt_pass
{
public:
  pass_forwprop (gcc::context *ctxt)
    : gimple_opt_pass (pass_data_forwprop, ctxt), last_p (false)
  {}

  /* opt_pass methods: */
  opt_pass * clone () final override { return new pass_forwprop (m_ctxt); }
  void set_pass_param (unsigned int n, bool param) final override
    {
      switch (n)
	{
	  case 0:
	    m_full_walk = param;
	    break;
	  case 1:
	    last_p = param;
	    break;
	  default:
	  gcc_unreachable();
	}
    }
  bool gate (function *) final override { return flag_tree_forwprop; }
  unsigned int execute (function *) final override;

 private:
  /* Determines whether the pass instance should set PROP_last_full_fold.  */
  bool last_p;

  /* True if the aggregate props are doing a full walk or not.  */
  bool m_full_walk = false;
}; // class pass_forwprop

/* Attempt to make the BB block of __builtin_unreachable unreachable by changing
   the incoming jumps.  Return true if at least one jump was changed.  */

static bool
optimize_unreachable (basic_block bb)
{
  gimple_stmt_iterator gsi;
  gimple *stmt;
  edge_iterator ei;
  edge e;
  bool ret;

  ret = false;
  FOR_EACH_EDGE (e, ei, bb->preds)
    {
      gsi = gsi_last_bb (e->src);
      if (gsi_end_p (gsi))
	continue;

      stmt = gsi_stmt (gsi);
      if (gcond *cond_stmt = dyn_cast <gcond *> (stmt))
	{
	  /* If the condition is already true/false
	     ignore it. This can happen during copy prop of forwprop. */
	  if (gimple_cond_true_p (cond_stmt)
	      || gimple_cond_false_p (cond_stmt))
	    continue;
	  else if (e->flags & EDGE_TRUE_VALUE)
	    gimple_cond_make_false (cond_stmt);
	  else if (e->flags & EDGE_FALSE_VALUE)
	    gimple_cond_make_true (cond_stmt);
	  else
	    gcc_unreachable ();
	  update_stmt (cond_stmt);
	}
      else
	{
	  /* Todo: handle other cases.  e.g. switch.  */
	  continue;
	}

      ret = true;
    }

  return ret;
}

unsigned int
pass_forwprop::execute (function *fun)
{
  unsigned int todoflags = 0;
  /* Handle a full walk only when expensive optimizations are on.  */
  bool full_walk = m_full_walk && flag_expensive_optimizations;

  cfg_changed = false;
  if (last_p)
    fun->curr_properties |= PROP_last_full_fold;

  calculate_dominance_info (CDI_DOMINATORS);

  /* Combine stmts with the stmts defining their operands.  Do that
     in an order that guarantees visiting SSA defs before SSA uses.  */
  lattice.create (num_ssa_names);
  lattice.quick_grow_cleared (num_ssa_names);
  int *postorder = XNEWVEC (int, n_basic_blocks_for_fn (fun));
  int postorder_num = pre_and_rev_post_order_compute_fn (fun, NULL,
							 postorder, false);
  int *bb_to_rpo = XNEWVEC (int, last_basic_block_for_fn (fun));
  for (int i = 0; i < postorder_num; ++i)
    {
      bb_to_rpo[postorder[i]] = i;
      edge_iterator ei;
      edge e;
      FOR_EACH_EDGE (e, ei, BASIC_BLOCK_FOR_FN (fun, postorder[i])->succs)
	e->flags &= ~EDGE_EXECUTABLE;
    }
  single_succ_edge (BASIC_BLOCK_FOR_FN (fun, ENTRY_BLOCK))->flags
    |= EDGE_EXECUTABLE;
  auto_vec<gimple *, 4> to_fixup;
  auto_vec<gimple *, 32> to_remove;
  auto_vec<unsigned, 32> to_remove_defs;
  auto_vec<std::pair<int, int>, 10> edges_to_remove;
  auto_bitmap simple_dce_worklist;
  auto_bitmap need_ab_cleanup;
  to_purge = BITMAP_ALLOC (NULL);
  auto_vec<vec_perm_simplify_seq, 8> vec_perm_simplify_seq_list;
  for (int i = 0; i < postorder_num; ++i)
    {
      gimple_stmt_iterator gsi;
      basic_block bb = BASIC_BLOCK_FOR_FN (fun, postorder[i]);
      edge_iterator ei;
      edge e;

      /* Skip processing not executable blocks.  We could improve
	 single_use tracking by at least unlinking uses from unreachable
	 blocks but since blocks with uses are not processed in a
	 meaningful order this is probably not worth it.  */
      bool any = false;
      FOR_EACH_EDGE (e, ei, bb->preds)
	{
	  if ((e->flags & EDGE_EXECUTABLE)
	      /* We can handle backedges in natural loops correctly but
		 for irreducible regions we have to take all backedges
		 conservatively when we did not visit the source yet.  */
	      || (bb_to_rpo[e->src->index] > i
		  && !dominated_by_p (CDI_DOMINATORS, e->src, e->dest)))
	    {
	      any = true;
	      break;
	    }
	}
      if (!any)
	continue;

      /* Remove conditions that go directly to unreachable when this is the last forwprop.  */
      if (last_p
	  && !(flag_sanitize & SANITIZE_UNREACHABLE))
	{
	  gimple_stmt_iterator gsi;
	  gsi = gsi_start_nondebug_after_labels_bb (bb);
	  if (!gsi_end_p (gsi)
	      && gimple_call_builtin_p (*gsi, BUILT_IN_UNREACHABLE)
	      && optimize_unreachable (bb))
	    {
	      cfg_changed = true;
	      continue;
	    }
	}

      /* Fold PHI-form long-multiply carries and record degenerate
	 PHIs in the lattice.  Iterator advanced up front so a folded
	 PHI can be removed in-flight; a long-mul carry PHI is never
	 degenerate, so the two cases are disjoint.  */
      for (gphi_iterator si = gsi_start_phis (bb); !gsi_end_p (si);)
	{
	  gphi *phi = si.phi ();
	  gsi_next (&si);
	  tree res = gimple_phi_result (phi);
	  if (virtual_operand_p (res))
	    continue;
	  if (match_long_mul_phi (phi))
	    continue;

	  tree first = NULL_TREE;
	  bool all_same = true;
	  edge_iterator ei;
	  edge e;
	  FOR_EACH_EDGE (e, ei, bb->preds)
	    {
	      /* Ignore not executable forward edges.  */
	      if (!(e->flags & EDGE_EXECUTABLE))
		{
		  if (bb_to_rpo[e->src->index] < i)
		    continue;
		  /* Avoid equivalences from backedges - while we might
		     be able to make irreducible regions reducible and
		     thus turning a back into a forward edge we do not
		     want to deal with the intermediate SSA issues that
		     exposes.  */
		  all_same = false;
		}
	      tree use = PHI_ARG_DEF_FROM_EDGE (phi, e);
	      if (use == res)
		/* The PHI result can also appear on a backedge, if so
		   we can ignore this case for the purpose of determining
		   the singular value.  */
		;
	      else if (! first)
		first = use;
	      else if (! operand_equal_p (first, use, 0))
		{
		  all_same = false;
		  break;
		}
	    }
	  if (all_same)
	    {
	      if (may_propagate_copy (res, first))
		to_remove_defs.safe_push (SSA_NAME_VERSION (res));
	      fwprop_set_lattice_val (res, first);
	    }
	}

      /* Apply forward propagation to all stmts in the basic-block.
	 Note we update GSI within the loop as necessary.  */
      unsigned int uid = 1;
      for (gsi = gsi_start_bb (bb); !gsi_end_p (gsi); )
	{
	  gimple *stmt = gsi_stmt (gsi);
	  tree lhs, rhs;
	  enum tree_code code;

	  if (is_gimple_debug (stmt))
	    {
	      gsi_next (&gsi);
	      continue;
	    }

	  gimple_set_uid (stmt, uid++);

	  gassign *assign = dyn_cast<gassign *> (stmt);
	  if (!assign)
	    {
	      process_vec_perm_simplify_seq_list (&vec_perm_simplify_seq_list);
	      gsi_next (&gsi);
	      continue;
	    }

	  lhs = gimple_assign_lhs (assign);
	  rhs = gimple_assign_rhs1 (assign);
	  code = gimple_assign_rhs_code (assign);

	  if (TREE_CODE (lhs) != SSA_NAME
	      || has_zero_uses (lhs))
	    {
	      process_vec_perm_simplify_seq_list (&vec_perm_simplify_seq_list);
	      gsi_next (&gsi);
	      continue;
	    }

	  /* If this statement sets an SSA_NAME to an address,
	     try to propagate the address into the uses of the SSA_NAME.  */
	  if ((code == ADDR_EXPR
	       /* Handle pointer conversions on invariant addresses
		  as well, as this is valid gimple.  */
	       || (CONVERT_EXPR_CODE_P (code)
		   && TREE_CODE (rhs) == ADDR_EXPR
		   && POINTER_TYPE_P (TREE_TYPE (lhs))))
	      && TREE_CODE (TREE_OPERAND (rhs, 0)) != TARGET_MEM_REF)
	    {
	      tree base = get_base_address (TREE_OPERAND (rhs, 0));
	      if ((!base
		   || !DECL_P (base)
		   || decl_address_invariant_p (base))
		  && !stmt_references_abnormal_ssa_name (stmt)
		  && forward_propagate_addr_expr (lhs, rhs, true))
		{
		  fwprop_invalidate_lattice (gimple_get_lhs (stmt));
		  release_defs (stmt);
		  gsi_remove (&gsi, true);
		}
	      else
		gsi_next (&gsi);
	    }
	  else if (code == POINTER_PLUS_EXPR)
	    {
	      tree off = gimple_assign_rhs2 (stmt);
	      if (TREE_CODE (off) == INTEGER_CST
		  && can_propagate_from (stmt)
		  && !simple_iv_increment_p (stmt)
		  /* ???  Better adjust the interface to that function
		     instead of building new trees here.  */
		  && forward_propagate_addr_expr
		       (lhs,
			build1_loc (gimple_location (stmt),
				    ADDR_EXPR, TREE_TYPE (rhs),
				    fold_build2 (MEM_REF,
						 TREE_TYPE (TREE_TYPE (rhs)),
						 rhs,
						 fold_convert (ptr_type_node,
							       off))), true))
		{
		  fwprop_invalidate_lattice (gimple_get_lhs (stmt));
		  release_defs (stmt);
		  gsi_remove (&gsi, true);
		}
	      else if (is_gimple_min_invariant (rhs))
		{
		  /* Make sure to fold &a[0] + off_1 here.  */
		  fold_stmt_inplace (&gsi);
		  update_stmt (stmt);
		  if (gimple_assign_rhs_code (stmt) == POINTER_PLUS_EXPR)
		    gsi_next (&gsi);
		}
	      else
		gsi_next (&gsi);
	    }
	  else if (TREE_CODE (TREE_TYPE (lhs)) == COMPLEX_TYPE
		   && gimple_assign_load_p (stmt)
		   && !gimple_has_volatile_ops (stmt)
		   && TREE_CODE (rhs) != TARGET_MEM_REF
		   && TREE_CODE (rhs) != BIT_FIELD_REF
		   && !stmt_can_throw_internal (fun, stmt))
	    {
	      /* Rewrite loads used only in real/imagpart extractions to
	         component-wise loads.  */
	      use_operand_p use_p;
	      imm_use_iterator iter;
	      tree vuse = gimple_vuse (stmt);
	      bool rewrite = true;
	      FOR_EACH_IMM_USE_FAST (use_p, iter, lhs)
		{
		  gimple *use_stmt = USE_STMT (use_p);
		  if (is_gimple_debug (use_stmt))
		    continue;
		  if (!is_gimple_assign (use_stmt)
		      || (gimple_assign_rhs_code (use_stmt) != REALPART_EXPR
			  && gimple_assign_rhs_code (use_stmt) != IMAGPART_EXPR)
		      || TREE_OPERAND (gimple_assign_rhs1 (use_stmt), 0) != lhs
		      /* We are moving the def, so avoid abnormals.  */
		      || SSA_NAME_OCCURS_IN_ABNORMAL_PHI
			   (gimple_assign_lhs (use_stmt)))
		    {
		      rewrite = false;
		      break;
		    }
		}
	      if (rewrite)
		{
		  gimple *use_stmt;
		  FOR_EACH_IMM_USE_STMT (use_stmt, iter, lhs)
		    {
		      if (is_gimple_debug (use_stmt))
			{
			  if (gimple_debug_bind_p (use_stmt))
			    {
			      gimple_debug_bind_reset_value (use_stmt);
			      update_stmt (use_stmt);
			    }
			  continue;
			}

		      tree new_rhs = build1 (gimple_assign_rhs_code (use_stmt),
					     TREE_TYPE (TREE_TYPE (rhs)),
					     unshare_expr (rhs));
		      gimple *new_stmt
			= gimple_build_assign (gimple_assign_lhs (use_stmt),
					       new_rhs);

		      location_t loc = gimple_location (use_stmt);
		      gimple_set_location (new_stmt, loc);
		      gimple_set_vuse (new_stmt, vuse);
		      gimple_stmt_iterator gsi2 = gsi_for_stmt (use_stmt);
		      unlink_stmt_vdef (use_stmt);
		      gsi_remove (&gsi2, true);

		      gsi_insert_before (&gsi, new_stmt, GSI_SAME_STMT);
		    }

		  release_defs (stmt);
		  gsi_remove (&gsi, true);
		}
	      else
		gsi_next (&gsi);
	    }
	  else if (TREE_CODE (TREE_TYPE (lhs)) == VECTOR_TYPE
		   && (TYPE_MODE (TREE_TYPE (lhs)) == BLKmode
		       /* After vector lowering rewrite all loads, but
			  initially do not since this conflicts with
			  vector CONSTRUCTOR to shuffle optimization.  */
		       || (fun->curr_properties & PROP_gimple_lvec))
		   && gimple_assign_load_p (stmt)
		   && !gimple_has_volatile_ops (stmt)
		   && !stmt_can_throw_internal (fun, stmt)
		   && (!VAR_P (rhs) || !DECL_HARD_REGISTER (rhs)))
	    optimize_vector_load (&gsi);

	  else if (code == COMPLEX_EXPR)
	    {
	      /* Rewrite stores of a single-use complex build expression
	         to component-wise stores.  */
	      use_operand_p use_p;
	      gimple *use_stmt, *def1, *def2;
	      tree rhs2;
	      gassign *assign;
	      if (single_imm_use (lhs, &use_p, &use_stmt)
		  && gimple_store_p (use_stmt)
		  && !gimple_has_volatile_ops (use_stmt)
		  && (assign = dyn_cast<gassign *> (use_stmt))
		  && (TREE_CODE (TREE_TYPE (gimple_assign_lhs (assign)))
		      == COMPLEX_TYPE)
		  && (TREE_CODE (gimple_assign_lhs (assign))
		      != TARGET_MEM_REF))
		{
		  tree use_lhs = gimple_assign_lhs (assign);
		  if (auto_var_p (use_lhs))
		    DECL_NOT_GIMPLE_REG_P (use_lhs) = 1;
		  tree new_lhs = build1 (REALPART_EXPR,
					 TREE_TYPE (TREE_TYPE (use_lhs)),
					 unshare_expr (use_lhs));
		  gimple *new_stmt = gimple_build_assign (new_lhs, rhs);
		  location_t loc = gimple_location (use_stmt);
		  gimple_set_location (new_stmt, loc);
		  gimple_set_vuse (new_stmt, gimple_vuse (use_stmt));
		  gimple_set_vdef (new_stmt, make_ssa_name (gimple_vop (fun)));
		  SSA_NAME_DEF_STMT (gimple_vdef (new_stmt)) = new_stmt;
		  gimple_set_vuse (use_stmt, gimple_vdef (new_stmt));
		  gimple_stmt_iterator gsi2 = gsi_for_stmt (use_stmt);
		  gsi_insert_before (&gsi2, new_stmt, GSI_SAME_STMT);

		  new_lhs = build1 (IMAGPART_EXPR,
				    TREE_TYPE (TREE_TYPE (use_lhs)),
				    unshare_expr (use_lhs));
		  gimple_assign_set_lhs (assign, new_lhs);
		  gimple_assign_set_rhs1 (assign, gimple_assign_rhs2 (stmt));
		  update_stmt (use_stmt);

		  release_defs (stmt);
		  gsi_remove (&gsi, true);
		}
	      /* Rewrite a component-wise load of a complex to a complex
		 load if the components are not used separately.  */
	      else if (TREE_CODE (rhs) == SSA_NAME
		       && has_single_use (rhs)
		       && ((rhs2 = gimple_assign_rhs2 (stmt)), true)
		       && TREE_CODE (rhs2) == SSA_NAME
		       && has_single_use (rhs2)
		       && (def1 = SSA_NAME_DEF_STMT (rhs),
			   gimple_assign_load_p (def1))
		       && (def2 = SSA_NAME_DEF_STMT (rhs2),
			   gimple_assign_load_p (def2))
		       && (gimple_vuse (def1) == gimple_vuse (def2))
		       && !gimple_has_volatile_ops (def1)
		       && !gimple_has_volatile_ops (def2)
		       && !stmt_can_throw_internal (fun, def1)
		       && !stmt_can_throw_internal (fun, def2)
		       && gimple_assign_rhs_code (def1) == REALPART_EXPR
		       && gimple_assign_rhs_code (def2) == IMAGPART_EXPR
		       && operand_equal_p (TREE_OPERAND (gimple_assign_rhs1
								 (def1), 0),
					   TREE_OPERAND (gimple_assign_rhs1
								 (def2), 0)))
		{
		  tree cl = TREE_OPERAND (gimple_assign_rhs1 (def1), 0);
		  gimple_assign_set_rhs_from_tree (&gsi, unshare_expr (cl));
		  gcc_assert (gsi_stmt (gsi) == stmt);
		  gimple_set_vuse (stmt, gimple_vuse (def1));
		  gimple_set_modified (stmt, true);
		  gimple_stmt_iterator gsi2 = gsi_for_stmt (def1);
		  gsi_remove (&gsi, false);
		  gsi_insert_after (&gsi2, stmt, GSI_SAME_STMT);
		}
	      else
		gsi_next (&gsi);
	    }
	  else if (code == CONSTRUCTOR
		   && VECTOR_TYPE_P (TREE_TYPE (rhs))
		   && TYPE_MODE (TREE_TYPE (rhs)) == BLKmode
		   && CONSTRUCTOR_NELTS (rhs) > 0
		   && (!VECTOR_TYPE_P (TREE_TYPE (CONSTRUCTOR_ELT (rhs, 0)->value))
		       || (TYPE_MODE (TREE_TYPE (CONSTRUCTOR_ELT (rhs, 0)->value))
			   != BLKmode)))
	    {
	      /* Rewrite stores of a single-use vector constructors
	         to component-wise stores if the mode isn't supported.  */
	      use_operand_p use_p;
	      gimple *use_stmt;
	      if (single_imm_use (lhs, &use_p, &use_stmt)
		  && gimple_store_p (use_stmt)
		  && !gimple_has_volatile_ops (use_stmt)
		  && !stmt_can_throw_internal (fun, use_stmt)
		  && is_gimple_assign (use_stmt))
		{
		  tree elt_t = TREE_TYPE (CONSTRUCTOR_ELT (rhs, 0)->value);
		  unsigned HOST_WIDE_INT elt_w
		    = tree_to_uhwi (TYPE_SIZE (elt_t));
		  unsigned HOST_WIDE_INT n
		    = tree_to_uhwi (TYPE_SIZE (TREE_TYPE (rhs)));
		  tree use_lhs = gimple_assign_lhs (use_stmt);
		  if (auto_var_p (use_lhs))
		    DECL_NOT_GIMPLE_REG_P (use_lhs) = 1;
		  else if (TREE_CODE (use_lhs) == TARGET_MEM_REF)
		    {
		      gimple_stmt_iterator gsi2 = gsi_for_stmt (use_stmt);
		      use_lhs = prepare_target_mem_ref_lvalue (use_lhs, &gsi2);
		    }
		  for (unsigned HOST_WIDE_INT bi = 0; bi < n; bi += elt_w)
		    {
		      unsigned HOST_WIDE_INT ci = bi / elt_w;
		      tree new_rhs;
		      if (ci < CONSTRUCTOR_NELTS (rhs))
			new_rhs = CONSTRUCTOR_ELT (rhs, ci)->value;
		      else
			new_rhs = build_zero_cst (elt_t);
		      tree new_lhs = build3 (BIT_FIELD_REF,
					     elt_t,
					     unshare_expr (use_lhs),
					     bitsize_int (elt_w),
					     bitsize_int (bi));
		      gimple *new_stmt = gimple_build_assign (new_lhs, new_rhs);
		      location_t loc = gimple_location (use_stmt);
		      gimple_set_location (new_stmt, loc);
		      gimple_set_vuse (new_stmt, gimple_vuse (use_stmt));
		      gimple_set_vdef (new_stmt,
				       make_ssa_name (gimple_vop (fun)));
		      SSA_NAME_DEF_STMT (gimple_vdef (new_stmt)) = new_stmt;
		      gimple_set_vuse (use_stmt, gimple_vdef (new_stmt));
		      gimple_stmt_iterator gsi2 = gsi_for_stmt (use_stmt);
		      gsi_insert_before (&gsi2, new_stmt, GSI_SAME_STMT);
		    }
		  gimple_stmt_iterator gsi2 = gsi_for_stmt (use_stmt);
		  unlink_stmt_vdef (use_stmt);
		  release_defs (use_stmt);
		  gsi_remove (&gsi2, true);
		  release_defs (stmt);
		  gsi_remove (&gsi, true);
		}
	      else
		gsi_next (&gsi);
	    }
	  else if (code == VEC_PERM_EXPR)
	    {
	      /* Find vectorized sequences, where we can reduce the lane
		 utilization.  The narrowing will be donw later and only
		 if we find a pair of sequences that can be blended.  */
	      gassign *assign = dyn_cast <gassign *> (stmt);
	      vec_perm_simplify_seq seq;
	      if (recognise_vec_perm_simplify_seq (assign, &seq))
		append_vec_perm_simplify_seq_list (&vec_perm_simplify_seq_list,
						   seq);

	      gsi_next (&gsi);
	  }
	  else
	    gsi_next (&gsi);
	}

      process_vec_perm_simplify_seq_list (&vec_perm_simplify_seq_list);

      /* Combine stmts with the stmts defining their operands.
	 Note we update GSI within the loop as necessary.  */
      for (gsi = gsi_start_bb (bb); !gsi_end_p (gsi); gsi_next (&gsi))
	{
	  gimple *stmt = gsi_stmt (gsi);

	  /* Mark stmt as potentially needing revisiting.  */
	  gimple_set_plf (stmt, GF_PLF_1, false);

	  bool can_make_abnormal_goto = (is_gimple_call (stmt)
					 && stmt_can_make_abnormal_goto (stmt));

	  /* Substitute from our lattice.  We need to do so only once.  */
	  bool substituted_p = false;
	  use_operand_p usep;
	  ssa_op_iter iter;
	  FOR_EACH_SSA_USE_OPERAND (usep, stmt, iter, SSA_OP_USE)
	    {
	      tree use = USE_FROM_PTR (usep);
	      tree val = fwprop_ssa_val (use);
	      if (val && val != use)
		{
		  if (!is_gimple_debug (stmt))
		    bitmap_set_bit (simple_dce_worklist, SSA_NAME_VERSION (use));
		  if (may_propagate_copy (use, val))
		    {
		      propagate_value (usep, val);
		      substituted_p = true;
		    }
		}
	    }
	  if (substituted_p)
	    update_stmt (stmt);
	  auto assign = dyn_cast<gassign *> (stmt);
	  if (substituted_p
	      && assign
	      && gimple_assign_rhs_code (assign) == ADDR_EXPR)
	    recompute_tree_invariant_for_addr_expr
	      (gimple_assign_rhs1 (assign));
	  if (substituted_p
	      && can_make_abnormal_goto
	      && !stmt_can_make_abnormal_goto (stmt))
	    bitmap_set_bit (need_ab_cleanup, bb->index);

	  bool changed;
	  do
	    {
	      gimple *orig_stmt = stmt = gsi_stmt (gsi);
	      bool was_call = is_gimple_call (stmt);
	      bool was_noreturn = (was_call
				   && gimple_call_noreturn_p (stmt));
	      changed = false;

	      auto_vec<tree, 8> uses;
	      FOR_EACH_SSA_USE_OPERAND (usep, stmt, iter, SSA_OP_USE)
		if (uses.space (1))
		  uses.quick_push (USE_FROM_PTR (usep));

	      if (fold_stmt (&gsi, fwprop_ssa_val, simple_dce_worklist))
		{
		  changed = true;
		  /* There is no updating of the address
		     taken after the last forwprop so update
		     the addresses when a folding happened to a call.
		     The va_* builtins can remove taking of the address so
		     can the sincos->cexpi transformation.  See PR 39643 and PR 20983. */
		  if (was_call && last_p)
		    todoflags |= TODO_update_address_taken;
		  stmt = gsi_stmt (gsi);
		  /* Cleanup the CFG if we simplified a condition to
		     true or false.  */
		  if (gcond *cond = dyn_cast <gcond *> (stmt))
		    if (gimple_cond_true_p (cond)
			|| gimple_cond_false_p (cond))
		      cfg_changed = true;
		  /* Queue old uses for simple DCE if not debug statement.  */
		  if (!is_gimple_debug (stmt))
		    for (tree use : uses)
		      if (TREE_CODE (use) == SSA_NAME
			  && !SSA_NAME_IS_DEFAULT_DEF (use))
			bitmap_set_bit (simple_dce_worklist,
					SSA_NAME_VERSION (use));
		  update_stmt (stmt);
		}

	      switch (gimple_code (stmt))
		{
		case GIMPLE_ASSIGN:
		  {
		    tree rhs1 = gimple_assign_rhs1 (stmt);
		    enum tree_code code = gimple_assign_rhs_code (stmt);
		    if (gimple_clobber_p (stmt))
		      do_simple_agr_dse (as_a<gassign*>(stmt), full_walk);
		    else if (gimple_store_p (stmt))
		      {
			optimize_aggr_zeroprop (stmt, full_walk);
			if (gimple_assign_load_p (stmt))
			  optimize_agr_copyprop (stmt);
		      }
		    else if (TREE_CODE_CLASS (code) == tcc_comparison)
		      changed |= forward_propagate_into_comparison (&gsi);
		    else if ((code == PLUS_EXPR || code == BIT_IOR_EXPR))
		      {
			bool folded = match_long_mul (as_a <gassign *> (stmt));
			if (!folded)
			  folded = simplify_rotate (&gsi);
			changed |= folded;
		      }
		    else if (code == BIT_XOR_EXPR)
		      changed |= simplify_rotate (&gsi);
		    else if (code == VEC_PERM_EXPR)
		      changed |= simplify_permutation (&gsi);
		    else if (code == CONSTRUCTOR
			     && TREE_CODE (TREE_TYPE (rhs1)) == VECTOR_TYPE)
		      changed |= simplify_vector_constructor (&gsi);
		    else if (code == BIT_INSERT_EXPR)
		      changed |= simplify_bit_insert_chain (&gsi,
							   simple_dce_worklist);
		    else if (code == ARRAY_REF)
		      changed |= simplify_count_zeroes (&gsi);
		    else if (get_gimple_rhs_class (code) == GIMPLE_BINARY_RHS
			     && TREE_CODE (
				    gimple_assign_rhs2 (stmt)) == SSA_NAME
			     && has_single_use (gimple_assign_rhs2 (stmt))
			     && is_a<gphi*> (SSA_NAME_DEF_STMT (
						gimple_assign_rhs2 (stmt))))
		      changed |= simplify_phi_result_movdiv (stmt, code);
		    break;
		  }

		case GIMPLE_SWITCH:
		  changed |= simplify_gimple_switch (as_a <gswitch *> (stmt),
						     edges_to_remove,
						     simple_dce_worklist);
		  break;

		case GIMPLE_COND:
		  {
		    int did_something = forward_propagate_into_gimple_cond
							(as_a <gcond *> (stmt));
		    if (did_something == 2)
		      cfg_changed = true;
		    changed |= did_something != 0;
		    break;
		  }

		case GIMPLE_CALL:
		  {
		    tree callee = gimple_call_fndecl (stmt);
		    if (callee != NULL_TREE
			&& fndecl_built_in_p (callee, BUILT_IN_NORMAL))
		      changed |= simplify_builtin_call (&gsi, callee, full_walk);
		    break;
		  }

		default:;
		}

	      if (changed || substituted_p)
		{
		  substituted_p = false;
		  stmt = gsi_stmt (gsi);
		  if (maybe_clean_or_replace_eh_stmt (orig_stmt, stmt))
		    bitmap_set_bit (to_purge, bb->index);
		  if (!was_noreturn
		      && is_gimple_call (stmt) && gimple_call_noreturn_p (stmt))
		    to_fixup.safe_push (stmt);
		}
	      if (changed)
		{
		  /* If the stmt changed then re-visit it and the statements
		     inserted before it.  */
		  for (; !gsi_end_p (gsi); gsi_prev (&gsi))
		    if (gimple_plf (gsi_stmt (gsi), GF_PLF_1))
		      break;
		  if (gsi_end_p (gsi))
		    gsi = gsi_start_bb (bb);
		  else
		    gsi_next (&gsi);
		}
	    }
	  while (changed);

	  /* Stmt no longer needs to be revisited.  */
	  stmt = gsi_stmt (gsi);
	  gcc_checking_assert (!gimple_plf (stmt, GF_PLF_1));
	  gimple_set_plf (stmt, GF_PLF_1, true);

	  /* Fill up the lattice.  */
	  if (gimple_assign_single_p (stmt))
	    {
	      tree lhs = gimple_assign_lhs (stmt);
	      tree rhs = gimple_assign_rhs1 (stmt);
	      if (TREE_CODE (lhs) == SSA_NAME)
		{
		  tree val = lhs;
		  if (TREE_CODE (rhs) == SSA_NAME)
		    val = fwprop_ssa_val (rhs);
		  else if (is_gimple_min_invariant (rhs))
		    val = rhs;
		  /* If we can propagate the lattice-value mark the
		     stmt for removal.  */
		  if (val != lhs
		      && may_propagate_copy (lhs, val))
		    to_remove_defs.safe_push (SSA_NAME_VERSION (lhs));
		  fwprop_set_lattice_val (lhs, val);
		}
	    }
	  else if (gimple_nop_p (stmt))
	    to_remove.safe_push (stmt);
	}

      /* Substitute in destination PHI arguments.  */
      FOR_EACH_EDGE (e, ei, bb->succs)
	for (gphi_iterator gsi = gsi_start_phis (e->dest);
	     !gsi_end_p (gsi); gsi_next (&gsi))
	  {
	    gphi *phi = gsi.phi ();
	    use_operand_p use_p = PHI_ARG_DEF_PTR_FROM_EDGE (phi, e);
	    tree arg = USE_FROM_PTR (use_p);
	    if (TREE_CODE (arg) != SSA_NAME
		|| virtual_operand_p (arg))
	      continue;
	    tree val = fwprop_ssa_val (arg);
	    if (val != arg
		&& may_propagate_copy (arg, val, !(e->flags & EDGE_ABNORMAL)))
	      propagate_value (use_p, val);
	  }

      /* Mark outgoing executable edges.  */
      if (edge e = find_taken_edge (bb, NULL))
	{
	  e->flags |= EDGE_EXECUTABLE;
	  if (EDGE_COUNT (bb->succs) > 1)
	    cfg_changed = true;
	}
      else
	{
	  FOR_EACH_EDGE (e, ei, bb->succs)
	    e->flags |= EDGE_EXECUTABLE;
	}
    }
  free (postorder);
  free (bb_to_rpo);
  lattice.release ();

  /* First remove chains of stmts where we check no uses remain.  */
  simple_dce_from_worklist (simple_dce_worklist, to_purge);

  auto remove = [](gimple *stmt)
    {
      if (dump_file && (dump_flags & TDF_DETAILS))
	{
	  fprintf (dump_file, "Removing dead stmt ");
	  print_gimple_stmt (dump_file, stmt, 0);
	  fprintf (dump_file, "\n");
	}
      gimple_stmt_iterator gsi = gsi_for_stmt (stmt);
      if (gimple_code (stmt) == GIMPLE_PHI)
	remove_phi_node (&gsi, true);
      else
	{
	  unlink_stmt_vdef (stmt);
	  gsi_remove (&gsi, true);
	  release_defs (stmt);
	}
    };

  /* Then remove stmts we know we can remove even though we did not
     substitute in dead code regions, so uses can remain.  Do so in reverse
     order to make debug stmt creation possible.  */
  while (!to_remove_defs.is_empty())
    {
      tree def = ssa_name (to_remove_defs.pop ());
      /* For example remove_prop_source_from_use can remove stmts queued
	 for removal.  Deal with this gracefully.  */
      if (!def)
	continue;
      gimple *stmt = SSA_NAME_DEF_STMT (def);
      remove (stmt);
    }

  /* Wipe other queued stmts that do not have SSA defs.  */
  while (!to_remove.is_empty())
    {
      gimple *stmt = to_remove.pop ();
      remove (stmt);
    }

  /* Fixup stmts that became noreturn calls.  This may require splitting
     blocks and thus isn't possible during the walk.  Do this
     in reverse order so we don't inadvertently remove a stmt we want to
     fixup by visiting a dominating now noreturn call first.  */
  while (!to_fixup.is_empty ())
    {
      gimple *stmt = to_fixup.pop ();
      if (dump_file && dump_flags & TDF_DETAILS)
	{
	  fprintf (dump_file, "Fixing up noreturn call ");
	  print_gimple_stmt (dump_file, stmt, 0);
	  fprintf (dump_file, "\n");
	}
      cfg_changed |= fixup_noreturn_call (stmt);
    }

  cfg_changed |= gimple_purge_all_dead_eh_edges (to_purge);
  cfg_changed |= gimple_purge_all_dead_abnormal_call_edges (need_ab_cleanup);
  BITMAP_FREE (to_purge);

  /* Remove edges queued from switch stmt simplification.  */
  for (auto ep : edges_to_remove)
    {
      basic_block src = BASIC_BLOCK_FOR_FN (fun, ep.first);
      basic_block dest = BASIC_BLOCK_FOR_FN (fun, ep.second);
      edge e;
      if (src && dest && (e = find_edge (src, dest)))
	{
	  free_dominance_info (CDI_DOMINATORS);
	  remove_edge (e);
	  cfg_changed = true;
	}
    }

  if (get_range_query (fun) != get_global_range_query ())
    disable_ranger (fun);

  if (cfg_changed)
    todoflags |= TODO_cleanup_cfg;

  return todoflags;
}

} // anon namespace

gimple_opt_pass *
make_pass_forwprop (gcc::context *ctxt)
{
  return new pass_forwprop (ctxt);
}
