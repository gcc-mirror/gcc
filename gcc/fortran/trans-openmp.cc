/* OpenMP directive translation -- generate GCC trees from gfc_code.
   Copyright (C) 2005-2026 Free Software Foundation, Inc.
   Contributed by Jakub Jelinek <jakub@redhat.com>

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
#include "options.h"
#include "tree.h"
#include "gfortran.h"
#include "basic-block.h"
#include "tree-ssa.h"
#include "tree-ssa-loop-niter.h"  /* for simplify_replace_tree.  */
#include "function.h"
#include "gimple.h"
#include "gimple-expr.h"
#include "trans.h"
#include "stringpool.h"
#include "fold-const.h"
#include "gimplify.h"	/* For create_tmp_var_raw.  */
#include "trans-stmt.h"
#include "trans-types.h"
#include "trans-array.h"
#include "trans-const.h"
#include "trans-descriptor.h"
#include "arith.h"
#include "constructor.h"
#include "gomp-constants.h"
#include "omp-general.h"
#include "omp-low.h"
#include "memmodel.h"  /* For MEMMODEL_ enums.  */
#include "dependency.h"
#include "gimple-iterator.h" /* For gsi_iterator_update.  */
#include "gimplify-me.h"  /* For force_gimple_operand.  */

#undef GCC_DIAG_STYLE
#define GCC_DIAG_STYLE __gcc_tdiag__
#include "diagnostic-core.h"
#include "diagnostic.h"  /* For global_dc.  */
#undef GCC_DIAG_STYLE
#define GCC_DIAG_STYLE __gcc_gfc__
#include "attribs.h"
#include "function.h"

int ompws_flags;

/* True if OpenMP should regard this DECL as being a scalar which has Fortran's
   allocatable or pointer attribute.  */

bool
gfc_omp_is_allocatable_or_ptr (const_tree decl)
{
  return (DECL_P (decl)
	  && (GFC_DECL_GET_SCALAR_POINTER (decl)
	      || GFC_DECL_GET_SCALAR_ALLOCATABLE (decl)));
}

/* True if the argument is an optional argument; except that false is also
   returned for arguments with the value attribute (nonpointers) and for
   assumed-shape variables (decl is a local variable containing arg->data).
   Note that for 'procedure(), optional' the value false is used as that's
   always a pointer and no additional indirection is used.
   Note that pvoid_type_node is for 'type(c_ptr), value' (and c_funloc).  */

static bool
gfc_omp_is_optional_argument (const_tree decl)
{
  /* Note: VAR_DECL can occur with BIND(C) and array descriptors.  */
  return ((TREE_CODE (decl) == PARM_DECL || VAR_P (decl))
	  && DECL_LANG_SPECIFIC (decl)
	  && TREE_CODE (TREE_TYPE (decl)) == POINTER_TYPE
	  && !VOID_TYPE_P (TREE_TYPE (TREE_TYPE (decl)))
	  && TREE_CODE (TREE_TYPE (TREE_TYPE (decl))) != FUNCTION_TYPE
	  && GFC_DECL_OPTIONAL_ARGUMENT (decl));
}

/* Check whether this DECL belongs to a Fortran optional argument.
   With 'for_present_check' set to false, decls which are optional parameters
   themselves are returned as tree - or a NULL_TREE otherwise. Those decls are
   always pointers.  With 'for_present_check' set to true, the decl for checking
   whether an argument is present is returned; for arguments with value
   attribute this is the hidden argument and of BOOLEAN_TYPE.  If the decl is
   unrelated to optional arguments, NULL_TREE is returned.  */

tree
gfc_omp_check_optional_argument (tree decl, bool for_present_check)
{
  if (!for_present_check)
    return gfc_omp_is_optional_argument (decl) ? decl : NULL_TREE;

  if (!DECL_LANG_SPECIFIC (decl))
    return NULL_TREE;

  tree orig_decl = decl;

  /* For assumed-shape arrays, a local decl with arg->data is used.  */
  if (TREE_CODE (decl) != PARM_DECL
      && (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl))
	  || GFC_ARRAY_TYPE_P (TREE_TYPE (decl))))
    decl = GFC_DECL_SAVED_DESCRIPTOR (decl);

  /* Note: With BIND(C), array descriptors are converted to a VAR_DECL.  */
  if (decl == NULL_TREE
      || (TREE_CODE (decl) != PARM_DECL && TREE_CODE (decl) != VAR_DECL)
      || !DECL_LANG_SPECIFIC (decl)
      || !GFC_DECL_OPTIONAL_ARGUMENT (decl))
    return NULL_TREE;

   /* Scalars with VALUE attribute which are passed by value use a hidden
      argument to denote the present status.  They are passed as nonpointer type
      with one exception: 'type(c_ptr), value' as 'void*'.  */
   /* Cf. trans-expr.cc's gfc_conv_expr_present.  */
   if (TREE_CODE (TREE_TYPE (decl)) != POINTER_TYPE
       || VOID_TYPE_P (TREE_TYPE (TREE_TYPE (decl))))
    {
      char name[GFC_MAX_SYMBOL_LEN + 2];
      tree tree_name;

      name[0] = '.';
      strcpy (&name[1], IDENTIFIER_POINTER (DECL_NAME (decl)));
      tree_name = get_identifier (name);

      /* Walk function argument list to find the hidden arg.  */
      decl = DECL_ARGUMENTS (DECL_CONTEXT (decl));
      for ( ; decl != NULL_TREE; decl = TREE_CHAIN (decl))
	if (DECL_NAME (decl) == tree_name
	    && DECL_ARTIFICIAL (decl))
	  break;

      gcc_assert (decl);
      return decl;
    }

  return fold_build2_loc (input_location, NE_EXPR, boolean_type_node,
			  orig_decl, null_pointer_node);
}


/* Returns tree with NULL if it is not an array descriptor and with the tree to
   access the 'data' component otherwise.  With type_only = true, it returns the
   TREE_TYPE without creating a new tree.  */

tree
gfc_omp_array_data (tree decl, bool type_only)
{
  tree type = TREE_TYPE (decl);

  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);

  if (!GFC_DESCRIPTOR_TYPE_P (type))
    return NULL_TREE;

  if (type_only)
    return GFC_TYPE_ARRAY_DATAPTR_TYPE (type);

  if (POINTER_TYPE_P (TREE_TYPE (decl)))
    decl = build_fold_indirect_ref (decl);

  decl = gfc_conv_descriptor_data_get (decl);
  STRIP_NOPS (decl);
  return decl;
}

/* Returns true if DECL is an array for which the actual array data has to be
   privatized; the caller must ensure that DECL is an array descriptor,
   i.e. 'omp_array_data' returns true.  */

bool
gfc_omp_array_data_privatize (tree decl)
{
  tree type = TREE_TYPE (decl);

  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);

  gcc_assert (GFC_DESCRIPTOR_TYPE_P (type));

  return (GFC_TYPE_ARRAY_AKIND (type) != GFC_ARRAY_POINTER
	  && GFC_TYPE_ARRAY_AKIND (type) != GFC_ARRAY_POINTER_CONT);
}

/* Return the byte-size of the passed array descriptor. */

tree
gfc_omp_array_size (tree decl, gimple_seq *pre_p)
{
  stmtblock_t block;
  if (POINTER_TYPE_P (TREE_TYPE (decl)))
    decl = build_fold_indirect_ref (decl);
  tree type = TREE_TYPE (decl);
  gcc_assert (GFC_DESCRIPTOR_TYPE_P (type));
  bool allocatable = (GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_ALLOCATABLE
		      || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_POINTER
		      || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_POINTER_CONT);
  gfc_init_block (&block);
  tree size = gfc_full_array_size (&block, decl,
				   GFC_TYPE_ARRAY_RANK (TREE_TYPE (decl)));
  size = fold_convert (size_type_node, size);
  tree elemsz = gfc_get_element_type (TREE_TYPE (decl));
  if (TREE_CODE (elemsz) == ARRAY_TYPE && TYPE_STRING_FLAG (elemsz))
    elemsz = gfc_conv_descriptor_elem_len_get (decl);
  else
    elemsz = TYPE_SIZE_UNIT (elemsz);
  size = fold_build2 (MULT_EXPR, size_type_node, size, elemsz);
  if (!allocatable)
    gimplify_and_add (gfc_finish_block (&block), pre_p);
  else
    {
      tree var = create_tmp_var (size_type_node);
      gfc_add_expr_to_block (&block, build2 (MODIFY_EXPR, sizetype, var, size));
      tree tmp = fold_build2_loc (input_location, NE_EXPR, boolean_type_node,
				  gfc_conv_descriptor_data_get (decl),
				  null_pointer_node);
      tmp = build3_loc (input_location, COND_EXPR, void_type_node, tmp,
			gfc_finish_block (&block),
			build2 (MODIFY_EXPR, sizetype, var, size_zero_node));
      gimplify_and_add (tmp, pre_p);
      size = var;
    }
  return size;
}


/* True if OpenMP should privatize what this DECL points to rather
   than the DECL itself.  */

bool
gfc_omp_privatize_by_reference (const_tree decl)
{
  tree type = TREE_TYPE (decl);

  if (TREE_CODE (type) == REFERENCE_TYPE
      && (!DECL_ARTIFICIAL (decl) || TREE_CODE (decl) == PARM_DECL))
    return true;

  if (TREE_CODE (type) == POINTER_TYPE
      && gfc_omp_is_optional_argument (decl))
    return true;

  if (TREE_CODE (type) == POINTER_TYPE)
    {
      while (TREE_CODE (decl) == COMPONENT_REF)
	decl = TREE_OPERAND (decl, 1);

      /* Array POINTER/ALLOCATABLE have aggregate types, all user variables
	 that have POINTER_TYPE type and aren't scalar pointers, scalar
	 allocatables, Cray pointees or C pointers are supposed to be
	 privatized by reference.  So are associate names that point to
	 their selector.  */
      if (GFC_DECL_GET_SCALAR_POINTER (decl)
	  || GFC_DECL_GET_SCALAR_ALLOCATABLE (decl)
	  || GFC_DECL_CRAY_POINTEE (decl)
	  || VOID_TYPE_P (TREE_TYPE (TREE_TYPE (decl))))
	return false;

      if ((!DECL_ARTIFICIAL (decl) || GFC_DECL_ASSOCIATE_VAR_P (decl))
	  && TREE_CODE (TREE_TYPE (type)) != FUNCTION_TYPE)
	return true;

      /* Some arrays are expanded as DECL_ARTIFICIAL pointers
	 by the frontend.  */
      if (DECL_LANG_SPECIFIC (decl)
	  && GFC_DECL_SAVED_DESCRIPTOR (decl))
	return true;
    }

  return false;
}

/* OMP_CLAUSE_DEFAULT_UNSPECIFIED unless OpenMP sharing attribute
   of DECL is predetermined.  */

enum omp_clause_default_kind
gfc_omp_predetermined_sharing (tree decl)
{
  /* An associate name whose association occurs outside the construct is
     shared (OpenMP 5.2, 5.1.1).  */
  if (GFC_DECL_ASSOCIATE_VAR_P (decl))
    return OMP_CLAUSE_DEFAULT_SHARED;

  if (DECL_ARTIFICIAL (decl)
      && ! GFC_DECL_RESULT (decl)
      && ! (DECL_LANG_SPECIFIC (decl)
	    && GFC_DECL_SAVED_DESCRIPTOR (decl)))
    return OMP_CLAUSE_DEFAULT_SHARED;

  /* Cray pointees shouldn't be listed in any clauses and should be
     gimplified to dereference of the corresponding Cray pointer.
     Make them all private, so that they are emitted in the debug
     information.  */
  if (GFC_DECL_CRAY_POINTEE (decl))
    return OMP_CLAUSE_DEFAULT_PRIVATE;

  /* Assumed-size arrays are predetermined shared.  */
  if (TREE_CODE (decl) == PARM_DECL
      && GFC_ARRAY_TYPE_P (TREE_TYPE (decl))
      && GFC_TYPE_ARRAY_AKIND (TREE_TYPE (decl)) == GFC_ARRAY_UNKNOWN
      && GFC_TYPE_ARRAY_UBOUND (TREE_TYPE (decl),
				GFC_TYPE_ARRAY_RANK (TREE_TYPE (decl)) - 1)
	 == NULL)
    return OMP_CLAUSE_DEFAULT_SHARED;

  /* Dummy procedures aren't considered variables by OpenMP, thus are
     disallowed in OpenMP clauses.  They are represented as PARM_DECLs
     in the middle-end, so return OMP_CLAUSE_DEFAULT_FIRSTPRIVATE here
     to avoid complaining about their uses with default(none).  */
  if (TREE_CODE (decl) == PARM_DECL
      && TREE_CODE (TREE_TYPE (decl)) == POINTER_TYPE
      && TREE_CODE (TREE_TYPE (TREE_TYPE (decl))) == FUNCTION_TYPE)
    return OMP_CLAUSE_DEFAULT_FIRSTPRIVATE;

  /* COMMON and EQUIVALENCE decls are shared.  They
     are only referenced through DECL_VALUE_EXPR of the variables
     contained in them.  If those are privatized, they will not be
     gimplified to the COMMON or EQUIVALENCE decls.  */
  if (GFC_DECL_COMMON_OR_EQUIV (decl) && ! DECL_HAS_VALUE_EXPR_P (decl))
    return OMP_CLAUSE_DEFAULT_SHARED;

  if (GFC_DECL_RESULT (decl) && ! DECL_HAS_VALUE_EXPR_P (decl))
    return OMP_CLAUSE_DEFAULT_SHARED;

  /* These are either array or derived parameters, or vtables.
     In the former cases, the OpenMP standard doesn't consider them to be
     variables at all (they can't be redefined), but they can nevertheless appear
     in parallel/task regions and for default(none) purposes treat them as shared.
     For vtables likely the same handling is desirable.  */
  if (VAR_P (decl) && TREE_READONLY (decl)
      && (TREE_STATIC (decl) || DECL_EXTERNAL (decl)))
    return OMP_CLAUSE_DEFAULT_SHARED;

  return OMP_CLAUSE_DEFAULT_UNSPECIFIED;
}


/* OMP_CLAUSE_DEFAULTMAP_CATEGORY_UNSPECIFIED unless OpenMP mapping attribute
   of DECL is predetermined.  */

enum omp_clause_defaultmap_kind
gfc_omp_predetermined_mapping (tree decl)
{
  if (DECL_ARTIFICIAL (decl)
      && ! GFC_DECL_RESULT (decl)
      && ! GFC_DECL_ASSOCIATE_VAR_P (decl)
      && ! (DECL_LANG_SPECIFIC (decl)
	    && GFC_DECL_SAVED_DESCRIPTOR (decl)))
    return OMP_CLAUSE_DEFAULTMAP_TO;

  /* Dummy procedures aren't considered variables by OpenMP, thus are
     disallowed in OpenMP clauses.  They are represented as PARM_DECLs
     in the middle-end, so return OMP_CLAUSE_DEFAULTMAP_FIRSTPRIVATE here
     to avoid complaining about their uses with defaultmap(none).  */
  if (TREE_CODE (decl) == PARM_DECL
      && TREE_CODE (TREE_TYPE (decl)) == POINTER_TYPE
      && TREE_CODE (TREE_TYPE (TREE_TYPE (decl))) == FUNCTION_TYPE)
    return OMP_CLAUSE_DEFAULTMAP_FIRSTPRIVATE;

  /* These are either array or derived parameters, or vtables.  */
  if (VAR_P (decl) && TREE_READONLY (decl)
      && (TREE_STATIC (decl) || DECL_EXTERNAL (decl)))
    return OMP_CLAUSE_DEFAULTMAP_TO;

  return OMP_CLAUSE_DEFAULTMAP_CATEGORY_UNSPECIFIED;
}


/* Return decl that should be used when reporting DEFAULT(NONE)
   diagnostics.  */

tree
gfc_omp_report_decl (tree decl)
{
  if (DECL_ARTIFICIAL (decl)
      && DECL_LANG_SPECIFIC (decl)
      && GFC_DECL_SAVED_DESCRIPTOR (decl))
    return GFC_DECL_SAVED_DESCRIPTOR (decl);

  return decl;
}

/* Return true if TYPE has any allocatable components;
   if ptr_ok, the decl itself is permitted to have the POINTER attribute.
   if shallow_alloc_only, returns only true if any of the fields is an
   allocatable; called with true by gfc_omp_replace_alloc_by_to_mapping.  */

static bool
gfc_has_alloc_comps (tree type, tree decl, bool ptr_ok,
		     bool shallow_alloc_only=false)
{
  tree field, ftype;

  if (POINTER_TYPE_P (type))
    {
      if (GFC_DECL_GET_SCALAR_ALLOCATABLE (decl)
	  || (ptr_ok && GFC_DECL_GET_SCALAR_POINTER (decl)))
	type = TREE_TYPE (type);
      else if (GFC_DECL_GET_SCALAR_POINTER (decl))
	return false;
    }

  if (!ptr_ok
      && GFC_DESCRIPTOR_TYPE_P (type)
      && (GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_POINTER
	  || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_POINTER_CONT))
    return false;

  if (GFC_DESCRIPTOR_TYPE_P (type) || GFC_ARRAY_TYPE_P (type))
    type = gfc_get_element_type (type);

  if (TREE_CODE (type) != RECORD_TYPE)
    return false;

  for (field = TYPE_FIELDS (type); field; field = DECL_CHAIN (field))
    {
      ftype = TREE_TYPE (field);
      if (GFC_DECL_GET_SCALAR_ALLOCATABLE (field))
	return true;
      if (GFC_DESCRIPTOR_TYPE_P (ftype)
	  && GFC_TYPE_ARRAY_AKIND (ftype) == GFC_ARRAY_ALLOCATABLE)
	return true;
      if (!shallow_alloc_only
	  && gfc_has_alloc_comps (ftype, field, false))
	return true;
    }
  return false;
}

/* gfc_omp_replace_alloc_by_to_mapping is used with gfc_omp_deep_mapping... to
   handle the following:

   For map(alloc: dt), the array descriptors of allocatable components should
   be mapped as 'to'; this could be done by (A) adding 'map(to: dt%alloc_comp)'
   for each component (and avoiding to increment the reference count).
   Or (B) by just mapping all of 'dt' as 'to'.

   If 'dt' contains several allocatable components and not much other data,
   (A) is more efficient. If 'dt' contains a large const-size array, (A) will
   copy it to the device instead of only 'alloc'ating it.

   IMPLEMENTATION CHOICE: We do (A). It avoids the ref-count issue and it is
   expected that, for real-world code, derived types with allocatable
   components only have few other components and either no const-size arrays.
   This copying is done irrespectively whether the allocatables are allocated.

   If users wanted to save memory, they have to use 'map(alloc:dt%comp)' as
   also with 'map(alloc:dt)' all components get copied.

   For the copy to the device, only allocatable arrays are relevant as their
   the bounds are required; the pointer is set separately (GOMP_MAP_ATTACH)
   and the only setting required for scalars. However, when later copying out
   of the device, an unallocated allocatable must remain unallocated/NULL on
   the host; to achieve this we also must have it set to NULL on the device
   to avoid issues with uninitialized memory being copied back for the pointer
   address. If we could set the pointer to NULL, gfc_has_alloc_comps's
   shallow_alloc_only could be restricted to return true only for arrays.

   We only need to return true if there are allocatable-array components. */

static bool
gfc_omp_replace_alloc_by_to_mapping (tree type, tree decl, bool ptr_ok)
{
  return gfc_has_alloc_comps (type, decl, ptr_ok, true);
}


static bool
gfc_is_polymorphic_nonptr (tree type)
{
  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);
  return GFC_CLASS_TYPE_P (type);
}

/* If TYPE is a class container, return 'p', 'a' or 't' for a POINTER,
   ALLOCATABLE or other entity (cf. gfc_build_class_symbol), else 0.  */

static char
gfc_class_container_kind (tree type)
{
  tree name;
  const char *s;

  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);

  if (!GFC_CLASS_TYPE_P (type))
    return 0;

  name = TYPE_NAME (type);
  if (name && TREE_CODE (name) == TYPE_DECL)
    name = DECL_NAME (name);
  if (!name)
    return 0;

  s = IDENTIFIER_POINTER (name);
  return startswith (s, "__class_") ? s[strlen (s) - 1] : 0;
}

/* Return true if TYPE is unlimited polymorphic but not with pointer attribute;
   unlimited means also intrinsic types are handled and _len is used.  */

static bool
gfc_is_unlimited_polymorphic_nonptr (tree type)
{
  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);
  if (!GFC_CLASS_TYPE_P (type))
    return false;

  tree field = TYPE_FIELDS (type); /* _data */
  gcc_assert (field);
  field = DECL_CHAIN (field); /* _vptr */
  gcc_assert (field);
  field = DECL_CHAIN (field);
  if (!field)
    return false;
  gcc_assert (strcmp ("_len", IDENTIFIER_POINTER (DECL_NAME (field))) == 0);
  return true;
}

/* Return true if the DECL is for an allocatable array or scalar.  */

bool
gfc_omp_allocatable_p (tree decl)
{
  if (!DECL_P (decl))
    return false;

  if (GFC_DECL_GET_SCALAR_ALLOCATABLE (decl))
    return true;

  tree type = TREE_TYPE (decl);
  if (gfc_omp_privatize_by_reference (decl))
    type = TREE_TYPE (type);

  if (GFC_DESCRIPTOR_TYPE_P (type)
      && (GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_ALLOCATABLE
	  || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_ASSUMED_RANK_ALLOCATABLE))
    return true;

  if (gfc_class_container_kind (type) == 'a')
    return true;

  return false;
}


/* Return true if the DECL is for a pointer array or scalar.  */

bool
gfc_omp_pointer_p (tree decl)
{
  if (!DECL_P (decl))
    return false;

  if (GFC_DECL_GET_SCALAR_POINTER (decl))
    return true;

  tree type = TREE_TYPE (decl);
  if (gfc_omp_privatize_by_reference (decl))
    type = TREE_TYPE (type);

  if (GFC_DESCRIPTOR_TYPE_P (type)
      && (GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_POINTER
	  || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_POINTER_CONT
	  || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_ASSUMED_RANK_POINTER
	  || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_ASSUMED_RANK_POINTER_CONT))
    return true;

  if (gfc_class_container_kind (type) == 'p')
    return true;

  return false;
}


/* Return true if DECL in private clause needs
   OMP_CLAUSE_PRIVATE_OUTER_REF on the private clause.  */
bool
gfc_omp_private_outer_ref (tree decl)
{
  tree type = TREE_TYPE (decl);

  if (gfc_omp_privatize_by_reference (decl))
    type = TREE_TYPE (type);

  if (GFC_DESCRIPTOR_TYPE_P (type)
      && GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_ALLOCATABLE)
    return true;

  if (GFC_DECL_GET_SCALAR_ALLOCATABLE (decl))
    return true;

  if (gfc_has_alloc_comps (type, decl, false))
    return true;

  return false;
}

/* Return true if CLAUSE privatizes a decl that gfc_omp_private_outer_ref
   accepts, but without an outer reference: gimplify adds such a clause for
   an addressable decl local to a SIMD body, which the body itself
   initializes and finalizes.  */

static bool
gfc_omp_body_local_private_p (tree clause)
{
  return (OMP_CLAUSE_CODE (clause) == OMP_CLAUSE_PRIVATE
	  && !OMP_CLAUSE_PRIVATE_OUTER_REF (clause)
	  && gfc_omp_private_outer_ref (OMP_CLAUSE_DECL (clause)));
}

/* Callback for gfc_omp_unshare_expr.  */

static tree
gfc_omp_unshare_expr_r (tree *tp, int *walk_subtrees, void *)
{
  tree t = *tp;
  enum tree_code code = TREE_CODE (t);

  /* Stop at types, decls, constants like copy_tree_r.  */
  if (TREE_CODE_CLASS (code) == tcc_type
      || TREE_CODE_CLASS (code) == tcc_declaration
      || TREE_CODE_CLASS (code) == tcc_constant
      || code == BLOCK)
    *walk_subtrees = 0;
  else if (handled_component_p (t)
	   || TREE_CODE (t) == MEM_REF)
    {
      *tp = unshare_expr (t);
      *walk_subtrees = 0;
    }

  return NULL_TREE;
}

/* Unshare in expr anything that the FE which normally doesn't
   care much about tree sharing (because during gimplification
   everything is unshared) could cause problems with tree sharing
   at omp-low.cc time.  */

static tree
gfc_omp_unshare_expr (tree expr)
{
  walk_tree (&expr, gfc_omp_unshare_expr_r, NULL, NULL);
  return expr;
}

enum walk_alloc_comps
{
  WALK_ALLOC_COMPS_DTOR,
  WALK_ALLOC_COMPS_DEFAULT_CTOR,
  WALK_ALLOC_COMPS_COPY_CTOR
};

/* Handle allocatable components in OpenMP clauses.  */

static tree
gfc_walk_alloc_comps (tree decl, tree dest, tree var,
		      enum walk_alloc_comps kind)
{
  stmtblock_t block, tmpblock;
  tree type = TREE_TYPE (decl), then_b, tem, field;
  gfc_init_block (&block);

  if (GFC_ARRAY_TYPE_P (type) || GFC_DESCRIPTOR_TYPE_P (type))
    {
      if (GFC_DESCRIPTOR_TYPE_P (type))
	{
	  gfc_init_block (&tmpblock);
	  tem = gfc_full_array_size (&tmpblock, decl,
				     GFC_TYPE_ARRAY_RANK (type));
	  then_b = gfc_finish_block (&tmpblock);
	  gfc_add_expr_to_block (&block, gfc_omp_unshare_expr (then_b));
	  tem = gfc_omp_unshare_expr (tem);
	  tem = fold_build2_loc (input_location, MINUS_EXPR,
				 gfc_array_index_type, tem,
				 gfc_index_one_node);
	}
      else
	{
	  bool compute_nelts = false;
	  if (!TYPE_DOMAIN (type)
	      || TYPE_MAX_VALUE (TYPE_DOMAIN (type)) == NULL_TREE
	      || TYPE_MIN_VALUE (TYPE_DOMAIN (type)) == error_mark_node
	      || TYPE_MAX_VALUE (TYPE_DOMAIN (type)) == error_mark_node)
	    compute_nelts = true;
	  else if (VAR_P (TYPE_MAX_VALUE (TYPE_DOMAIN (type))))
	    {
	      tree a = DECL_ATTRIBUTES (TYPE_MAX_VALUE (TYPE_DOMAIN (type)));
	      if (lookup_attribute ("omp dummy var", a))
		compute_nelts = true;
	    }
	  if (compute_nelts)
	    {
	      tem = fold_build2 (EXACT_DIV_EXPR, sizetype,
				 TYPE_SIZE_UNIT (type),
				 TYPE_SIZE_UNIT (TREE_TYPE (type)));
	      tem = size_binop (MINUS_EXPR, tem, size_one_node);
	    }
	  else
	    tem = array_type_nelts_minus_one (type);
	  tem = fold_convert (gfc_array_index_type, tem);
	}

      tree nelems = gfc_evaluate_now (tem, &block);
      tree index = gfc_create_var (gfc_array_index_type, "S");

      gfc_init_block (&tmpblock);
      tem = gfc_conv_array_data (decl);
      tree declvar = build_fold_indirect_ref_loc (input_location, tem);
      tree declvref = gfc_build_array_ref (declvar, index, NULL);
      tree destvar, destvref = NULL_TREE;
      if (dest)
	{
	  tem = gfc_conv_array_data (dest);
	  destvar = build_fold_indirect_ref_loc (input_location, tem);
	  destvref = gfc_build_array_ref (destvar, index, NULL);
	}
      gfc_add_expr_to_block (&tmpblock,
			     gfc_walk_alloc_comps (declvref, destvref,
						   var, kind));

      gfc_loopinfo loop;
      gfc_init_loopinfo (&loop);
      loop.dimen = 1;
      loop.from[0] = gfc_index_zero_node;
      loop.loopvar[0] = index;
      loop.to[0] = nelems;
      gfc_trans_scalarizing_loops (&loop, &tmpblock);
      gfc_add_block_to_block (&block, &loop.pre);
      return gfc_finish_block (&block);
    }
  else if (GFC_DECL_GET_SCALAR_ALLOCATABLE (var))
    {
      decl = build_fold_indirect_ref_loc (input_location, decl);
      if (dest)
	dest = build_fold_indirect_ref_loc (input_location, dest);
      type = TREE_TYPE (decl);
    }

  gcc_assert (TREE_CODE (type) == RECORD_TYPE);
  for (field = TYPE_FIELDS (type); field; field = DECL_CHAIN (field))
    {
      tree ftype = TREE_TYPE (field);
      tree declf, destf = NULL_TREE;
      bool has_alloc_comps = gfc_has_alloc_comps (ftype, field, false);
      if ((!GFC_DESCRIPTOR_TYPE_P (ftype)
	   || GFC_TYPE_ARRAY_AKIND (ftype) != GFC_ARRAY_ALLOCATABLE)
	  && !GFC_DECL_GET_SCALAR_ALLOCATABLE (field)
	  && !has_alloc_comps)
	continue;
      declf = fold_build3_loc (input_location, COMPONENT_REF, ftype,
			       decl, field, NULL_TREE);
      if (dest)
	destf = fold_build3_loc (input_location, COMPONENT_REF, ftype,
				 dest, field, NULL_TREE);

      tem = NULL_TREE;
      switch (kind)
	{
	case WALK_ALLOC_COMPS_DTOR:
	  break;
	case WALK_ALLOC_COMPS_DEFAULT_CTOR:
	  if (GFC_DESCRIPTOR_TYPE_P (ftype)
	      && GFC_TYPE_ARRAY_AKIND (ftype) == GFC_ARRAY_ALLOCATABLE)
	    {
	      gfc_add_modify (&block, unshare_expr (destf),
			      unshare_expr (declf));
	      tem = gfc_duplicate_allocatable_nocopy
					(destf, declf, ftype,
					 GFC_TYPE_ARRAY_RANK (ftype));
	    }
	  else if (GFC_DECL_GET_SCALAR_ALLOCATABLE (field))
	    tem = gfc_duplicate_allocatable_nocopy (destf, declf, ftype, 0);
	  break;
	case WALK_ALLOC_COMPS_COPY_CTOR:
	  if (GFC_DESCRIPTOR_TYPE_P (ftype)
	      && GFC_TYPE_ARRAY_AKIND (ftype) == GFC_ARRAY_ALLOCATABLE)
	    tem = gfc_duplicate_allocatable (destf, declf, ftype,
					     GFC_TYPE_ARRAY_RANK (ftype),
					     NULL_TREE);
	  else if (GFC_DECL_GET_SCALAR_ALLOCATABLE (field))
	    tem = gfc_duplicate_allocatable (destf, declf, ftype, 0,
					     NULL_TREE);
	  break;
	}
      if (tem)
	gfc_add_expr_to_block (&block, gfc_omp_unshare_expr (tem));
      if (has_alloc_comps)
	{
	  gfc_init_block (&tmpblock);
	  gfc_add_expr_to_block (&tmpblock,
				 gfc_walk_alloc_comps (declf, destf,
						       field, kind));
	  then_b = gfc_finish_block (&tmpblock);
	  if (GFC_DESCRIPTOR_TYPE_P (ftype)
	      && GFC_TYPE_ARRAY_AKIND (ftype) == GFC_ARRAY_ALLOCATABLE)
	    tem = gfc_conv_descriptor_data_get (unshare_expr (declf));
	  else if (GFC_DECL_GET_SCALAR_ALLOCATABLE (field))
	    tem = unshare_expr (declf);
	  else
	    tem = NULL_TREE;
	  if (tem)
	    {
	      tem = fold_convert (pvoid_type_node, tem);
	      tem = fold_build2_loc (input_location, NE_EXPR,
				     logical_type_node, tem,
				     null_pointer_node);
	      then_b = build3_loc (input_location, COND_EXPR, void_type_node,
				   tem, then_b,
				   build_empty_stmt (input_location));
	    }
	  gfc_add_expr_to_block (&block, then_b);
	}
      if (kind == WALK_ALLOC_COMPS_DTOR)
	{
	  if (GFC_DESCRIPTOR_TYPE_P (ftype)
	      && GFC_TYPE_ARRAY_AKIND (ftype) == GFC_ARRAY_ALLOCATABLE)
	    {
	      tem = gfc_conv_descriptor_data_get (unshare_expr (declf));
	      tem = gfc_deallocate_with_status (tem, NULL_TREE, NULL_TREE,
						NULL_TREE, NULL_TREE, true,
						NULL,
						GFC_CAF_COARRAY_NOCOARRAY);
	      gfc_add_expr_to_block (&block, gfc_omp_unshare_expr (tem));
	    }
	  else if (GFC_DECL_GET_SCALAR_ALLOCATABLE (field))
	    {
	      tem = gfc_call_free (unshare_expr (declf));
	      gfc_add_expr_to_block (&block, gfc_omp_unshare_expr (tem));
	    }
	}
    }

  return gfc_finish_block (&block);
}

/* Return code to initialize DECL with its default constructor, or
   NULL if there's nothing to do.  */

tree
gfc_omp_clause_default_ctor (tree clause, tree decl, tree outer)
{
  tree type = TREE_TYPE (decl), size, ptr, cond, then_b, else_b;
  stmtblock_t block, cond_block;

  switch (OMP_CLAUSE_CODE (clause))
    {
    case OMP_CLAUSE__LOOPTEMP_:
    case OMP_CLAUSE__REDUCTEMP_:
    case OMP_CLAUSE__CONDTEMP_:
    case OMP_CLAUSE__SCANTEMP_:
      return NULL;
    case OMP_CLAUSE_PRIVATE:
    case OMP_CLAUSE_LASTPRIVATE:
    case OMP_CLAUSE_LINEAR:
    case OMP_CLAUSE_REDUCTION:
    case OMP_CLAUSE_IN_REDUCTION:
    case OMP_CLAUSE_TASK_REDUCTION:
      break;
    default:
      gcc_unreachable ();
    }

  if (gfc_omp_body_local_private_p (clause))
    return NULL_TREE;

  if ((! GFC_DESCRIPTOR_TYPE_P (type)
       || GFC_TYPE_ARRAY_AKIND (type) != GFC_ARRAY_ALLOCATABLE)
      && (!GFC_DECL_GET_SCALAR_ALLOCATABLE (OMP_CLAUSE_DECL (clause))
	  || !POINTER_TYPE_P (type)))
    {
      if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
	{
	  gcc_assert (outer);
	  gfc_start_block (&block);
	  tree tem = gfc_walk_alloc_comps (outer, decl,
					   OMP_CLAUSE_DECL (clause),
					   WALK_ALLOC_COMPS_DEFAULT_CTOR);
	  gfc_add_expr_to_block (&block, tem);
	  return gfc_finish_block (&block);
	}
      return NULL_TREE;
    }

  gcc_assert (outer != NULL_TREE
	      || (!GFC_DESCRIPTOR_TYPE_P (type)
		  && !gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause),
					   false)));

  /* Allocatable arrays and scalars in PRIVATE clauses need to be set to
     "not currently allocated" allocation status if outer
     array is "not currently allocated", otherwise should be allocated.  */
  gfc_start_block (&block);

  gfc_init_block (&cond_block);

  if (GFC_DESCRIPTOR_TYPE_P (type))
    {
      gfc_add_modify (&cond_block, decl, outer);
      tree rank = gfc_rank_cst[GFC_TYPE_ARRAY_RANK (type) - 1];
      size = gfc_conv_descriptor_ubound_get (decl, rank);
      size = fold_build2_loc (input_location, MINUS_EXPR, gfc_array_index_type,
			      size,
			      gfc_conv_descriptor_lbound_get (decl, rank));
      size = fold_build2_loc (input_location, PLUS_EXPR, gfc_array_index_type,
			      size, gfc_index_one_node);
      if (GFC_TYPE_ARRAY_RANK (type) > 1)
	size = fold_build2_loc (input_location, MULT_EXPR,
				gfc_array_index_type, size,
				gfc_conv_descriptor_stride_get (decl, rank));
      tree esize = fold_convert (gfc_array_index_type,
				 TYPE_SIZE_UNIT (gfc_get_element_type (type)));
      size = fold_build2_loc (input_location, MULT_EXPR, gfc_array_index_type,
			      size, esize);
      size = unshare_expr (size);
      size = gfc_evaluate_now (fold_convert (size_type_node, size),
			       &cond_block);
    }
  else
    size = fold_convert (size_type_node, TYPE_SIZE_UNIT (TREE_TYPE (type)));
  ptr = gfc_create_var (pvoid_type_node, NULL);
  gfc_allocate_using_malloc (&cond_block, ptr, size, NULL_TREE);
  if (GFC_DESCRIPTOR_TYPE_P (type))
    gfc_conv_descriptor_data_set (&cond_block, unshare_expr (decl), ptr);
  else
    gfc_add_modify (&cond_block, unshare_expr (decl),
		    fold_convert (TREE_TYPE (decl), ptr));
  if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
    {
      tree tem = gfc_walk_alloc_comps (outer, decl,
				       OMP_CLAUSE_DECL (clause),
				       WALK_ALLOC_COMPS_DEFAULT_CTOR);
      gfc_add_expr_to_block (&cond_block, tem);
    }
  then_b = gfc_finish_block (&cond_block);

  /* Reduction clause requires allocated ALLOCATABLE.  */
  if (OMP_CLAUSE_CODE (clause) != OMP_CLAUSE_REDUCTION
      && OMP_CLAUSE_CODE (clause) != OMP_CLAUSE_IN_REDUCTION
      && OMP_CLAUSE_CODE (clause) != OMP_CLAUSE_TASK_REDUCTION)
    {
      gfc_init_block (&cond_block);
      if (GFC_DESCRIPTOR_TYPE_P (type))
	gfc_conv_descriptor_data_set (&cond_block, unshare_expr (decl),
				      null_pointer_node);
      else
	gfc_add_modify (&cond_block, unshare_expr (decl),
			build_zero_cst (TREE_TYPE (decl)));
      else_b = gfc_finish_block (&cond_block);

      tree tem = fold_convert (pvoid_type_node,
			       GFC_DESCRIPTOR_TYPE_P (type)
			       ? gfc_conv_descriptor_data_get (outer) : outer);
      tem = unshare_expr (tem);
      cond = fold_build2_loc (input_location, NE_EXPR, logical_type_node,
			      tem, null_pointer_node);
      gfc_add_expr_to_block (&block,
			     build3_loc (input_location, COND_EXPR,
					 void_type_node, cond, then_b,
					 else_b));
      /* Avoid -W*uninitialized warnings.  */
      if (DECL_P (decl))
	suppress_warning (decl, OPT_Wuninitialized);
    }
  else
    gfc_add_expr_to_block (&block, then_b);

  return gfc_finish_block (&block);
}

/* Build and return code for a copy constructor from SRC to DEST.  */

tree
gfc_omp_clause_copy_ctor (tree clause, tree dest, tree src)
{
  tree type = TREE_TYPE (dest), ptr, size, call;
  tree decl_type = TREE_TYPE (OMP_CLAUSE_DECL (clause));
  tree orig_decl = OMP_CLAUSE_DECL (clause);
  tree cond, then_b, else_b;
  stmtblock_t block, cond_block;

  gcc_assert (OMP_CLAUSE_CODE (clause) == OMP_CLAUSE_FIRSTPRIVATE
	      || OMP_CLAUSE_CODE (clause) == OMP_CLAUSE_LINEAR);

  if (DECL_ARTIFICIAL (orig_decl)
      && DECL_LANG_SPECIFIC (orig_decl)
      && GFC_DECL_SAVED_DESCRIPTOR (orig_decl))
    {
      orig_decl = GFC_DECL_SAVED_DESCRIPTOR (orig_decl);
      decl_type = TREE_TYPE (orig_decl);
    }

  /* Privatize pointer association only; cf. gfc_omp_predetermined_sharing.
     This includes scalar class pointers, whose tree type is still the class
     record even though the Fortran entity has POINTER semantics.  */
  if (DECL_P (orig_decl)
      && (GFC_DECL_ASSOCIATE_VAR_P (orig_decl)
	  || GFC_DECL_GET_SCALAR_POINTER (orig_decl)
	  || gfc_class_container_kind (decl_type) == 'p'))
    return build2 (MODIFY_EXPR, TREE_TYPE (dest), dest, src);

  if (gfc_is_polymorphic_nonptr (decl_type))
    {
      if (POINTER_TYPE_P (decl_type))
	decl_type = TREE_TYPE (decl_type);
      decl_type = TREE_TYPE (TYPE_FIELDS (decl_type));
      if (GFC_DESCRIPTOR_TYPE_P (decl_type) || GFC_ARRAY_TYPE_P (decl_type))
	fatal_error (input_location,
		     "Sorry, polymorphic arrays not yet supported for "
		     "firstprivate");
      tree src_len;
      tree nelems = build_int_cst (size_type_node, 1);  /* Scalar.  */
      tree src_data = gfc_class_data_get (unshare_expr (src));
      tree dest_data = gfc_class_data_get (unshare_expr (dest));
      bool unlimited = gfc_is_unlimited_polymorphic_nonptr (type);

      gfc_start_block (&block);
      gfc_add_modify (&block, gfc_class_vptr_get (dest),
		      gfc_class_vptr_get (src));
      gfc_init_block (&cond_block);

      if (unlimited)
	{
	  src_len = gfc_class_len_get (src);
	  gfc_add_modify (&cond_block, gfc_class_len_get (unshare_expr (dest)), src_len);
	}

      /* Use: size = class._vtab._size * (class._len > 0 ? class._len : 1).  */
      size = fold_convert (size_type_node, gfc_class_vtab_size_get (src));
      if (unlimited)
	{
	  cond = fold_build2_loc (input_location, GT_EXPR, boolean_type_node,
				  unshare_expr (src_len),
				  build_zero_cst (TREE_TYPE (src_len)));
	  cond = build3_loc (input_location, COND_EXPR, size_type_node, cond,
			     fold_convert (size_type_node,
					   unshare_expr (src_len)),
			     build_int_cst (size_type_node, 1));
	  size = fold_build2_loc (input_location, MULT_EXPR, size_type_node,
				  size, cond);
	}

      /* Malloc memory + call class->_vpt->_copy.  */
      call = builtin_decl_explicit (BUILT_IN_MALLOC);
      call = build_call_expr_loc (input_location, call, 1, size);
      gfc_add_modify (&cond_block, dest_data,
		      fold_convert (TREE_TYPE (dest_data), call));
      gfc_add_expr_to_block (&cond_block,
			     gfc_copy_class_to_class (src, dest, nelems,
						      unlimited));

      gcc_assert (TREE_CODE (dest_data) == COMPONENT_REF);
      if (!GFC_DECL_GET_SCALAR_ALLOCATABLE (TREE_OPERAND (dest_data, 1)))
	{
	  gfc_add_block_to_block (&block, &cond_block);
	}
      else
	{
	  /* Create: if (class._data != 0) <cond_block> else class._data = NULL; */
	  cond = fold_build2_loc (input_location, NE_EXPR, boolean_type_node,
				  src_data, null_pointer_node);
	  gfc_add_expr_to_block (&block, build3_loc (input_location, COND_EXPR,
				 void_type_node, cond,
				 gfc_finish_block (&cond_block),
				 fold_build2_loc (input_location, MODIFY_EXPR, void_type_node,
				 unshare_expr (dest_data), null_pointer_node)));
	}
      return gfc_finish_block (&block);
    }

  if ((! GFC_DESCRIPTOR_TYPE_P (type)
       || GFC_TYPE_ARRAY_AKIND (type) != GFC_ARRAY_ALLOCATABLE)
      && (!GFC_DECL_GET_SCALAR_ALLOCATABLE (OMP_CLAUSE_DECL (clause))
	  || !POINTER_TYPE_P (type)))
    {
      if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
	{
	  gfc_start_block (&block);
	  gfc_add_modify (&block, dest, src);
	  tree tem = gfc_walk_alloc_comps (src, dest, OMP_CLAUSE_DECL (clause),
					   WALK_ALLOC_COMPS_COPY_CTOR);
	  gfc_add_expr_to_block (&block, tem);
	  return gfc_finish_block (&block);
	}
      else
	return build2_v (MODIFY_EXPR, dest, src);
    }

  /* Allocatable arrays in FIRSTPRIVATE clauses need to be allocated
     and copied from SRC.  */
  gfc_start_block (&block);

  gfc_init_block (&cond_block);

  gfc_add_modify (&cond_block, dest, fold_convert (TREE_TYPE (dest), src));
  if (GFC_DESCRIPTOR_TYPE_P (type))
    {
      tree rank = gfc_rank_cst[GFC_TYPE_ARRAY_RANK (type) - 1];
      size = gfc_conv_descriptor_ubound_get (dest, rank);
      size = fold_build2_loc (input_location, MINUS_EXPR, gfc_array_index_type,
			      size,
			      gfc_conv_descriptor_lbound_get (dest, rank));
      size = fold_build2_loc (input_location, PLUS_EXPR, gfc_array_index_type,
			      size, gfc_index_one_node);
      if (GFC_TYPE_ARRAY_RANK (type) > 1)
	size = fold_build2_loc (input_location, MULT_EXPR,
				gfc_array_index_type, size,
				gfc_conv_descriptor_stride_get (dest, rank));
      tree esize = fold_convert (gfc_array_index_type,
				 TYPE_SIZE_UNIT (gfc_get_element_type (type)));
      size = fold_build2_loc (input_location, MULT_EXPR, gfc_array_index_type,
			      size, esize);
      size = unshare_expr (size);
      size = gfc_evaluate_now (fold_convert (size_type_node, size),
			       &cond_block);
    }
  else
    size = fold_convert (size_type_node, TYPE_SIZE_UNIT (TREE_TYPE (type)));
  ptr = gfc_create_var (pvoid_type_node, NULL);
  gfc_allocate_using_malloc (&cond_block, ptr, size, NULL_TREE);
  if (GFC_DESCRIPTOR_TYPE_P (type))
    gfc_conv_descriptor_data_set (&cond_block, unshare_expr (dest), ptr);
  else
    gfc_add_modify (&cond_block, unshare_expr (dest),
		    fold_convert (TREE_TYPE (dest), ptr));

  tree srcptr = GFC_DESCRIPTOR_TYPE_P (type)
		? gfc_conv_descriptor_data_get (src) : src;
  srcptr = unshare_expr (srcptr);
  srcptr = fold_convert (pvoid_type_node, srcptr);
  call = build_call_expr_loc (input_location,
			      builtin_decl_explicit (BUILT_IN_MEMCPY), 3, ptr,
			      srcptr, size);
  gfc_add_expr_to_block (&cond_block, fold_convert (void_type_node, call));
  if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
    {
      tree tem = gfc_walk_alloc_comps (src, dest,
				       OMP_CLAUSE_DECL (clause),
				       WALK_ALLOC_COMPS_COPY_CTOR);
      gfc_add_expr_to_block (&cond_block, tem);
    }
  then_b = gfc_finish_block (&cond_block);

  gfc_init_block (&cond_block);
  if (GFC_DESCRIPTOR_TYPE_P (type))
    gfc_conv_descriptor_data_set (&cond_block, unshare_expr (dest),
				  null_pointer_node);
  else
    gfc_add_modify (&cond_block, unshare_expr (dest),
		    build_zero_cst (TREE_TYPE (dest)));
  else_b = gfc_finish_block (&cond_block);

  cond = fold_build2_loc (input_location, NE_EXPR, logical_type_node,
			  unshare_expr (srcptr), null_pointer_node);
  gfc_add_expr_to_block (&block,
			 build3_loc (input_location, COND_EXPR,
				     void_type_node, cond, then_b, else_b));
  /* Avoid -W*uninitialized warnings.  */
  if (DECL_P (dest))
    suppress_warning (dest, OPT_Wuninitialized);

  return gfc_finish_block (&block);
}

/* Similarly, except use an intrinsic or pointer assignment operator
   instead.  */

tree
gfc_omp_clause_assign_op (tree clause, tree dest, tree src)
{
  tree type = TREE_TYPE (dest), ptr, size, call, nonalloc;
  tree cond, then_b, else_b;
  stmtblock_t block, cond_block, cond_block2, inner_block;

  if ((! GFC_DESCRIPTOR_TYPE_P (type)
       || GFC_TYPE_ARRAY_AKIND (type) != GFC_ARRAY_ALLOCATABLE)
      && (!GFC_DECL_GET_SCALAR_ALLOCATABLE (OMP_CLAUSE_DECL (clause))
	  || !POINTER_TYPE_P (type)))
    {
      if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
	{
	  gfc_start_block (&block);
	  /* First dealloc any allocatable components in DEST.  */
	  tree tem = gfc_walk_alloc_comps (dest, NULL_TREE,
					   OMP_CLAUSE_DECL (clause),
					   WALK_ALLOC_COMPS_DTOR);
	  gfc_add_expr_to_block (&block, tem);
	  /* Then copy over toplevel data.  */
	  gfc_add_modify (&block, dest, src);
	  /* Finally allocate any allocatable components and copy.  */
	  tem = gfc_walk_alloc_comps (src, dest, OMP_CLAUSE_DECL (clause),
					   WALK_ALLOC_COMPS_COPY_CTOR);
	  gfc_add_expr_to_block (&block, tem);
	  return gfc_finish_block (&block);
	}
      else
	return build2_v (MODIFY_EXPR, dest, src);
    }

  gfc_start_block (&block);

  if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
    {
      then_b = gfc_walk_alloc_comps (dest, NULL_TREE, OMP_CLAUSE_DECL (clause),
				     WALK_ALLOC_COMPS_DTOR);
      tree tem = fold_convert (pvoid_type_node,
			       GFC_DESCRIPTOR_TYPE_P (type)
			       ? gfc_conv_descriptor_data_get (dest) : dest);
      tem = unshare_expr (tem);
      cond = fold_build2_loc (input_location, NE_EXPR, logical_type_node,
			      tem, null_pointer_node);
      tem = build3_loc (input_location, COND_EXPR, void_type_node, cond,
			then_b, build_empty_stmt (input_location));
      gfc_add_expr_to_block (&block, tem);
    }

  gfc_init_block (&cond_block);

  if (GFC_DESCRIPTOR_TYPE_P (type))
    {
      tree rank = gfc_rank_cst[GFC_TYPE_ARRAY_RANK (type) - 1];
      size = gfc_conv_descriptor_ubound_get (src, rank);
      size = fold_build2_loc (input_location, MINUS_EXPR, gfc_array_index_type,
			      size,
			      gfc_conv_descriptor_lbound_get (src, rank));
      size = fold_build2_loc (input_location, PLUS_EXPR, gfc_array_index_type,
			      size, gfc_index_one_node);
      if (GFC_TYPE_ARRAY_RANK (type) > 1)
	size = fold_build2_loc (input_location, MULT_EXPR,
				gfc_array_index_type, size,
				gfc_conv_descriptor_stride_get (src, rank));
      tree esize = fold_convert (gfc_array_index_type,
				 TYPE_SIZE_UNIT (gfc_get_element_type (type)));
      size = fold_build2_loc (input_location, MULT_EXPR, gfc_array_index_type,
			      size, esize);
      size = unshare_expr (size);
      size = gfc_evaluate_now (fold_convert (size_type_node, size),
			       &cond_block);
    }
  else
    size = fold_convert (size_type_node, TYPE_SIZE_UNIT (TREE_TYPE (type)));
  ptr = gfc_create_var (pvoid_type_node, NULL);

  tree destptr = GFC_DESCRIPTOR_TYPE_P (type)
		 ? gfc_conv_descriptor_data_get (dest) : dest;
  destptr = unshare_expr (destptr);
  destptr = fold_convert (pvoid_type_node, destptr);
  gfc_add_modify (&cond_block, ptr, destptr);

  nonalloc = fold_build2_loc (input_location, EQ_EXPR, logical_type_node,
			      destptr, null_pointer_node);
  cond = nonalloc;
  if (GFC_DESCRIPTOR_TYPE_P (type))
    {
      int i;
      for (i = 0; i < GFC_TYPE_ARRAY_RANK (type); i++)
	{
	  tree rank = gfc_rank_cst[i];
	  tree tem = gfc_conv_descriptor_ubound_get (src, rank);
	  tem = fold_build2_loc (input_location, MINUS_EXPR,
				 gfc_array_index_type, tem,
				 gfc_conv_descriptor_lbound_get (src, rank));
	  tem = fold_build2_loc (input_location, PLUS_EXPR,
				 gfc_array_index_type, tem,
				 gfc_conv_descriptor_lbound_get (dest, rank));
	  tem = fold_build2_loc (input_location, NE_EXPR, logical_type_node,
				 tem, gfc_conv_descriptor_ubound_get (dest,
								      rank));
	  cond = fold_build2_loc (input_location, TRUTH_ORIF_EXPR,
				  logical_type_node, cond, tem);
	}
    }

  gfc_init_block (&cond_block2);

  if (GFC_DESCRIPTOR_TYPE_P (type))
    {
      gfc_init_block (&inner_block);
      gfc_allocate_using_malloc (&inner_block, ptr, size, NULL_TREE);
      then_b = gfc_finish_block (&inner_block);

      gfc_init_block (&inner_block);
      gfc_add_modify (&inner_block, ptr,
		      gfc_call_realloc (&inner_block, ptr, size));
      else_b = gfc_finish_block (&inner_block);

      gfc_add_expr_to_block (&cond_block2,
			     build3_loc (input_location, COND_EXPR,
					 void_type_node,
					 unshare_expr (nonalloc),
					 then_b, else_b));
      gfc_add_modify (&cond_block2, dest, src);
      gfc_conv_descriptor_data_set (&cond_block2, unshare_expr (dest), ptr);
    }
  else
    {
      gfc_allocate_using_malloc (&cond_block2, ptr, size, NULL_TREE);
      gfc_add_modify (&cond_block2, unshare_expr (dest),
		      fold_convert (type, ptr));
    }
  then_b = gfc_finish_block (&cond_block2);
  else_b = build_empty_stmt (input_location);

  gfc_add_expr_to_block (&cond_block,
			 build3_loc (input_location, COND_EXPR,
				     void_type_node, unshare_expr (cond),
				     then_b, else_b));

  tree srcptr = GFC_DESCRIPTOR_TYPE_P (type)
		? gfc_conv_descriptor_data_get (src) : src;
  srcptr = unshare_expr (srcptr);
  srcptr = fold_convert (pvoid_type_node, srcptr);
  call = build_call_expr_loc (input_location,
			      builtin_decl_explicit (BUILT_IN_MEMCPY), 3, ptr,
			      srcptr, size);
  gfc_add_expr_to_block (&cond_block, fold_convert (void_type_node, call));
  if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
    {
      tree tem = gfc_walk_alloc_comps (src, dest,
				       OMP_CLAUSE_DECL (clause),
				       WALK_ALLOC_COMPS_COPY_CTOR);
      gfc_add_expr_to_block (&cond_block, tem);
    }
  then_b = gfc_finish_block (&cond_block);

  if (OMP_CLAUSE_CODE (clause) == OMP_CLAUSE_COPYIN)
    {
      gfc_init_block (&cond_block);
      if (GFC_DESCRIPTOR_TYPE_P (type))
	{
	  tree tmp = gfc_conv_descriptor_data_get (unshare_expr (dest));
	  tmp = gfc_deallocate_with_status (tmp, NULL_TREE, NULL_TREE,
					    NULL_TREE, NULL_TREE, true, NULL,
					    GFC_CAF_COARRAY_NOCOARRAY);
	  gfc_add_expr_to_block (&cond_block, tmp);
	}
      else
	{
	  destptr = gfc_evaluate_now (destptr, &cond_block);
	  gfc_add_expr_to_block (&cond_block, gfc_call_free (destptr));
	  gfc_add_modify (&cond_block, unshare_expr (dest),
			  build_zero_cst (TREE_TYPE (dest)));
	}
      else_b = gfc_finish_block (&cond_block);

      cond = fold_build2_loc (input_location, NE_EXPR, logical_type_node,
			      unshare_expr (srcptr), null_pointer_node);
      gfc_add_expr_to_block (&block,
			     build3_loc (input_location, COND_EXPR,
					 void_type_node, cond,
					 then_b, else_b));
    }
  else
    gfc_add_expr_to_block (&block, then_b);

  return gfc_finish_block (&block);
}

static void
gfc_omp_linear_clause_add_loop (stmtblock_t *block, tree dest, tree src,
				tree add, tree nelems)
{
  stmtblock_t tmpblock;
  tree desta, srca, index = gfc_create_var (gfc_array_index_type, "S");
  nelems = gfc_evaluate_now (nelems, block);

  gfc_init_block (&tmpblock);
  if (TREE_CODE (TREE_TYPE (dest)) == ARRAY_TYPE)
    {
      desta = gfc_build_array_ref (dest, index, NULL);
      srca = gfc_build_array_ref (src, index, NULL);
    }
  else
    {
      gcc_assert (POINTER_TYPE_P (TREE_TYPE (dest)));
      tree idx = fold_build2 (MULT_EXPR, sizetype,
			      fold_convert (sizetype, index),
			      TYPE_SIZE_UNIT (TREE_TYPE (TREE_TYPE (dest))));
      desta = build_fold_indirect_ref (fold_build2 (POINTER_PLUS_EXPR,
						    TREE_TYPE (dest), dest,
						    idx));
      srca = build_fold_indirect_ref (fold_build2 (POINTER_PLUS_EXPR,
						   TREE_TYPE (src), src,
						    idx));
    }
  gfc_add_modify (&tmpblock, desta,
		  fold_build2 (PLUS_EXPR, TREE_TYPE (desta),
			       srca, add));

  gfc_loopinfo loop;
  gfc_init_loopinfo (&loop);
  loop.dimen = 1;
  loop.from[0] = gfc_index_zero_node;
  loop.loopvar[0] = index;
  loop.to[0] = nelems;
  gfc_trans_scalarizing_loops (&loop, &tmpblock);
  gfc_add_block_to_block (block, &loop.pre);
}

/* Build and return code for a constructor of DEST that initializes
   it to SRC plus ADD (ADD is scalar integer).  */

tree
gfc_omp_clause_linear_ctor (tree clause, tree dest, tree src, tree add)
{
  tree type = TREE_TYPE (dest), ptr, size, nelems = NULL_TREE;
  stmtblock_t block;

  gcc_assert (OMP_CLAUSE_CODE (clause) == OMP_CLAUSE_LINEAR);

  gfc_start_block (&block);
  add = gfc_evaluate_now (add, &block);

  if ((! GFC_DESCRIPTOR_TYPE_P (type)
       || GFC_TYPE_ARRAY_AKIND (type) != GFC_ARRAY_ALLOCATABLE)
      && (!GFC_DECL_GET_SCALAR_ALLOCATABLE (OMP_CLAUSE_DECL (clause))
	  || !POINTER_TYPE_P (type)))
    {
      bool compute_nelts = false;
      gcc_assert (TREE_CODE (type) == ARRAY_TYPE);
      if (!TYPE_DOMAIN (type)
	  || TYPE_MAX_VALUE (TYPE_DOMAIN (type)) == NULL_TREE
	  || TYPE_MIN_VALUE (TYPE_DOMAIN (type)) == error_mark_node
	  || TYPE_MAX_VALUE (TYPE_DOMAIN (type)) == error_mark_node)
	compute_nelts = true;
      else if (VAR_P (TYPE_MAX_VALUE (TYPE_DOMAIN (type))))
	{
	  tree a = DECL_ATTRIBUTES (TYPE_MAX_VALUE (TYPE_DOMAIN (type)));
	  if (lookup_attribute ("omp dummy var", a))
	    compute_nelts = true;
	}
      if (compute_nelts)
	{
	  nelems = fold_build2 (EXACT_DIV_EXPR, sizetype,
				TYPE_SIZE_UNIT (type),
				TYPE_SIZE_UNIT (TREE_TYPE (type)));
	  nelems = size_binop (MINUS_EXPR, nelems, size_one_node);
	}
      else
	nelems = array_type_nelts_minus_one (type);
      nelems = fold_convert (gfc_array_index_type, nelems);

      gfc_omp_linear_clause_add_loop (&block, dest, src, add, nelems);
      return gfc_finish_block (&block);
    }

  /* Allocatable arrays in LINEAR clauses need to be allocated
     and copied from SRC.  */
  gfc_add_modify (&block, dest, src);
  if (GFC_DESCRIPTOR_TYPE_P (type))
    {
      tree rank = gfc_rank_cst[GFC_TYPE_ARRAY_RANK (type) - 1];
      size = gfc_conv_descriptor_ubound_get (dest, rank);
      size = fold_build2_loc (input_location, MINUS_EXPR, gfc_array_index_type,
			      size,
			      gfc_conv_descriptor_lbound_get (dest, rank));
      size = fold_build2_loc (input_location, PLUS_EXPR, gfc_array_index_type,
			      size, gfc_index_one_node);
      if (GFC_TYPE_ARRAY_RANK (type) > 1)
	size = fold_build2_loc (input_location, MULT_EXPR,
				gfc_array_index_type, size,
				gfc_conv_descriptor_stride_get (dest, rank));
      tree esize = fold_convert (gfc_array_index_type,
				 TYPE_SIZE_UNIT (gfc_get_element_type (type)));
      nelems = gfc_evaluate_now (unshare_expr (size), &block);
      size = fold_build2_loc (input_location, MULT_EXPR, gfc_array_index_type,
			      nelems, unshare_expr (esize));
      size = gfc_evaluate_now (fold_convert (size_type_node, size),
			       &block);
      nelems = fold_build2_loc (input_location, MINUS_EXPR,
				gfc_array_index_type, nelems,
				gfc_index_one_node);
    }
  else
    size = fold_convert (size_type_node, TYPE_SIZE_UNIT (TREE_TYPE (type)));
  ptr = gfc_create_var (pvoid_type_node, NULL);
  gfc_allocate_using_malloc (&block, ptr, size, NULL_TREE);
  if (GFC_DESCRIPTOR_TYPE_P (type))
    {
      gfc_conv_descriptor_data_set (&block, unshare_expr (dest), ptr);
      tree etype = gfc_get_element_type (type);
      ptr = fold_convert (build_pointer_type (etype), ptr);
      tree srcptr = gfc_conv_descriptor_data_get (unshare_expr (src));
      srcptr = fold_convert (build_pointer_type (etype), srcptr);
      gfc_omp_linear_clause_add_loop (&block, ptr, srcptr, add, nelems);
    }
  else
    {
      gfc_add_modify (&block, unshare_expr (dest),
		      fold_convert (TREE_TYPE (dest), ptr));
      ptr = fold_convert (TREE_TYPE (dest), ptr);
      tree dstm = build_fold_indirect_ref (ptr);
      tree srcm = build_fold_indirect_ref (unshare_expr (src));
      gfc_add_modify (&block, dstm,
		      fold_build2 (PLUS_EXPR, TREE_TYPE (add), srcm, add));
    }
  return gfc_finish_block (&block);
}

/* Build and return code destructing DECL.  Return NULL if nothing
   to be done.  */

tree
gfc_omp_clause_dtor (tree clause, tree decl)
{
  tree type = TREE_TYPE (decl), tem;
  tree decl_type = TREE_TYPE (OMP_CLAUSE_DECL (clause));
  tree orig_decl = OMP_CLAUSE_DECL (clause);

  if (DECL_ARTIFICIAL (orig_decl)
      && DECL_LANG_SPECIFIC (orig_decl)
      && GFC_DECL_SAVED_DESCRIPTOR (orig_decl))
    {
      orig_decl = GFC_DECL_SAVED_DESCRIPTOR (orig_decl);
      decl_type = TREE_TYPE (orig_decl);
    }

  /* Only pointer association was privatized; cf. gfc_omp_clause_copy_ctor.
     Scalar class pointers must not finalize or free their targets here.  */
  if (DECL_P (orig_decl)
      && (GFC_DECL_ASSOCIATE_VAR_P (orig_decl)
	  || GFC_DECL_GET_SCALAR_POINTER (orig_decl)
	  || gfc_class_container_kind (decl_type) == 'p'))
    return NULL_TREE;
  if (gfc_omp_body_local_private_p (clause))
    return NULL_TREE;
  /* Only gfc_omp_clause_copy_ctor gives a nonallocatable CLASS copy data of
     its own.  */
  if (gfc_class_container_kind (decl_type) == 't'
      && OMP_CLAUSE_CODE (clause) != OMP_CLAUSE_FIRSTPRIVATE
      && OMP_CLAUSE_CODE (clause) != OMP_CLAUSE_LINEAR)
    return NULL_TREE;
  if (gfc_is_polymorphic_nonptr (decl_type))
    {
      if (POINTER_TYPE_P (decl_type))
	decl_type = TREE_TYPE (decl_type);
      decl_type = TREE_TYPE (TYPE_FIELDS (decl_type));
      if (GFC_DESCRIPTOR_TYPE_P (decl_type) || GFC_ARRAY_TYPE_P (decl_type))
	fatal_error (input_location,
		     "Sorry, polymorphic arrays not yet supported for "
		     "firstprivate");
      stmtblock_t block, cond_block;
      gfc_start_block (&block);
      gfc_init_block (&cond_block);
      tree final = gfc_class_vtab_final_get (decl);
      tree size = fold_convert (size_type_node, gfc_class_vtab_size_get (decl));
      gfc_se se;
      gfc_init_se (&se, NULL);
      symbol_attribute attr = {};
      tree data = gfc_class_data_get (decl);
      tree desc = gfc_conv_scalar_to_descriptor (&se, data, attr);

      /* Call class->_vpt->_finalize + free.  */
      tree call = build_fold_indirect_ref (final);
      call = build_call_expr_loc (input_location, call, 3,
				  gfc_build_addr_expr (NULL, desc),
				  size, boolean_false_node);
      gfc_add_block_to_block (&cond_block, &se.pre);
      gfc_add_expr_to_block (&cond_block, fold_convert (void_type_node, call));
      gfc_add_block_to_block (&cond_block, &se.post);
      /* Create: if (_vtab && _final) <cond_block>  */
      tree cond = fold_build2_loc (input_location, NE_EXPR, boolean_type_node,
				   gfc_class_vptr_get (decl),
				   null_pointer_node);
      tree cond2 = fold_build2_loc (input_location, NE_EXPR, boolean_type_node,
				   final, null_pointer_node);
      cond = fold_build2_loc (input_location, TRUTH_ANDIF_EXPR,
			      boolean_type_node, cond, cond2);
      gfc_add_expr_to_block (&block, build3_loc (input_location, COND_EXPR,
				 void_type_node, cond,
				 gfc_finish_block (&cond_block), NULL_TREE));
      call = builtin_decl_explicit (BUILT_IN_FREE);
      call = build_call_expr_loc (input_location, call, 1, data);
      gfc_add_expr_to_block (&block, fold_convert (void_type_node, call));
      return gfc_finish_block (&block);
    }

  if ((! GFC_DESCRIPTOR_TYPE_P (type)
       || GFC_TYPE_ARRAY_AKIND (type) != GFC_ARRAY_ALLOCATABLE)
      && (!GFC_DECL_GET_SCALAR_ALLOCATABLE (OMP_CLAUSE_DECL (clause))
	  || !POINTER_TYPE_P (type)))
    {
      if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
	return gfc_walk_alloc_comps (decl, NULL_TREE,
				     OMP_CLAUSE_DECL (clause),
				     WALK_ALLOC_COMPS_DTOR);
      return NULL_TREE;
    }

  if (GFC_DESCRIPTOR_TYPE_P (type))
    {
      /* Allocatable arrays in FIRSTPRIVATE/LASTPRIVATE etc. clauses need
	 to be deallocated if they were allocated.  */
      tem = gfc_conv_descriptor_data_get (decl);
      tem = gfc_deallocate_with_status (tem, NULL_TREE, NULL_TREE, NULL_TREE,
					NULL_TREE, true, NULL,
					GFC_CAF_COARRAY_NOCOARRAY);
    }
  else
    tem = gfc_call_free (decl);
  tem = gfc_omp_unshare_expr (tem);

  if (gfc_has_alloc_comps (type, OMP_CLAUSE_DECL (clause), false))
    {
      stmtblock_t block;
      tree then_b;

      gfc_init_block (&block);
      gfc_add_expr_to_block (&block,
			     gfc_walk_alloc_comps (decl, NULL_TREE,
						   OMP_CLAUSE_DECL (clause),
						   WALK_ALLOC_COMPS_DTOR));
      gfc_add_expr_to_block (&block, tem);
      then_b = gfc_finish_block (&block);

      tem = fold_convert (pvoid_type_node,
			  GFC_DESCRIPTOR_TYPE_P (type)
			  ? gfc_conv_descriptor_data_get (decl) : decl);
      tem = unshare_expr (tem);
      tree cond = fold_build2_loc (input_location, NE_EXPR, logical_type_node,
				   tem, null_pointer_node);
      tem = build3_loc (input_location, COND_EXPR, void_type_node, cond,
			then_b, build_empty_stmt (input_location));
    }
  return tem;
}

/* Build a conditional expression in BLOCK.  If COND_VAL is not
   null, then the block THEN_B is executed, otherwise ELSE_VAL
   is assigned to VAL.  */

static void
gfc_build_cond_assign (stmtblock_t *block, tree val, tree cond_val,
		       tree then_b, tree else_val)
{
  stmtblock_t cond_block;
  tree else_b = NULL_TREE;
  tree val_ty = TREE_TYPE (val);

  if (else_val)
    {
      gfc_init_block (&cond_block);
      gfc_add_modify (&cond_block, val, fold_convert (val_ty, else_val));
      else_b = gfc_finish_block (&cond_block);
    }
  gfc_add_expr_to_block (block,
			 build3_loc (input_location, COND_EXPR, void_type_node,
				     cond_val, then_b, else_b));
}

/* Build a conditional expression in BLOCK, returning a temporary
   variable containing the result.  If COND_VAL is not null, then
   THEN_VAL will be assigned to the variable, otherwise ELSE_VAL
   is assigned.
 */

static tree
gfc_build_cond_assign_expr (stmtblock_t *block, tree cond_val,
			    tree then_val, tree else_val)
{
  tree val;
  tree val_ty = TREE_TYPE (then_val);
  stmtblock_t cond_block;

  val = create_tmp_var (val_ty);

  gfc_init_block (&cond_block);
  gfc_add_modify (&cond_block, val, then_val);
  tree then_b = gfc_finish_block (&cond_block);

  gfc_build_cond_assign (block, val, cond_val, then_b, else_val);

  return val;
}

void
gfc_omp_finish_clause (tree c, gimple_seq *pre_p, bool openacc)
{
  if (OMP_CLAUSE_CODE (c) != OMP_CLAUSE_MAP)
    return;

  tree decl = OMP_CLAUSE_DECL (c);
  location_t loc = OMP_CLAUSE_LOCATION (c);

  /* Assumed-size arrays can't be mapped implicitly, they have to be
     mapped explicitly using array sections.  */
  if (TREE_CODE (decl) == PARM_DECL
      && GFC_ARRAY_TYPE_P (TREE_TYPE (decl))
      && GFC_TYPE_ARRAY_AKIND (TREE_TYPE (decl)) == GFC_ARRAY_UNKNOWN
      && GFC_TYPE_ARRAY_UBOUND (TREE_TYPE (decl),
				GFC_TYPE_ARRAY_RANK (TREE_TYPE (decl)) - 1)
	 == NULL)
    {
      error_at (OMP_CLAUSE_LOCATION (c),
		"implicit mapping of assumed size array %qD", decl);
      return;
    }

  tree c2 = NULL_TREE, c3 = NULL_TREE, c4 = NULL_TREE;
  tree present = gfc_omp_check_optional_argument (decl, true);
  tree orig_decl = NULL_TREE;
  if (POINTER_TYPE_P (TREE_TYPE (decl)))
    {
      if (!gfc_omp_privatize_by_reference (decl)
	  && !GFC_DECL_GET_SCALAR_POINTER (decl)
	  && !GFC_DECL_GET_SCALAR_ALLOCATABLE (decl)
	  && !GFC_DECL_CRAY_POINTEE (decl)
	  && !GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (TREE_TYPE (decl))))
	return;
      orig_decl = decl;

      c4 = build_omp_clause (OMP_CLAUSE_LOCATION (c), OMP_CLAUSE_MAP);
      OMP_CLAUSE_SET_MAP_KIND (c4, GOMP_MAP_POINTER);
      OMP_CLAUSE_DECL (c4) = decl;
      OMP_CLAUSE_SIZE (c4) = size_int (0);
      decl = build_fold_indirect_ref (decl);
      if (present
	  && (GFC_DECL_GET_SCALAR_POINTER (orig_decl)
	      || GFC_DECL_GET_SCALAR_ALLOCATABLE (orig_decl)))
	{
	  c2 = build_omp_clause (loc, OMP_CLAUSE_MAP);
	  OMP_CLAUSE_SET_MAP_KIND (c2, GOMP_MAP_POINTER);
	  OMP_CLAUSE_DECL (c2) = unshare_expr (decl);
	  OMP_CLAUSE_SIZE (c2) = size_int (0);

	  stmtblock_t block;
	  gfc_start_block (&block);
	  tree ptr = gfc_build_cond_assign_expr (&block, present,
						 unshare_expr (decl),
						 null_pointer_node);
	  gimplify_and_add (gfc_finish_block (&block), pre_p);
	  ptr = build_fold_indirect_ref (ptr);
	  OMP_CLAUSE_DECL (c) = ptr;
	  OMP_CLAUSE_SIZE (c) = TYPE_SIZE_UNIT (TREE_TYPE (ptr));
	}
      else
	{
	  OMP_CLAUSE_DECL (c) = decl;
	  OMP_CLAUSE_SIZE (c) = NULL_TREE;
	}
      if (TREE_CODE (TREE_TYPE (orig_decl)) == REFERENCE_TYPE
	  && (GFC_DECL_GET_SCALAR_POINTER (orig_decl)
	      || GFC_DECL_GET_SCALAR_ALLOCATABLE (orig_decl)))
	{
	  c3 = build_omp_clause (OMP_CLAUSE_LOCATION (c), OMP_CLAUSE_MAP);
	  OMP_CLAUSE_SET_MAP_KIND (c3, GOMP_MAP_POINTER);
	  OMP_CLAUSE_DECL (c3) = decl;
	  OMP_CLAUSE_SIZE (c3) = size_int (0);
	  decl = build_fold_indirect_ref (decl);
	  OMP_CLAUSE_DECL (c) = unshare_expr (decl);
	}
    }
  if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl)))
    {
      stmtblock_t block;
      gfc_start_block (&block);
      tree type = TREE_TYPE (decl);
      tree ptr = gfc_conv_descriptor_data_get (decl);

      /* OpenMP: automatically map pointer targets with the pointer;
	 hence, always update the descriptor/pointer itself.
	 NOTE: This also remaps the pointer for allocatable arrays with
	 'target' attribute which also don't have the 'restrict' qualifier.  */
      bool always_modifier = false;

      if (!openacc
	  && !TYPE_QUALS (TREE_TYPE (ptr)).has (TYPE_QUAL_RESTRICT))
	always_modifier = true;

      if (present)
	ptr = gfc_build_cond_assign_expr (&block, present, ptr,
					  null_pointer_node);
      gcc_assert (POINTER_TYPE_P (TREE_TYPE (ptr)));
      ptr = build_fold_indirect_ref (ptr);
      OMP_CLAUSE_DECL (c) = ptr;
      c2 = build_omp_clause (loc, OMP_CLAUSE_MAP);
      OMP_CLAUSE_SET_MAP_KIND (c2, GOMP_MAP_TO_PSET);
      if (present)
	{
	  ptr = create_tmp_var (TREE_TYPE (TREE_OPERAND (decl, 0)));
	  gfc_add_modify (&block, ptr, TREE_OPERAND (decl, 0));

	  OMP_CLAUSE_DECL (c2) = build_fold_indirect_ref (ptr);
	}
      else
	OMP_CLAUSE_DECL (c2) = decl;
      OMP_CLAUSE_SIZE (c2) = TYPE_SIZE_UNIT (type);
      c3 = build_omp_clause (OMP_CLAUSE_LOCATION (c), OMP_CLAUSE_MAP);
      OMP_CLAUSE_SET_MAP_KIND (c3, always_modifier ? GOMP_MAP_ALWAYS_POINTER
						   : GOMP_MAP_POINTER);
      if (present)
	{
	  ptr = gfc_conv_descriptor_data_get (unshare_expr (decl));
	  ptr = gfc_build_addr_expr (NULL, ptr);
	  ptr = gfc_build_cond_assign_expr (&block, present,
					    ptr, null_pointer_node);
	  ptr = build_fold_indirect_ref (ptr);
	  OMP_CLAUSE_DECL (c3) = ptr;
	}
      else
	OMP_CLAUSE_DECL (c3) = gfc_conv_descriptor_data_get (decl);
      OMP_CLAUSE_SIZE (c3) = size_int (0);
      tree size = create_tmp_var (gfc_array_index_type);
      tree elemsz = TYPE_SIZE_UNIT (gfc_get_element_type (type));
      elemsz = fold_convert (gfc_array_index_type, elemsz);

      if (orig_decl == NULL_TREE)
	orig_decl = decl;
      if (!openacc
	  && gfc_has_alloc_comps (type, orig_decl, true))
	{
	  /* Save array descriptor for use in gfc_omp_deep_mapping{,_p,_cnt};
	     force evaluate to ensure that it is not gimplified + is a decl.  */
	  gfc_allocate_lang_decl (size);
	  GFC_DECL_SAVED_DESCRIPTOR (size) = orig_decl;
	}
      enum gfc_array_kind akind = GFC_TYPE_ARRAY_AKIND (type);
      if (akind == GFC_ARRAY_ALLOCATABLE
	  || akind == GFC_ARRAY_POINTER
	  || akind == GFC_ARRAY_POINTER_CONT
	  || akind == GFC_ARRAY_ASSUMED_RANK_ALLOCATABLE
	  || akind == GFC_ARRAY_ASSUMED_RANK_POINTER
	  || akind == GFC_ARRAY_ASSUMED_RANK_POINTER_CONT)
	{
	  stmtblock_t cond_block;
	  tree tem, then_b, else_b, zero, cond;

	  int rank = ((akind == GFC_ARRAY_ASSUMED_RANK_ALLOCATABLE
		       || akind == GFC_ARRAY_ASSUMED_RANK_POINTER
		       || akind == GFC_ARRAY_ASSUMED_RANK_POINTER_CONT)
		      ? -1 : GFC_TYPE_ARRAY_RANK (type));
	  gfc_init_block (&cond_block);
	  tem = gfc_full_array_size (&cond_block, unshare_expr (decl), rank);
	  gfc_add_modify (&cond_block, size, tem);
	  gfc_add_modify (&cond_block, size,
			  fold_build2 (MULT_EXPR, gfc_array_index_type,
				       size, elemsz));
	  then_b = gfc_finish_block (&cond_block);
	  gfc_init_block (&cond_block);
	  zero = build_int_cst (gfc_array_index_type, 0);
	  gfc_add_modify (&cond_block, size, zero);
	  else_b = gfc_finish_block (&cond_block);
	  tem = gfc_conv_descriptor_data_get (unshare_expr (decl));
	  tem = fold_convert (pvoid_type_node, tem);
	  cond = fold_build2_loc (loc, NE_EXPR,
				  boolean_type_node, tem, null_pointer_node);
	  if (present)
	    {
	      cond = fold_build2_loc (loc, TRUTH_ANDIF_EXPR,
				      boolean_type_node, present, cond);
	    }
	  gfc_add_expr_to_block (&block, build3_loc (loc, COND_EXPR,
						     void_type_node, cond,
						     then_b, else_b));
	}
      else if (present)
	{
	  stmtblock_t cond_block;
	  tree then_b;

	  int rank = ((akind == GFC_ARRAY_ASSUMED_RANK
		       || akind == GFC_ARRAY_ASSUMED_RANK_CONT)
		      ? -1 : GFC_TYPE_ARRAY_RANK (type));
	  gfc_init_block (&cond_block);
	  gfc_add_modify (&cond_block, size,
			  gfc_full_array_size (&cond_block, unshare_expr (decl),
					       rank));
	  gfc_add_modify (&cond_block, size,
			  fold_build2 (MULT_EXPR, gfc_array_index_type,
				       size, elemsz));
	  then_b = gfc_finish_block (&cond_block);

	  gfc_build_cond_assign (&block, size, present, then_b,
				 build_int_cst (gfc_array_index_type, 0));
	}
      else
	{
	  int rank = ((akind == GFC_ARRAY_ASSUMED_RANK
		       || akind == GFC_ARRAY_ASSUMED_RANK_CONT)
		      ? -1 : GFC_TYPE_ARRAY_RANK (type));
	  gfc_add_modify (&block, size,
			  gfc_full_array_size (&block, unshare_expr (decl),
					       rank));
	  gfc_add_modify (&block, size,
			  fold_build2 (MULT_EXPR, gfc_array_index_type,
				       size, elemsz));
	}
      OMP_CLAUSE_SIZE (c) = size;
      tree stmt = gfc_finish_block (&block);
      gimplify_and_add (stmt, pre_p);
    }
  else
    {
      if (OMP_CLAUSE_SIZE (c) == NULL_TREE)
	{
	  if (DECL_P (decl))
	    OMP_CLAUSE_SIZE (c) = DECL_SIZE_UNIT (decl);
	  else
	    {
	      tree type = TREE_TYPE (decl);
	      tree size = TYPE_SIZE_UNIT (type);
	      /* For variable-length character types, TYPE_SIZE_UNIT is a
		 SAVE_EXPR.  Gimplifying the SAVE_EXPR (here or elsewhere)
		 resolves it in place, embedding a gimple temporary that
		 later causes an ICE in remap_type during inlining because
		 the temporary is not in scope (PR101760, PR102314).
		 Compute the size from the array domain and element size
		 to decouple completely from the type's SAVE_EXPRs.  */
	      if (size
		  && TREE_CODE (type) == ARRAY_TYPE
		  && TYPE_DOMAIN (type)
		  && TYPE_MAX_VALUE (TYPE_DOMAIN (type))
		  && !TREE_CONSTANT (TYPE_MAX_VALUE (TYPE_DOMAIN (type))))
		{
		  tree len = TYPE_MAX_VALUE (TYPE_DOMAIN (type));
		  tree lb = TYPE_MIN_VALUE (TYPE_DOMAIN (type));
		  tree eltsz = TYPE_SIZE_UNIT (TREE_TYPE (type));
		  len = fold_build2 (MINUS_EXPR, TREE_TYPE (len), len, lb);
		  len = fold_build2 (PLUS_EXPR, TREE_TYPE (len), len,
				     build_one_cst (TREE_TYPE (len)));
		  size = fold_build2 (MULT_EXPR, sizetype,
				      fold_convert (sizetype, len),
				      fold_convert (sizetype, eltsz));
		}
	      OMP_CLAUSE_SIZE (c) = size;
	    }
	}

      tree type = TREE_TYPE (decl);
      if (POINTER_TYPE_P (type) && POINTER_TYPE_P (TREE_TYPE (type)))
	type = TREE_TYPE (type);
      if (!openacc
	  && orig_decl != NULL_TREE
	  && gfc_has_alloc_comps (type, orig_decl, true))
	{
	  /* Save array descriptor for use in gfc_omp_deep_mapping{,_p,_cnt};
	     force evaluate to ensure that it is not gimplified + is a decl.  */
	  tree size = create_tmp_var (TREE_TYPE (OMP_CLAUSE_SIZE (c)));
	  gfc_allocate_lang_decl (size);
	  GFC_DECL_SAVED_DESCRIPTOR (size) = orig_decl;
	  gimplify_assign (size, OMP_CLAUSE_SIZE (c), pre_p);
	  OMP_CLAUSE_SIZE (c) = size;
	}
    }
  tree last = c;
  if (gimplify_expr (&OMP_CLAUSE_SIZE (c), pre_p,
		     NULL, is_gimple_val, fb_rvalue) == GS_ERROR)
    OMP_CLAUSE_SIZE (c) = size_int (0);
  if (c2)
    {
      OMP_CLAUSE_CHAIN (c2) = OMP_CLAUSE_CHAIN (last);
      OMP_CLAUSE_CHAIN (last) = c2;
      last = c2;
    }
  if (c3)
    {
      OMP_CLAUSE_CHAIN (c3) = OMP_CLAUSE_CHAIN (last);
      OMP_CLAUSE_CHAIN (last) = c3;
      last = c3;
    }
  if (c4)
    {
      OMP_CLAUSE_CHAIN (c4) = OMP_CLAUSE_CHAIN (last);
      OMP_CLAUSE_CHAIN (last) = c4;
    }
}


/* map(<flag>: data [len: <size>])
   map(attach: &data [bias: <bias>])
   offset += 2; offset_data += 2 */
static void
gfc_omp_deep_mapping_map (tree data, tree size, unsigned HOST_WIDE_INT tkind,
			  location_t loc, tree data_array, tree sizes_array,
			  tree kinds_array, tree offset_data, tree offset,
			  gimple_seq *seq, const gimple *ctx)
{
  tree one = build_int_cst (size_type_node, 1);

  STRIP_NOPS (data);
  if (!POINTER_TYPE_P (TREE_TYPE (data)))
    {
      gcc_assert (TREE_CODE (data) == INDIRECT_REF);
      data = TREE_OPERAND (data, 0);
    }

  /* data_array[offset_data] = data; */
  tree tmp = build4 (ARRAY_REF, TREE_TYPE (TREE_TYPE (data_array)),
		     unshare_expr (data_array), offset_data,
		     NULL_TREE, NULL_TREE);
  gimplify_assign (tmp, data, seq);

  /* offset_data++ */
  tmp = build2_loc (loc, PLUS_EXPR, size_type_node, offset_data, one);
  gimplify_assign (offset_data, tmp, seq);

  /* data_array[offset_data] = &data; */
  tmp = build4 (ARRAY_REF, TREE_TYPE (TREE_TYPE (data_array)),
		unshare_expr (data_array),
		offset_data, NULL_TREE, NULL_TREE);
  gimplify_assign (tmp, build_fold_addr_expr (data), seq);

  /* offset_data++ */
  tmp = build2_loc (loc, PLUS_EXPR, size_type_node, offset_data, one);
  gimplify_assign (offset_data, tmp, seq);

  /* sizes_array[offset] = size */
  tmp = build2_loc (loc, MULT_EXPR, size_type_node,
		    TYPE_SIZE_UNIT (size_type_node), offset);
  tmp = build2_loc (loc, POINTER_PLUS_EXPR, TREE_TYPE (sizes_array),
		    sizes_array, tmp);
  gimple_seq seq2 = NULL;
  tmp = force_gimple_operand (tmp, &seq2, true, NULL_TREE);
  gimple_seq_add_seq (seq, seq2);
  tmp = build_fold_indirect_ref_loc (loc, tmp);
  gimplify_assign (tmp, size, seq);

  /* FIXME: tkind |= talign << talign_shift; */
  /* kinds_array[offset] = tkind. */
  tmp = build2_loc (loc, MULT_EXPR, size_type_node,
		    TYPE_SIZE_UNIT (short_unsigned_type_node), offset);
  tmp = build2_loc (loc, POINTER_PLUS_EXPR, TREE_TYPE (kinds_array),
		    kinds_array, tmp);
  seq2 = NULL;
  tmp = force_gimple_operand (tmp, &seq2, true, NULL_TREE);
  gimple_seq_add_seq (seq, seq2);
  tmp = build_fold_indirect_ref_loc (loc, tmp);
  gimplify_assign (tmp, build_int_cst (short_unsigned_type_node, tkind), seq);

  /* offset++ */
  tmp = build2_loc (loc, PLUS_EXPR, size_type_node, offset, one);
  gimplify_assign (offset, tmp, seq);

  /* sizes_array[offset] = bias (= 0).  */
  tmp = build2_loc (loc, MULT_EXPR, size_type_node,
		    TYPE_SIZE_UNIT (size_type_node), offset);
  tmp = build2_loc (loc, POINTER_PLUS_EXPR, TREE_TYPE (sizes_array),
		    sizes_array, tmp);
  seq2 = NULL;
  tmp = force_gimple_operand (tmp, &seq2, true, NULL_TREE);
  gimple_seq_add_seq (seq, seq2);
  tmp = build_fold_indirect_ref_loc (loc, tmp);
  gimplify_assign (tmp, build_zero_cst (size_type_node), seq);

  gcc_assert (gimple_code (ctx) == GIMPLE_OMP_TARGET);
  tkind = (gimple_omp_target_kind (ctx) == GF_OMP_TARGET_KIND_EXIT_DATA
	   ? GOMP_MAP_DETACH : GOMP_MAP_ATTACH);

  /* kinds_array[offset] = tkind. */
  tmp = build2_loc (loc, MULT_EXPR, size_type_node,
		    TYPE_SIZE_UNIT (short_unsigned_type_node), offset);
  tmp = build2_loc (loc, POINTER_PLUS_EXPR, TREE_TYPE (kinds_array),
		    kinds_array, tmp);
  seq2 = NULL;
  tmp = force_gimple_operand (tmp, &seq2, true, NULL_TREE);
  gimple_seq_add_seq (seq, seq2);
  tmp = build_fold_indirect_ref_loc (loc, tmp);
  gimplify_assign (tmp, build_int_cst (short_unsigned_type_node, tkind), seq);

  /* offset++ */
  tmp = build2_loc (loc, PLUS_EXPR, size_type_node, offset, one);
  gimplify_assign (offset, tmp, seq);
}

static void gfc_omp_deep_mapping_item (bool, bool, bool, location_t, tree,
				       tree *, unsigned HOST_WIDE_INT, tree,
				       tree, tree, tree, tree, tree,
				       gimple_seq *, const gimple *, bool *);

/* Map allocatable components.  */
static void
gfc_omp_deep_mapping_comps (bool is_cnt, location_t loc, tree decl,
			    tree *token, unsigned HOST_WIDE_INT tkind,
			    tree data_array, tree sizes_array, tree kinds_array,
			    tree offset_data, tree offset, tree num,
			    gimple_seq *seq, const gimple *ctx,
			    bool *poly_warned)
{
  tree type = TREE_TYPE (decl);
  if (TREE_CODE (type) != RECORD_TYPE)
    return;
  for (tree field = TYPE_FIELDS (type); field; field = DECL_CHAIN (field))
    {
      type = TREE_TYPE (field);
      if (gfc_is_polymorphic_nonptr (type)
	  || GFC_DECL_GET_SCALAR_ALLOCATABLE (field)
	  || (GFC_DESCRIPTOR_TYPE_P (type)
	      && GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_ALLOCATABLE))
	{
	  tree tmp = fold_build3_loc (loc, COMPONENT_REF, TREE_TYPE (field),
				      decl, field, NULL_TREE);
	  gfc_omp_deep_mapping_item (is_cnt, true, true, loc, tmp, token,
				     tkind, data_array, sizes_array,
				     kinds_array, offset_data, offset, num,
				     seq, ctx, poly_warned);
	}
      else if (GFC_DECL_GET_SCALAR_POINTER (field)
	       || GFC_DESCRIPTOR_TYPE_P (type))
	continue;
      else if (gfc_has_alloc_comps (TREE_TYPE (field), field, false))
	{
	  tree tmp = fold_build3_loc (loc, COMPONENT_REF, TREE_TYPE (field),
				      decl, field, NULL_TREE);
	  if (TREE_CODE (TREE_TYPE (tmp)) == ARRAY_TYPE)
	    gfc_omp_deep_mapping_item (is_cnt, false, false, loc, tmp,
				       token, tkind, data_array, sizes_array,
				       kinds_array, offset_data, offset, num,
				       seq, ctx, poly_warned);
	  else
	    gfc_omp_deep_mapping_comps (is_cnt, loc, tmp, token, tkind,
					data_array, sizes_array, kinds_array,
					offset_data, offset, num, seq, ctx,
					poly_warned);
	}
    }
}

static void
gfc_omp_gen_simple_loop (tree var, tree begin, tree end, enum tree_code cond,
			 tree step, location_t loc, gimple_seq *seq1,
			 gimple_seq *seq2)
{
  tree tmp;

  /* var = begin. */
  gimplify_assign (var, begin, seq1);

  /* Loop: for (var = begin; var <cond> end; var += step).  */
  tree label_loop = create_artificial_label (loc);
  tree label_cond = create_artificial_label (loc);

  gimplify_and_add (fold_build1_loc (loc, GOTO_EXPR, void_type_node,
				     label_cond), seq1);
  gimple_seq_add_stmt (seq1, gimple_build_label (label_loop));

  /* Everything above is seq1; place loop body here.  */

  /* End of loop body -> put into seq2.  */
  tmp = fold_build2_loc (loc, PLUS_EXPR, TREE_TYPE (var), var, step);
  gimplify_assign (var, tmp, seq2);
  gimple_seq_add_stmt (seq2, gimple_build_label (label_cond));
  tmp = fold_build2_loc (loc, cond, boolean_type_node, var, end);
  tmp = build3_v (COND_EXPR, tmp, build1_v (GOTO_EXPR, label_loop),
		  build_empty_stmt (loc));
  gimplify_and_add (tmp, seq2);
}

/* Return size variable with the size of an array.  */
static tree
gfc_omp_get_array_size (location_t loc, tree desc, gimple_seq *seq)
{
  tree tmp;
  gimple_seq seq1 = NULL, seq2 = NULL;
  tree size = build_decl (loc, VAR_DECL, create_tmp_var_name ("size"),
			  size_type_node);
  tree extent = build_decl (loc, VAR_DECL, create_tmp_var_name ("extent"),
			    gfc_array_index_type);
  tree idx = build_decl (loc, VAR_DECL, create_tmp_var_name ("idx"),
			 gfc_array_dim_rank_type);

  tree begin = gfc_rank_cst[0];
  tree end;
  if (GFC_TYPE_ARRAY_AKIND (TREE_TYPE (desc)) == GFC_ARRAY_ASSUMED_SHAPE_CONT
      || GFC_TYPE_ARRAY_AKIND (TREE_TYPE (desc)) == GFC_ARRAY_ASSUMED_SHAPE)
    end = gfc_conv_descriptor_rank_get (desc);
  else
    end = gfc_rank_cst[GFC_TYPE_ARRAY_RANK (TREE_TYPE (desc))];
  tree step = gfc_rank_cst[1];

  /* size = 0
     for (idx = 0; idx < rank; idx++)
       extent = gfc->dim[i].ubound - gfc->dim[i].lbound + 1
       if (extent < 0) extent = 0
	 size *= extent.  */
  gimplify_assign (size, build_int_cst (size_type_node, 1), seq);

  gfc_omp_gen_simple_loop (idx, begin, end, LT_EXPR, step, loc, &seq1, &seq2);
  gimple_seq_add_seq (seq, seq1);

  tmp = fold_build2_loc (loc, MINUS_EXPR, gfc_array_index_type,
			 gfc_conv_descriptor_ubound_get (desc, idx),
			 gfc_conv_descriptor_lbound_get (desc, idx));
  tmp = fold_build2_loc (loc, PLUS_EXPR, gfc_array_index_type,
			 tmp, gfc_index_one_node);
  gimplify_assign (extent, tmp, seq);
  tmp = fold_build2_loc (loc, LT_EXPR, boolean_type_node,
			 extent, gfc_index_zero_node);
  tmp = build3_v (COND_EXPR, tmp,
		  fold_build2_loc (loc, MODIFY_EXPR,
				   gfc_array_index_type,
				   extent, gfc_index_zero_node),
		  build_empty_stmt (loc));
  gimplify_and_add (tmp, seq);
  /* size *= extent.  */
  gimplify_assign (size, fold_build2_loc (loc, MULT_EXPR, size_type_node, size,
					  fold_convert (size_type_node,
							extent)), seq);
  gimple_seq_add_seq (seq, seq2);
  return size;
}

/* Generate loop to access every array element; takes addr of first element
   (decl's data comp); returns loop code in seq1 + seq2
   and the pointer to the element as return value.  */
static tree
gfc_omp_elmental_loop (location_t loc, tree decl, tree size, tree elem_len,
		       gimple_seq *seq1, gimple_seq *seq2)
{
  tree idx = build_decl (loc, VAR_DECL, create_tmp_var_name ("idx"),
			 size_type_node);
  tree begin = build_zero_cst (size_type_node);
  tree end = size;
  tree step = build_int_cst (size_type_node, 1);
  tree ptr;

  gfc_omp_gen_simple_loop (idx, begin, end, LT_EXPR, step, loc, seq1, seq2);

  tree type = TREE_TYPE (decl);
  if (POINTER_TYPE_P (type))
    {
      type = TREE_TYPE (type);
      gcc_assert (TREE_CODE (type) == ARRAY_TYPE);
      decl = fold_convert (build_pointer_type (TREE_TYPE (type)), decl);
    }
  else
    {
      gcc_assert (TREE_CODE (type) == ARRAY_TYPE);
      decl = build_fold_addr_expr_loc (loc, decl);
    }
  decl = fold_convert (build_pointer_type (TREE_TYPE (type)), decl);
  tree tmp = build2_loc (loc, MULT_EXPR, size_type_node, idx,
			 fold_convert (size_type_node, elem_len));
  ptr = build2_loc (loc, POINTER_PLUS_EXPR, TREE_TYPE (decl), decl, tmp);
  gimple_seq seq3 = NULL;
  ptr = force_gimple_operand (ptr, &seq3, true, NULL_TREE);
  gimple_seq_add_seq (seq1, seq3);

  return ptr;
}


/* If do_copy, copy data pointer and vptr (if applicable) as well.
   Otherwise, only handle allocatable components.
   do_copy == false can happen only with nonpolymorphic arguments
   to a copy clause.
   if (is_cnt) token ... offset is ignored and num is used, otherwise
   num is NULL_TREE and unused.  */

static void
gfc_omp_deep_mapping_item (bool is_cnt, bool do_copy, bool do_alloc_check,
			   location_t loc, tree decl, tree *token,
			   unsigned HOST_WIDE_INT tkind, tree data_array,
			   tree sizes_array, tree kinds_array, tree offset_data,
			   tree offset, tree num, gimple_seq *seq,
			   const gimple *ctx, bool *poly_warned)
{
  tree tmp;
  tree type = TREE_TYPE (decl);
  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);
  tree end_label = NULL_TREE;
  tree size = NULL_TREE, elem_len = NULL_TREE;

  bool poly = gfc_is_polymorphic_nonptr (type);
  if (poly && is_cnt && !*poly_warned)
    {
      if (gfc_is_unlimited_polymorphic_nonptr (type))
	error_at (loc,
		  "Mapping of unlimited polymorphic list item %qD is "
		  "unspecified behavior and unsupported", decl);

      else
	warning_at (loc, OPT_Wopenmp,
		    "Mapping of polymorphic list item %qD is "
		    "unspecified behavior", decl);
      *poly_warned = true;
    }
  if (do_alloc_check)
    {
      tree then_label = create_artificial_label (loc);
      end_label = create_artificial_label (loc);
      tmp = decl;
      if (TREE_CODE (TREE_TYPE (tmp)) == REFERENCE_TYPE
	  || (POINTER_TYPE_P (TREE_TYPE (tmp))
	      && (POINTER_TYPE_P (TREE_TYPE (TREE_TYPE (tmp)))
		  || GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (TREE_TYPE (tmp))))))
	tmp = build_fold_indirect_ref_loc (loc, tmp);
      if (poly)
	tmp = gfc_class_data_get (tmp);
      if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (tmp)))
	tmp = gfc_conv_descriptor_data_get (tmp);
      gimple_seq seq2 = NULL;
      tmp = force_gimple_operand (tmp, &seq2, true, NULL_TREE);
      gimple_seq_add_seq (seq, seq2);

      gimple_seq_add_stmt (seq,
			   gimple_build_cond (NE_EXPR, tmp, null_pointer_node,
					      then_label, end_label));
      gimple_seq_add_stmt (seq, gimple_build_label (then_label));
    }
  tree class_decl = decl;
  if (poly)
    {
      decl = gfc_class_data_get (decl);
      type = TREE_TYPE (decl);
    }
  if (POINTER_TYPE_P (TREE_TYPE (decl)))
    {
      decl = build_fold_indirect_ref (decl);
      type = TREE_TYPE (decl);
    }

  if (is_cnt && do_copy)
    {
      tree tmp = fold_build2_loc (loc, PLUS_EXPR, size_type_node,
				  num, build_int_cst (size_type_node, 1));
      gimplify_assign (num, tmp, seq);
    }
  else if (do_copy)
    {
      /* copy data pointer  */
      tree bytesize;
      if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl)))
	{
	  /* TODO: Optimization: Shouldn't this be an expr. const, except for
	     deferred-length strings. (Cf. also below).  */
	  elem_len = (poly ? gfc_class_vtab_size_get (class_decl)
			   : gfc_conv_descriptor_elem_len_get (decl));
	  tmp = (POINTER_TYPE_P (TREE_TYPE (decl))
		 ? build_fold_indirect_ref (decl) : decl);
	  size = gfc_omp_get_array_size (loc, tmp, seq);
	  bytesize = fold_build2_loc (loc, MULT_EXPR, size_type_node,
				      fold_convert (size_type_node, size),
				      fold_convert (size_type_node, elem_len));
	  tmp = gfc_conv_descriptor_data_get (decl);
	}
      else if (poly)
	{
	  tmp = decl;
	  bytesize = fold_convert (size_type_node,
				   gfc_class_vtab_size_get (class_decl));
	}
      else
	{
	  tmp = decl;
	  bytesize = TYPE_SIZE_UNIT (TREE_TYPE (decl));
	}
      unsigned HOST_WIDE_INT tkind2 = tkind;
      if (!is_cnt
	  && (tkind == GOMP_MAP_ALLOC
	      || (tkind == GOMP_MAP_FROM
		  && (gimple_omp_target_kind (ctx)
		      != GF_OMP_TARGET_KIND_EXIT_DATA)))
	  && gfc_omp_replace_alloc_by_to_mapping (TREE_TYPE (decl), decl, true))
	tkind2 = tkind == GOMP_MAP_ALLOC ? GOMP_MAP_TO : GOMP_MAP_TOFROM;

      gfc_omp_deep_mapping_map (tmp, bytesize, tkind2, loc, data_array,
				sizes_array, kinds_array, offset_data,
				offset, seq, ctx);
    }

  tmp = decl;
  if (POINTER_TYPE_P (TREE_TYPE (decl)))
    while (TREE_CODE (tmp) == COMPONENT_REF || TREE_CODE (tmp) == ARRAY_REF)
      tmp = TREE_OPERAND (tmp, TREE_CODE (tmp) == COMPONENT_REF ? 1 : 0);
  if (poly || gfc_has_alloc_comps (type, tmp, true))
    {
      gimple_seq seq2 = NULL;
      if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl)))
	{
	  if (elem_len == NULL_TREE)
	    {
	      elem_len = gfc_conv_descriptor_elem_len_get (decl);
	      size = fold_convert (size_type_node,
				   gfc_omp_get_array_size (loc, decl, seq));
	    }
	  decl = gfc_conv_descriptor_data_get (decl);
	  decl = gfc_omp_elmental_loop (loc, decl, size, elem_len, seq, &seq2);
	  decl = build_fold_indirect_ref_loc (loc, decl);
	}
      else if (TREE_CODE (TREE_TYPE (tmp)) == ARRAY_TYPE)
	{
	  type = TREE_TYPE (tmp);
	  /* FIXME: PR95868 - for var%str of deferred length, elem_len == 0;
	     len is stored as var%_str_length, but not in GFC_DECL_STRING_LEN
	     nor in TYPE_SIZE_UNIT as expression. */
	  elem_len = TYPE_SIZE_UNIT (TREE_TYPE (type));
	  size = fold_convert (size_type_node, GFC_TYPE_ARRAY_SIZE (type));
	  decl = gfc_omp_elmental_loop (loc, decl, size, elem_len, seq, &seq2);
	  decl = build_fold_indirect_ref_loc (loc, decl);
	}
      else if (POINTER_TYPE_P (TREE_TYPE (decl)))
	decl = build_fold_indirect_ref (decl);

      gfc_omp_deep_mapping_comps (is_cnt, loc, decl, token, tkind,
				  data_array, sizes_array, kinds_array,
				  offset_data, offset, num, seq, ctx,
				  poly_warned);
      gimple_seq_add_seq (seq, seq2);
    }
  if (end_label)
    gimple_seq_add_stmt (seq, gimple_build_label (end_label));
}


/* Which map types to check/handle for deep mapping.  */
static bool
gfc_omp_deep_map_kind_p (tree clause)
{
  switch (OMP_CLAUSE_CODE (clause))
    {
    case OMP_CLAUSE_MAP:
      break;
    case OMP_CLAUSE_FIRSTPRIVATE:
    case OMP_CLAUSE_TO:
    case OMP_CLAUSE_FROM:
      return true;
    default:
      gcc_unreachable ();
    }

  switch (OMP_CLAUSE_MAP_KIND (clause))
    {
    case GOMP_MAP_TO:
    case GOMP_MAP_FROM:
    case GOMP_MAP_TOFROM:
    case GOMP_MAP_ALWAYS_TO:
    case GOMP_MAP_ALWAYS_FROM:
    case GOMP_MAP_ALWAYS_TOFROM:
    case GOMP_MAP_ALWAYS_PRESENT_FROM:
    case GOMP_MAP_ALWAYS_PRESENT_TO:
    case GOMP_MAP_ALWAYS_PRESENT_TOFROM:
    case GOMP_MAP_FIRSTPRIVATE:
    case GOMP_MAP_ALLOC:
      return true;
    case GOMP_MAP_POINTER:
    case GOMP_MAP_TO_PSET:
    case GOMP_MAP_FORCE_PRESENT:
    case GOMP_MAP_DELETE:
    case GOMP_MAP_FORCE_DEVICEPTR:
    case GOMP_MAP_DEVICE_RESIDENT:
    case GOMP_MAP_LINK:
    case GOMP_MAP_IF_PRESENT:
    case GOMP_MAP_PRESENT_ALLOC:
    case GOMP_MAP_PRESENT_FROM:
    case GOMP_MAP_PRESENT_TO:
    case GOMP_MAP_PRESENT_TOFROM:
    case GOMP_MAP_FIRSTPRIVATE_INT:
    case GOMP_MAP_USE_DEVICE_PTR:
    case GOMP_MAP_ZERO_LEN_ARRAY_SECTION:
    case GOMP_MAP_FORCE_ALLOC:
    case GOMP_MAP_FORCE_TO:
    case GOMP_MAP_FORCE_FROM:
    case GOMP_MAP_FORCE_TOFROM:
    case GOMP_MAP_USE_DEVICE_PTR_IF_PRESENT:
    case GOMP_MAP_STRUCT:
    case GOMP_MAP_STRUCT_UNORD:
    case GOMP_MAP_ALWAYS_POINTER:
    case GOMP_MAP_POINTER_TO_ZERO_LENGTH_ARRAY_SECTION:
    case GOMP_MAP_DELETE_ZERO_LEN_ARRAY_SECTION:
    case GOMP_MAP_RELEASE:
    case GOMP_MAP_ATTACH:
    case GOMP_MAP_DETACH:
    case GOMP_MAP_FORCE_DETACH:
    case GOMP_MAP_ATTACH_ZERO_LENGTH_ARRAY_SECTION:
    case GOMP_MAP_FIRSTPRIVATE_POINTER:
    case GOMP_MAP_FIRSTPRIVATE_REFERENCE:
    case GOMP_MAP_ATTACH_DETACH:
      break;
    default:
      gcc_unreachable ();
    }
  return false;
}

/* Three OpenMP deep-mapping lang hooks: gfc_omp_deep_mapping{_p,_cnt,}.  */

/* Common check for gfc_omp_deep_mapping_p and gfc_omp_deep_mapping_do. */

static tree
gfc_omp_deep_mapping_int_p (const gimple *ctx, tree clause)
{
  if (is_gimple_omp_oacc (ctx) || !gfc_omp_deep_map_kind_p (clause))
    return NULL_TREE;
  tree decl = OMP_CLAUSE_DECL (clause);
  if (OMP_CLAUSE_SIZE (clause) != NULL_TREE
      && DECL_P (OMP_CLAUSE_SIZE (clause))
      && DECL_LANG_SPECIFIC (OMP_CLAUSE_SIZE (clause))
      && GFC_DECL_SAVED_DESCRIPTOR (OMP_CLAUSE_SIZE (clause)))
    /* Saved decl. */
    decl = GFC_DECL_SAVED_DESCRIPTOR (OMP_CLAUSE_SIZE (clause));
  else if (TREE_CODE (decl) == MEM_REF || TREE_CODE (decl) == INDIRECT_REF)
    /* The following can happen for, e.g., class(t) :: var(..)  */
    decl = TREE_OPERAND (decl, 0);
  if (TREE_CODE (decl) == INDIRECT_REF)
    /* The following can happen for, e.g., class(t) :: var(..)  */
    decl = TREE_OPERAND (decl, 0);
  if (DECL_P (decl)
      && DECL_LANG_SPECIFIC (decl)
      && GFC_DECL_SAVED_DESCRIPTOR (decl))
    decl = GFC_DECL_SAVED_DESCRIPTOR (decl);
  /* Handle map(to: var.desc) map([to/from/tofrom:] var.desc.data)
     to get proper map kind by skipping to the next item. */
  tree tmp = OMP_CLAUSE_CHAIN (clause);
  if (tmp != NULL_TREE
      && OMP_CLAUSE_CODE (tmp) == OMP_CLAUSE_CODE (clause)
      && OMP_CLAUSE_SIZE (tmp) != NULL_TREE
      && DECL_P (OMP_CLAUSE_SIZE (tmp))
      && DECL_LANG_SPECIFIC (OMP_CLAUSE_SIZE (tmp))
      && GFC_DECL_SAVED_DESCRIPTOR (OMP_CLAUSE_SIZE (tmp)) == decl)
    return NULL_TREE;
  if (DECL_P (decl)
      && DECL_LANG_SPECIFIC (decl)
      && GFC_DECL_SAVED_DESCRIPTOR (decl))
    decl = GFC_DECL_SAVED_DESCRIPTOR (decl);
  tree type = TREE_TYPE (decl);
  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);
  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);
  tmp = decl;
  while (TREE_CODE (tmp) == COMPONENT_REF || TREE_CODE (tmp) == ARRAY_REF)
    tmp = TREE_OPERAND (tmp, TREE_CODE (tmp) == COMPONENT_REF ? 1 : 0);
  if (!gfc_is_polymorphic_nonptr (type)
      && !gfc_has_alloc_comps (type, tmp, true))
    return NULL_TREE;
  return decl;
}

/* Return true if there is any deep mapping required, even if the number of
   mappings is known at compile time.  Deep mapping is required if the passed
   CLAUSE is a map clause and its OMP_CLAUSE_DECL refers to a derived-type with
   allocatable components. CTX is the statement that contains the CLAUSE.  */

bool
gfc_omp_deep_mapping_p (const gimple *ctx, tree clause)
{
  tree decl = gfc_omp_deep_mapping_int_p (ctx, clause);
  if (decl == NULL_TREE)
    return false;
  return true;
}

/* Handle gfc_omp_deep_mapping{,_cnt} */
static tree
gfc_omp_deep_mapping_do (bool is_cnt, const gimple *ctx, tree clause,
			 unsigned HOST_WIDE_INT tkind, tree data, tree sizes,
			 tree kinds, tree offset_data, tree offset,
			 gimple_seq *seq)
{
  tree num = NULL_TREE;
  location_t loc = OMP_CLAUSE_LOCATION (clause);
  tree decl = gfc_omp_deep_mapping_int_p (ctx, clause);
  bool poly_warned = false;
  if (decl == NULL_TREE)
    return NULL_TREE;
  /* Handle: map(alloc:dt%cmp [len: ptr_size]) map(tofrom: D.0123...),
     where GFC_DECL_SAVED_DESCRIPTOR(D.0123) is the same (here: dt%cmp).  */
  if (OMP_CLAUSE_CODE (clause) == OMP_CLAUSE_MAP
      && (OMP_CLAUSE_MAP_KIND (clause) == GOMP_MAP_ALLOC
	  || OMP_CLAUSE_MAP_KIND (clause) == GOMP_MAP_PRESENT_ALLOC))
    {
      tree c = clause;
      while ((c = OMP_CLAUSE_CHAIN (c)) != NULL_TREE)
	{
	  if (!gfc_omp_deep_map_kind_p (c))
	    continue;
	  tree d = gfc_omp_deep_mapping_int_p (ctx, c);
	  if (d != NULL_TREE && operand_equal_p (decl, d, 0))
	    return NULL_TREE;
	}
    }
  tree type = TREE_TYPE (decl);
  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);
  if (POINTER_TYPE_P (type))
    type = TREE_TYPE (type);
  bool poly = gfc_is_polymorphic_nonptr (type);

  if (is_cnt)
    {
      num = build_decl (loc, VAR_DECL,
			create_tmp_var_name ("n_deepmap"), size_type_node);
      tree tmp = fold_build2_loc (loc, MODIFY_EXPR, size_type_node, num,
				  build_int_cst (size_type_node, 0));
      gimple_add_tmp_var (num);
      gimplify_and_add (tmp, seq);
    }
  else
    gcc_assert (short_unsigned_type_node == TREE_TYPE (TREE_TYPE (kinds)));

  bool do_copy = poly;
  bool do_alloc_check = false;
  tree token = NULL_TREE;
  tree tmp = decl;
  if (poly)
    {
      tmp = TYPE_FIELDS (type);
      type = TREE_TYPE (tmp);
    }
  else
    while (TREE_CODE (tmp) == COMPONENT_REF || TREE_CODE (tmp) == ARRAY_REF)
      tmp = TREE_OPERAND (tmp, TREE_CODE (tmp) == COMPONENT_REF ? 1 : 0);
  if (TREE_CODE (tmp) == MEM_REF)
    tmp = TREE_OPERAND (tmp, 0);
  if (TREE_CODE (tmp) == SSA_NAME)
    {
      gimple *def_stmt = SSA_NAME_DEF_STMT (tmp);
      if (gimple_code (def_stmt) == GIMPLE_ASSIGN)
	{
	  tmp = gimple_assign_rhs1 (def_stmt);
	  if (poly)
	    {
	      tmp = TYPE_FIELDS (type);
	      type = TREE_TYPE (tmp);
	    }
	  else
	    while (TREE_CODE (tmp) == COMPONENT_REF
		   || TREE_CODE (tmp) == ARRAY_REF)
	      tmp = TREE_OPERAND (tmp,
				  TREE_CODE (tmp) == COMPONENT_REF ? 1 : 0);
	}
    }
  /* If the clause argument is nonallocatable, skip is-allocate check. */
  if (GFC_DECL_GET_SCALAR_ALLOCATABLE (tmp)
      || GFC_DECL_GET_SCALAR_POINTER (tmp)
      || (GFC_DESCRIPTOR_TYPE_P (type)
	  && (GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_ALLOCATABLE
	      || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_POINTER
	      || GFC_TYPE_ARRAY_AKIND (type) == GFC_ARRAY_POINTER_CONT)))
    do_alloc_check = true;

  if (!is_cnt
      && OMP_CLAUSE_CODE (clause) == OMP_CLAUSE_MAP
      && (tkind == GOMP_MAP_ALLOC
	  || (tkind == GOMP_MAP_FROM
	      && (gimple_omp_target_kind (ctx)
		  != GF_OMP_TARGET_KIND_EXIT_DATA)))
      && (poly || gfc_omp_replace_alloc_by_to_mapping (type, tmp, true)))
    OMP_CLAUSE_SET_MAP_KIND (clause, tkind == GOMP_MAP_ALLOC ? GOMP_MAP_TO
							     : GOMP_MAP_TOFROM);

  /* TODO: For map(a(:)), we know it is present & allocated.  */

  tree present = (DECL_P (decl) ? gfc_omp_check_optional_argument (decl, true)
				: NULL_TREE);
  if (POINTER_TYPE_P (TREE_TYPE (decl))
      && POINTER_TYPE_P (TREE_TYPE (TREE_TYPE (decl))))
    decl = build_fold_indirect_ref (decl);
  if (present)
    {
      tree then_label = create_artificial_label (loc);
      tree end_label = create_artificial_label (loc);
      gimple_seq seq2 = NULL;
      tmp = force_gimple_operand (present, &seq2, true, NULL_TREE);
      gimple_seq_add_seq (seq, seq2);
      gimple_seq_add_stmt (seq,
			   gimple_build_cond_from_tree (present,
							then_label, end_label));
      gimple_seq_add_stmt (seq, gimple_build_label (then_label));
      gfc_omp_deep_mapping_item (is_cnt, do_copy, do_alloc_check, loc, decl,
				 &token, tkind, data, sizes, kinds,
				 offset_data, offset, num, seq, ctx,
				 &poly_warned);
      gimple_seq_add_stmt (seq, gimple_build_label (end_label));
    }
  else
    gfc_omp_deep_mapping_item (is_cnt, do_copy, do_alloc_check, loc, decl,
			       &token, tkind, data, sizes, kinds, offset_data,
			       offset, num, seq, ctx, &poly_warned);
  /* Multiply by 2 as there are two mappings: data + pointer assign.  */
  if (is_cnt)
    gimplify_assign (num,
		     fold_build2_loc (loc, MULT_EXPR,
				      size_type_node, num,
				      build_int_cst (size_type_node, 2)), seq);
  return num;
}

/* Returns NULL_TREE if known that no deep mapping is required for the passed
   'map' CLAUSE, otherwise returns a size_type expression with the number of
   required data-mapping operations, which may be zero.  Deep mapping is
   required for allocatable components of derived types; the number of mapping
   operations depends on the allocation status, array sizes and the dynamic
   type.  CTX is the gimple statement that contains the map CLAUSE; the
   gimple code used for counting is added to SEQ.  */

tree
gfc_omp_deep_mapping_cnt (const gimple *ctx, tree clause, gimple_seq *seq)
{
  return gfc_omp_deep_mapping_do (true, ctx, clause, 0, NULL_TREE, NULL_TREE,
				  NULL_TREE, NULL_TREE, NULL_TREE, seq);
}

/* Handle the deep mapping for the passed map CLAUSE that is part of
   the gimple statement CTX by walking all allocated allocatable components
   and its allocatable components to add additional data-mapping operations.
   TKIND is the map-type/kind to be used. The generated code is added to
   SEQ – and the actual struct-field address used for mapping, the map size,
   and kind value to the arrays DATA, SIZES, and KINDS, respectively.
   OFFSET_DATA and OFFSET are size-type variables; the map operations are
   added at array index OFFSET_DATA for DATA and at array index OFFSET for
   SIZES/KINDS, incrementing the offsets after each assignment.  */

void
gfc_omp_deep_mapping (const gimple *ctx, tree clause,
		      unsigned HOST_WIDE_INT tkind, tree data,
		      tree sizes, tree kinds, tree offset_data, tree offset,
		      gimple_seq *seq)
{
  (void) gfc_omp_deep_mapping_do (false, ctx, clause, tkind, data, sizes, kinds,
				  offset_data, offset, seq);
}

/* Return true if DECL is a scalar variable (for the purpose of
   implicit firstprivatization/mapping). Only if 'ptr_alloc_ok.'
   is true, allocatables and pointers are permitted. */

bool
gfc_omp_scalar_p (tree decl, bool ptr_alloc_ok)
{
  tree type = TREE_TYPE (decl);

  if (gfc_omp_privatize_by_reference (decl))
    type = TREE_TYPE (type);

  if (GFC_DECL_GET_SCALAR_ALLOCATABLE (decl)
      || GFC_DECL_GET_SCALAR_POINTER (decl))
    {
      if (!ptr_alloc_ok)
	return false;
      if (POINTER_TYPE_P (type) && !VOID_TYPE_P (TREE_TYPE (type)))
	type = TREE_TYPE (type);
      /* Special case: pointer/allocatable dummy argument to an ENTRY
	 function, but only if not optional - as the optional case is
	 already handled by 'gfc_omp_privatize_by_reference' returning 'true'. */
      if (POINTER_TYPE_P (type) && !VOID_TYPE_P (TREE_TYPE (type)))
	type = TREE_TYPE (type);
    }
  if (GFC_ARRAY_TYPE_P (type) || GFC_CLASS_TYPE_P (type))
    return false;
  if ((TREE_CODE (type) == ARRAY_TYPE || TREE_CODE (type) == INTEGER_TYPE)
      && TYPE_STRING_FLAG (type))
    return false;
  if (INTEGRAL_TYPE_P (type)
      || SCALAR_FLOAT_TYPE_P (type)
      || COMPLEX_FLOAT_TYPE_P (type))
    return true;
  return false;
}


/* Return true if DECL is a scalar with target attribute but does not have the
   allocatable (or pointer) attribute (for the purpose of implicit mapping).  */

bool
gfc_omp_scalar_target_p (tree decl)
{
  return (DECL_P (decl) && GFC_DECL_GET_SCALAR_TARGET (decl)
	  && gfc_omp_scalar_p (decl, false));
}


/* Return true if DECL's DECL_VALUE_EXPR (if any) should be
   disregarded in OpenMP construct, because it is going to be
   remapped during OpenMP lowering.  SHARED is true if DECL
   is going to be shared, false if it is going to be privatized.  */

bool
gfc_omp_disregard_value_expr (tree decl, bool shared)
{
  if (GFC_DECL_COMMON_OR_EQUIV (decl)
      && DECL_HAS_VALUE_EXPR_P (decl))
    {
      tree value = DECL_VALUE_EXPR (decl);

      if (TREE_CODE (value) == COMPONENT_REF
	  && VAR_P (TREE_OPERAND (value, 0))
	  && GFC_DECL_COMMON_OR_EQUIV (TREE_OPERAND (value, 0)))
	{
	  /* If variable in COMMON or EQUIVALENCE is privatized, return
	     true, as just that variable is supposed to be privatized,
	     not the whole COMMON or whole EQUIVALENCE.
	     For shared variables in COMMON or EQUIVALENCE, let them be
	     gimplified to DECL_VALUE_EXPR, so that for multiple shared vars
	     from the same COMMON or EQUIVALENCE just one sharing of the
	     whole COMMON or EQUIVALENCE is enough.  */
	  return ! shared;
	}
    }

  if (GFC_DECL_RESULT (decl) && DECL_HAS_VALUE_EXPR_P (decl))
    return ! shared;

  return false;
}

/* Return true if DECL that is shared iff SHARED is true should
   be put into OMP_CLAUSE_PRIVATE with OMP_CLAUSE_PRIVATE_DEBUG
   flag set.  */

bool
gfc_omp_private_debug_clause (tree decl, bool shared)
{
  if (GFC_DECL_CRAY_POINTEE (decl))
    return true;

  if (GFC_DECL_COMMON_OR_EQUIV (decl)
      && DECL_HAS_VALUE_EXPR_P (decl))
    {
      tree value = DECL_VALUE_EXPR (decl);

      if (TREE_CODE (value) == COMPONENT_REF
	  && VAR_P (TREE_OPERAND (value, 0))
	  && GFC_DECL_COMMON_OR_EQUIV (TREE_OPERAND (value, 0)))
	return shared;
    }

  return false;
}

/* Register language specific type size variables as potentially OpenMP
   firstprivate variables.  */

void
gfc_omp_firstprivatize_type_sizes (struct gimplify_omp_ctx *ctx, tree type)
{
  if (GFC_ARRAY_TYPE_P (type) || GFC_DESCRIPTOR_TYPE_P (type))
    {
      int r;

      gcc_assert (TYPE_LANG_SPECIFIC (type) != NULL);
      for (r = 0; r < GFC_TYPE_ARRAY_RANK (type); r++)
	{
	  omp_firstprivatize_variable (ctx, GFC_TYPE_ARRAY_LBOUND (type, r));
	  omp_firstprivatize_variable (ctx, GFC_TYPE_ARRAY_UBOUND (type, r));
	  omp_firstprivatize_variable (ctx, GFC_TYPE_ARRAY_STRIDE (type, r));
	}
      omp_firstprivatize_variable (ctx, GFC_TYPE_ARRAY_SIZE (type));
      omp_firstprivatize_variable (ctx, GFC_TYPE_ARRAY_OFFSET (type));
    }
}


static inline tree
gfc_trans_add_clause (tree node, tree tail)
{
  OMP_CLAUSE_CHAIN (node) = tail;
  return node;
}

static tree
gfc_trans_omp_variable (gfc_symbol *sym, bool declare_simd)
{
  if (declare_simd)
    {
      int cnt = 0;
      gfc_symbol *proc_sym;
      gfc_formal_arglist *f;

      gcc_assert (sym->attr.dummy);
      proc_sym = sym->ns->proc_name;
      if (proc_sym->attr.entry_master)
	++cnt;
      if (gfc_return_by_reference (proc_sym))
	{
	  ++cnt;
	  if (proc_sym->ts.type == BT_CHARACTER)
	    ++cnt;
	}
      for (f = gfc_sym_get_dummy_args (proc_sym); f; f = f->next)
	if (f->sym == sym)
	  break;
	else if (f->sym)
	  ++cnt;
      gcc_assert (f);
      return build_int_cst (integer_type_node, cnt);
    }

  tree t = gfc_get_symbol_decl (sym);
  tree parent_decl;
  int parent_flag;
  bool return_value;
  bool alternate_entry;
  bool entry_master;

  return_value = sym->attr.function && sym->result == sym;
  alternate_entry = sym->attr.function && sym->attr.entry
		    && sym->result == sym;
  entry_master = sym->attr.result
		 && sym->ns->proc_name->attr.entry_master
		 && !gfc_return_by_reference (sym->ns->proc_name);
  parent_decl = current_function_decl
		? DECL_CONTEXT (current_function_decl) : NULL_TREE;

  if ((t == parent_decl && return_value)
       || (sym->ns && sym->ns->proc_name
	   && sym->ns->proc_name->backend_decl == parent_decl
	   && (alternate_entry || entry_master)))
    parent_flag = 1;
  else
    parent_flag = 0;

  /* Special case for assigning the return value of a function.
     Self recursive functions must have an explicit return value.  */
  if (return_value && (t == current_function_decl || parent_flag))
    t = gfc_get_fake_result_decl (sym, parent_flag);

  /* Similarly for alternate entry points.  */
  else if (alternate_entry
	   && (sym->ns->proc_name->backend_decl == current_function_decl
	       || parent_flag))
    {
      gfc_entry_list *el = NULL;

      for (el = sym->ns->entries; el; el = el->next)
	if (sym == el->sym)
	  {
	    t = gfc_get_fake_result_decl (sym, parent_flag);
	    break;
	  }
    }

  else if (entry_master
	   && (sym->ns->proc_name->backend_decl == current_function_decl
	       || parent_flag))
    t = gfc_get_fake_result_decl (sym, parent_flag);

  return t;
}

static tree
gfc_trans_omp_variable_list (enum omp_clause_code code,
			     gfc_omp_namelist *namelist, tree list,
			     bool declare_simd)
{
  /* PARAMETER (named constants) are excluded as OpenACC 3.4 permits them now
     as 'var' but permits compilers to ignore them.  In expressions, it should
     have been replaced by the value (and this function should not be called
     anyway) and for var-using clauses, they should just be skipped.  */
  for (; namelist != NULL; namelist = namelist->next)
    if ((namelist->sym->attr.referenced || declare_simd)
	&& namelist->sym->attr.flavor != FL_PARAMETER)
      {
	tree t = gfc_trans_omp_variable (namelist->sym, declare_simd);
	if (t != error_mark_node)
	  {
	    tree node;
	    node = build_omp_clause (input_location, code);
	    OMP_CLAUSE_DECL (node) = t;
	    list = gfc_trans_add_clause (node, list);

	    if (code == OMP_CLAUSE_LASTPRIVATE
		&& namelist->u.lastprivate_conditional)
	      OMP_CLAUSE_LASTPRIVATE_CONDITIONAL (node) = 1;
	  }
      }
  return list;
}

struct omp_udr_find_orig_data
{
  gfc_omp_udr *omp_udr;
  bool omp_orig_seen;
};

static int
omp_udr_find_orig (gfc_expr **e, int *walk_subtrees ATTRIBUTE_UNUSED,
		   void *data)
{
  struct omp_udr_find_orig_data *cd = (struct omp_udr_find_orig_data *) data;
  if ((*e)->expr_type == EXPR_VARIABLE
      && (*e)->symtree->n.sym == cd->omp_udr->omp_orig)
    cd->omp_orig_seen = true;

  return 0;
}

static void
gfc_trans_omp_array_reduction_or_udr (tree c, gfc_omp_namelist *n, locus where)
{
  gfc_symbol *sym = n->sym;
  gfc_symtree *root1 = NULL, *root2 = NULL, *root3 = NULL, *root4 = NULL;
  gfc_symtree *symtree1, *symtree2, *symtree3, *symtree4 = NULL;
  gfc_symbol init_val_sym, outer_sym, intrinsic_sym;
  gfc_symbol omp_var_copy[4];
  gfc_expr *e1, *e2, *e3, *e4;
  gfc_ref *ref;
  tree decl, backend_decl, stmt, type, outer_decl;
  locus old_loc = gfc_current_locus;
  const char *iname;
  bool t;
  gfc_omp_udr *udr = n->u2.udr ? n->u2.udr->udr : NULL;
  gfc_namespace *old_ns = gfc_current_ns;

  if (gfc_current_ns->proc_name
      && gfc_current_ns->proc_name->ns != gfc_current_ns)
    gfc_current_ns = gfc_current_ns->proc_name->ns;

  decl = OMP_CLAUSE_DECL (c);
  gfc_current_locus = where;
  type = TREE_TYPE (decl);
  outer_decl = create_tmp_var_raw (type);
  if (TREE_CODE (decl) == PARM_DECL
      && TREE_CODE (type) == REFERENCE_TYPE
      && GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (type))
      && GFC_TYPE_ARRAY_AKIND (TREE_TYPE (type)) == GFC_ARRAY_ALLOCATABLE)
    {
      decl = build_fold_indirect_ref (decl);
      type = TREE_TYPE (type);
    }

  /* Create a fake symbol for init value.  */
  memset (&init_val_sym, 0, sizeof (init_val_sym));
  init_val_sym.ns = sym->ns;
  init_val_sym.name = sym->name;
  init_val_sym.ts = sym->ts;
  init_val_sym.attr.referenced = 1;
  init_val_sym.declared_at = where;
  init_val_sym.attr.flavor = FL_VARIABLE;
  if (OMP_CLAUSE_REDUCTION_CODE (c) != ERROR_MARK)
    backend_decl = omp_reduction_init (c, gfc_sym_type (&init_val_sym));
  else if (udr->initializer_ns)
    backend_decl = NULL;
  else
    switch (sym->ts.type)
      {
      case BT_LOGICAL:
      case BT_INTEGER:
      case BT_REAL:
      case BT_COMPLEX:
	backend_decl = build_zero_cst (gfc_sym_type (&init_val_sym));
	break;
      default:
	backend_decl = NULL_TREE;
	break;
      }
  init_val_sym.backend_decl = backend_decl;

  /* Create a fake symbol for the outer array reference.  */
  outer_sym = *sym;
  if (sym->as)
    outer_sym.as = gfc_copy_array_spec (sym->as);
  outer_sym.attr.dummy = 0;
  outer_sym.attr.result = 0;
  outer_sym.attr.flavor = FL_VARIABLE;
  outer_sym.backend_decl = outer_decl;
  if (decl != OMP_CLAUSE_DECL (c))
    outer_sym.backend_decl = build_fold_indirect_ref (outer_decl);

  /* Create fake symtrees for it.  */
  symtree1 = gfc_new_symtree (&root1, sym->name);
  symtree1->n.sym = sym;
  gcc_assert (symtree1 == root1);

  symtree2 = gfc_new_symtree (&root2, sym->name);
  symtree2->n.sym = &init_val_sym;
  gcc_assert (symtree2 == root2);

  symtree3 = gfc_new_symtree (&root3, sym->name);
  symtree3->n.sym = &outer_sym;
  gcc_assert (symtree3 == root3);

  memset (omp_var_copy, 0, sizeof omp_var_copy);
  if (udr)
    {
      omp_var_copy[0] = *udr->omp_out;
      omp_var_copy[1] = *udr->omp_in;
      *udr->omp_out = outer_sym;
      *udr->omp_in = *sym;
      if (udr->initializer_ns)
	{
	  omp_var_copy[2] = *udr->omp_priv;
	  omp_var_copy[3] = *udr->omp_orig;
	  *udr->omp_priv = *sym;
	  *udr->omp_orig = outer_sym;
	}
    }

  /* Create expressions.  */
  e1 = gfc_get_expr ();
  e1->expr_type = EXPR_VARIABLE;
  e1->where = where;
  e1->symtree = symtree1;
  e1->ts = sym->ts;
  if (sym->attr.dimension)
    {
      e1->ref = ref = gfc_get_ref ();
      ref->type = REF_ARRAY;
      ref->u.ar.where = where;
      ref->u.ar.as = sym->as;
      ref->u.ar.type = AR_FULL;
      ref->u.ar.dimen = 0;
    }
  t = gfc_resolve_expr (e1);
  gcc_assert (t);

  e2 = NULL;
  if (backend_decl != NULL_TREE)
    {
      e2 = gfc_get_expr ();
      e2->expr_type = EXPR_VARIABLE;
      e2->where = where;
      e2->symtree = symtree2;
      e2->ts = sym->ts;
      t = gfc_resolve_expr (e2);
      gcc_assert (t);
    }
  else if (udr->initializer_ns == NULL)
    {
      gcc_assert (sym->ts.type == BT_DERIVED);
      e2 = gfc_default_initializer (&sym->ts);
      gcc_assert (e2);
      t = gfc_resolve_expr (e2);
      gcc_assert (t);
    }
  else if (n->u2.udr->initializer->op == EXEC_ASSIGN)
    {
      e2 = gfc_copy_expr (n->u2.udr->initializer->expr2);
      t = gfc_resolve_expr (e2);
      gcc_assert (t);
    }
  if (udr && udr->initializer_ns)
    {
      struct omp_udr_find_orig_data cd;
      cd.omp_udr = udr;
      cd.omp_orig_seen = false;
      gfc_code_walker (&n->u2.udr->initializer,
		       gfc_dummy_code_callback, omp_udr_find_orig, &cd);
      if (cd.omp_orig_seen)
	OMP_CLAUSE_REDUCTION_OMP_ORIG_REF (c) = 1;
    }

  e3 = gfc_copy_expr (e1);
  e3->symtree = symtree3;
  t = gfc_resolve_expr (e3);
  gcc_assert (t);

  iname = NULL;
  e4 = NULL;
  switch (OMP_CLAUSE_REDUCTION_CODE (c))
    {
    case PLUS_EXPR:
    case MINUS_EXPR:
      e4 = gfc_add (e3, e1);
      break;
    case MULT_EXPR:
      e4 = gfc_multiply (e3, e1);
      break;
    case TRUTH_ANDIF_EXPR:
      e4 = gfc_and (e3, e1);
      break;
    case TRUTH_ORIF_EXPR:
      e4 = gfc_or (e3, e1);
      break;
    case EQ_EXPR:
      e4 = gfc_eqv (e3, e1);
      break;
    case NE_EXPR:
      e4 = gfc_neqv (e3, e1);
      break;
    case MIN_EXPR:
      iname = "min";
      break;
    case MAX_EXPR:
      iname = "max";
      break;
    case BIT_AND_EXPR:
      iname = "iand";
      break;
    case BIT_IOR_EXPR:
      iname = "ior";
      break;
    case BIT_XOR_EXPR:
      iname = "ieor";
      break;
    case ERROR_MARK:
      if (n->u2.udr->combiner->op == EXEC_ASSIGN)
	{
	  gfc_free_expr (e3);
	  e3 = gfc_copy_expr (n->u2.udr->combiner->expr1);
	  e4 = gfc_copy_expr (n->u2.udr->combiner->expr2);
	  t = gfc_resolve_expr (e3);
	  gcc_assert (t);
	  t = gfc_resolve_expr (e4);
	  gcc_assert (t);
	}
      break;
    default:
      gcc_unreachable ();
    }
  if (iname != NULL)
    {
      memset (&intrinsic_sym, 0, sizeof (intrinsic_sym));
      intrinsic_sym.ns = sym->ns;
      intrinsic_sym.name = iname;
      intrinsic_sym.ts = sym->ts;
      intrinsic_sym.attr.referenced = 1;
      intrinsic_sym.attr.intrinsic = 1;
      intrinsic_sym.attr.function = 1;
      intrinsic_sym.attr.implicit_type = 1;
      intrinsic_sym.result = &intrinsic_sym;
      intrinsic_sym.declared_at = where;

      symtree4 = gfc_new_symtree (&root4, iname);
      symtree4->n.sym = &intrinsic_sym;
      gcc_assert (symtree4 == root4);

      e4 = gfc_get_expr ();
      e4->expr_type = EXPR_FUNCTION;
      e4->where = where;
      e4->symtree = symtree4;
      e4->value.function.actual = gfc_get_actual_arglist ();
      e4->value.function.actual->expr = e3;
      e4->value.function.actual->next = gfc_get_actual_arglist ();
      e4->value.function.actual->next->expr = e1;
    }
  if (OMP_CLAUSE_REDUCTION_CODE (c) != ERROR_MARK)
    {
      /* e1 and e3 have been stored as arguments of e4, avoid sharing.  */
      e1 = gfc_copy_expr (e1);
      e3 = gfc_copy_expr (e3);
      t = gfc_resolve_expr (e4);
      gcc_assert (t);
    }

  /* Create the init statement list.  */
  pushlevel ();
  if (e2)
    stmt = gfc_trans_assignment (e1, e2, false, false);
  else
    stmt = gfc_trans_call (n->u2.udr->initializer, false,
			   NULL_TREE, NULL_TREE, false);
  if (TREE_CODE (stmt) != BIND_EXPR)
    stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  else
    poplevel (0, 0);
  OMP_CLAUSE_REDUCTION_INIT (c) = stmt;

  /* Create the merge statement list.  */
  pushlevel ();
  if (e4)
    stmt = gfc_trans_assignment (e3, e4, false, true);
  else
    stmt = gfc_trans_call (n->u2.udr->combiner, false,
			   NULL_TREE, NULL_TREE, false);
  if (TREE_CODE (stmt) != BIND_EXPR)
    stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  else
    poplevel (0, 0);
  OMP_CLAUSE_REDUCTION_MERGE (c) = stmt;

  /* And stick the placeholder VAR_DECL into the clause as well.  */
  OMP_CLAUSE_REDUCTION_PLACEHOLDER (c) = outer_decl;

  gfc_current_locus = old_loc;

  gfc_free_expr (e1);
  if (e2)
    gfc_free_expr (e2);
  gfc_free_expr (e3);
  if (e4)
    gfc_free_expr (e4);
  free (symtree1);
  free (symtree2);
  free (symtree3);
  free (symtree4);
  if (outer_sym.as)
    gfc_free_array_spec (outer_sym.as);

  if (udr)
    {
      *udr->omp_out = omp_var_copy[0];
      *udr->omp_in = omp_var_copy[1];
      if (udr->initializer_ns)
	{
	  *udr->omp_priv = omp_var_copy[2];
	  *udr->omp_orig = omp_var_copy[3];
	}
    }

  gfc_current_ns = old_ns;
}

static tree
gfc_trans_omp_reduction_list (int kind, gfc_omp_namelist *namelist, tree list,
			      locus where, bool mark_addressable)
{
  omp_clause_code clause = OMP_CLAUSE_REDUCTION;
  switch (kind)
    {
    case OMP_LIST_REDUCTION:
    case OMP_LIST_REDUCTION_INSCAN:
    case OMP_LIST_REDUCTION_TASK:
      break;
    case OMP_LIST_IN_REDUCTION:
      clause = OMP_CLAUSE_IN_REDUCTION;
      break;
    case OMP_LIST_TASK_REDUCTION:
      clause = OMP_CLAUSE_TASK_REDUCTION;
      break;
    default:
      gcc_unreachable ();
    }
  for (; namelist != NULL; namelist = namelist->next)
    if (namelist->sym->attr.referenced)
      {
	tree t = gfc_trans_omp_variable (namelist->sym, false);
	if (t != error_mark_node)
	  {
	    tree node = build_omp_clause (gfc_get_location (&namelist->where),
					  clause);
	    OMP_CLAUSE_DECL (node) = t;
	    if (mark_addressable)
	      TREE_ADDRESSABLE (t) = 1;
	    if (kind == OMP_LIST_REDUCTION_INSCAN)
	      OMP_CLAUSE_REDUCTION_INSCAN (node) = 1;
	    if (kind == OMP_LIST_REDUCTION_TASK)
	      OMP_CLAUSE_REDUCTION_TASK (node) = 1;
	    switch (namelist->u.reduction_op)
	      {
	      case OMP_REDUCTION_PLUS:
		OMP_CLAUSE_REDUCTION_CODE (node) = PLUS_EXPR;
		break;
	      case OMP_REDUCTION_MINUS:
		OMP_CLAUSE_REDUCTION_CODE (node) = MINUS_EXPR;
		break;
	      case OMP_REDUCTION_TIMES:
		OMP_CLAUSE_REDUCTION_CODE (node) = MULT_EXPR;
		break;
	      case OMP_REDUCTION_AND:
		OMP_CLAUSE_REDUCTION_CODE (node) = TRUTH_ANDIF_EXPR;
		break;
	      case OMP_REDUCTION_OR:
		OMP_CLAUSE_REDUCTION_CODE (node) = TRUTH_ORIF_EXPR;
		break;
	      case OMP_REDUCTION_EQV:
		OMP_CLAUSE_REDUCTION_CODE (node) = EQ_EXPR;
		break;
	      case OMP_REDUCTION_NEQV:
		OMP_CLAUSE_REDUCTION_CODE (node) = NE_EXPR;
		break;
	      case OMP_REDUCTION_MAX:
		OMP_CLAUSE_REDUCTION_CODE (node) = MAX_EXPR;
		break;
	      case OMP_REDUCTION_MIN:
		OMP_CLAUSE_REDUCTION_CODE (node) = MIN_EXPR;
		break;
 	      case OMP_REDUCTION_IAND:
		OMP_CLAUSE_REDUCTION_CODE (node) = BIT_AND_EXPR;
		break;
 	      case OMP_REDUCTION_IOR:
		OMP_CLAUSE_REDUCTION_CODE (node) = BIT_IOR_EXPR;
		break;
 	      case OMP_REDUCTION_IEOR:
		OMP_CLAUSE_REDUCTION_CODE (node) = BIT_XOR_EXPR;
		break;
	      case OMP_REDUCTION_USER:
		OMP_CLAUSE_REDUCTION_CODE (node) = ERROR_MARK;
		break;
	      default:
		gcc_unreachable ();
	      }
	    if (namelist->sym->attr.dimension
		|| namelist->u.reduction_op == OMP_REDUCTION_USER
		|| namelist->sym->attr.allocatable)
	      gfc_trans_omp_array_reduction_or_udr (node, namelist, where);
	    list = gfc_trans_add_clause (node, list);
	  }
      }
  return list;
}

static inline tree
gfc_convert_expr_to_tree (stmtblock_t *block, gfc_expr *expr)
{
  gfc_se se;
  tree result;

  gfc_init_se (&se, NULL );
  gfc_conv_expr (&se, expr);
  gfc_add_block_to_block (block, &se.pre);
  result = gfc_evaluate_now (se.expr, block);
  gfc_add_block_to_block (block, &se.post);

  return result;
}

static vec<tree, va_heap, vl_embed> *doacross_steps;


/* Map an array section or array element.
   BLOCK will hold any output statements generated; if there are iterators,
     it's a block for the current iterator group.
   ORT is the OpenMP region type of the construct containing the map clause.
   N is the entry that appears in the clause namelist.  It may contain iterator
     variables.
   DECL is the base object associated with the namelist entry.  It can be an
     array descriptor, a bare array, or pointer to an array.
   ELEMENT is true for an array element, false for an array section.
   PTR_KIND is the map operation.
   NODE is an input operand representing the map clause.
   NODE2, NODE3, and NODE4 are output operands that will hold new map clauses
     generated by this function.  Not all of them are always needed.  NODE2
     is for an array descriptor object, NODE3 is for its data array, NODE4
     is for a pointer mapping.
   ITERATOR is a list of active iterator descriptors, chained through
     TREE_CHAIN.  */

static void
gfc_trans_omp_array_section (stmtblock_t *block, gfc_omp_region_type ort,
			     gfc_omp_namelist *n, tree decl, bool element,
			     gomp_map_kind ptr_kind, tree &node,
			     tree &node2, tree &node3, tree &node4,
			     tree iterator)
{
  bool openmp = (ort < GFC_ORT_ACC);
  bool omp_exit_data = (ort == GFC_ORT_OMP_EXIT_DATA);
  bool oacc_exit_data = (ort == GFC_ORT_ACC_EXIT_DATA);
  gfc_se se;
  /* PTR is the array expression from n->expr.  If iterators are this
     involved expression can involve iterator variables.  BASE points to the
     base array object obtained from DECL.  */
  tree ptr, base;
  tree elemsz = NULL_TREE;

  gfc_init_se (&se, NULL);
  if (element)
    {
      gfc_conv_expr_reference (&se, n->expr);
      gfc_add_block_to_block (block, &se.pre);
      ptr = se.expr;
    }
  else
    {
      gfc_conv_expr_descriptor (&se, n->expr);
      ptr = gfc_conv_array_data (se.expr);
    }
  if (n->expr->ts.type == BT_CHARACTER && n->expr->ts.deferred)
    {
      gcc_assert (se.string_length);
      tree len = gfc_evaluate_now (se.string_length, block);
      elemsz = gfc_get_char_type (n->expr->ts.kind);
      elemsz = TYPE_SIZE_UNIT (elemsz);
      elemsz = fold_build2 (MULT_EXPR, size_type_node,
			    fold_convert (size_type_node, len), elemsz);
    }
  if (element)
    {
      if (!elemsz)
	elemsz = TYPE_SIZE_UNIT (TREE_TYPE (TREE_TYPE (ptr)));
      OMP_CLAUSE_SIZE (node) = elemsz;
    }
  else
    {
      tree type = TREE_TYPE (se.expr);
      gfc_add_block_to_block (block, &se.pre);
      OMP_CLAUSE_SIZE (node) = gfc_full_array_size (block, se.expr,
						    GFC_TYPE_ARRAY_RANK (type));
      if (!elemsz)
	elemsz = TYPE_SIZE_UNIT (gfc_get_element_type (type));
      elemsz = fold_convert (gfc_array_index_type, elemsz);
      OMP_CLAUSE_SIZE (node) = fold_build2 (MULT_EXPR, gfc_array_index_type,
					    OMP_CLAUSE_SIZE (node), elemsz);
      if (n->expr->ts.type == BT_DERIVED
	  && n->expr->ts.u.derived->attr.alloc_comp)
	{
	  /* Save array descriptor for use in gfc_omp_deep_mapping{,_p,_cnt};
	     force evaluate to ensure that it is not gimplified + is a decl.  */
	  tree tmp = OMP_CLAUSE_SIZE (node);
	  tree var = gfc_create_var (TREE_TYPE (tmp), NULL);
	  gfc_add_modify_loc (input_location, block, var, tmp);
	  OMP_CLAUSE_SIZE (node) = var;
	  gfc_allocate_lang_decl (var);
	  GFC_DECL_SAVED_DESCRIPTOR (var) = se.expr;
	}
    }
  gcc_assert (se.post.head == NULL_TREE);
  gcc_assert (POINTER_TYPE_P (TREE_TYPE (ptr)));
  OMP_CLAUSE_DECL (node) = build_fold_indirect_ref (ptr);
  ptr = fold_convert (ptrdiff_type_node, ptr);

  if (POINTER_TYPE_P (TREE_TYPE (decl))
      && GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (TREE_TYPE (decl)))
      && ptr_kind == GOMP_MAP_POINTER
      && !omp_exit_data
      && OMP_CLAUSE_MAP_KIND (node) != GOMP_MAP_ATTACH
      && OMP_CLAUSE_MAP_KIND (node) != GOMP_MAP_DETACH
      && OMP_CLAUSE_MAP_KIND (node) != GOMP_MAP_RELEASE
      && OMP_CLAUSE_MAP_KIND (node) != GOMP_MAP_DELETE)

    {
      /* NODE4 is a newly-generated map clause for the pointer.  */
      node4 = build_omp_clause (input_location,
				OMP_CLAUSE_MAP);
      OMP_CLAUSE_SET_MAP_KIND (node4, GOMP_MAP_POINTER);
      OMP_CLAUSE_DECL (node4) = decl;
      OMP_CLAUSE_SIZE (node4) = size_int (0);
      /* Make DECL be the descriptor rather than the pointer to it.  */
      decl = build_fold_indirect_ref (decl);
    }
  else if (ptr_kind == GOMP_MAP_ALWAYS_POINTER
	   && n->expr->ts.type == BT_CHARACTER
	   && n->expr->ts.deferred)
    {
      gomp_map_kind map_kind;
      if (OMP_CLAUSE_MAP_KIND (node) == GOMP_MAP_DELETE)
	map_kind = OMP_CLAUSE_MAP_KIND (node);
      else if (omp_exit_data || OMP_CLAUSE_MAP_KIND (node) == GOMP_MAP_RELEASE)
	map_kind = GOMP_MAP_RELEASE;
      else
	map_kind = GOMP_MAP_TO;
      gcc_assert (se.string_length);
      node4 = build_omp_clause (input_location, OMP_CLAUSE_MAP);
      OMP_CLAUSE_SET_MAP_KIND (node4, map_kind);
      OMP_CLAUSE_DECL (node4) = se.string_length;
      OMP_CLAUSE_SIZE (node4) = TYPE_SIZE_UNIT (gfc_charlen_type_node);
    }
  if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl)))
    {
      tree type = TREE_TYPE (decl);
      base = gfc_conv_descriptor_data_get (decl);
      /* NODE2 is a newly-generated map clause for the array descriptor DECL.  */
      node2 = build_omp_clause (input_location, OMP_CLAUSE_MAP);
      OMP_CLAUSE_DECL (node2) = decl;
      OMP_CLAUSE_SIZE (node2) = TYPE_SIZE_UNIT (type);
      if (OMP_CLAUSE_MAP_KIND (node) == GOMP_MAP_DELETE
	  || OMP_CLAUSE_MAP_KIND (node) == GOMP_MAP_RELEASE
	  || omp_exit_data
	  || oacc_exit_data)
	{
	  gomp_map_kind map_kind
	    = OMP_CLAUSE_MAP_KIND (node) == GOMP_MAP_DELETE ? GOMP_MAP_DELETE
							    : GOMP_MAP_RELEASE;
	  OMP_CLAUSE_SET_MAP_KIND (node2, map_kind);
	  OMP_CLAUSE_RELEASE_DESCRIPTOR (node2) = 1;
	}
      else
	OMP_CLAUSE_SET_MAP_KIND (node2, GOMP_MAP_TO_PSET);
      /* NODE3 is a newly-generated map clause for the array data.  */
      node3 = build_omp_clause (input_location, OMP_CLAUSE_MAP);
      OMP_CLAUSE_SET_MAP_KIND (node3, ptr_kind);
      OMP_CLAUSE_DECL (node3) = gfc_conv_descriptor_data_get (decl);
      /* This purposely does not include GOMP_MAP_ALWAYS_POINTER.  The extra
	 cast prevents gimplify.cc from recognising it as being part of the
	 struct - and adding an 'alloc: for the 'desc.data' pointer, which
	 would break as the 'desc' (the descriptor) is also mapped
	 (see node4 above).  */
      if (ptr_kind == GOMP_MAP_ATTACH_DETACH && !openmp)
	STRIP_NOPS (OMP_CLAUSE_DECL (node3));
    }
  else  /* DECL is bare array or pointer to an array.  */
    {
      if (TREE_CODE (TREE_TYPE (decl)) == ARRAY_TYPE)
	{
	  tree offset;
	  base = build_fold_addr_expr (decl);
	  offset = fold_build2 (MINUS_EXPR, ptrdiff_type_node, ptr,
				fold_convert (ptrdiff_type_node, base));
	  offset = build2 (TRUNC_DIV_EXPR, ptrdiff_type_node,
			   offset, fold_convert (ptrdiff_type_node, elemsz));
	  offset = build4_loc (input_location, ARRAY_REF,
			       TREE_TYPE (TREE_TYPE (decl)),
			       decl, offset, NULL_TREE, NULL_TREE);
	  OMP_CLAUSE_DECL (node) = offset;

	  if (ptr_kind == GOMP_MAP_ATTACH_DETACH && openmp)
	    return;
	}
      else  /* DECL is a pointer.  */
	{
	  gcc_assert (POINTER_TYPE_P (TREE_TYPE (decl)));
	  base = decl;
	}
      node3 = build_omp_clause (input_location,
				OMP_CLAUSE_MAP);
      OMP_CLAUSE_SET_MAP_KIND (node3, ptr_kind);
      OMP_CLAUSE_DECL (node3) = decl;
    }

  /* FIXME: This is a broken hack.  The ptr expression is based on the
     namelist entry and can contain references to iterator variables, which
     are not yet set to their initial values when ptr is used.  This
     tries to replace instances of the iterator values with the initial values
     in ptr explicitly.  It's broken because the expansion of ptr can also
     add statements to the iterator block that also contain references to
     the uninitialized variables, and substituting those similarly breaks
     other things.  */
  base = fold_convert (ptrdiff_type_node, base);
  for (tree it = iterator; it; it = TREE_CHAIN (it))
    {
      ptr = simplify_replace_tree (ptr, OMP_ITERATOR_VAR (it),
				   OMP_ITERATOR_BEGIN (it));
      base = simplify_replace_tree (base, OMP_ITERATOR_VAR (it),
				    OMP_ITERATOR_BEGIN (it));
    }

  /* The OMP_CLAUSE_SIZE field for the array data map clause node3
     contains the initial offset of ptr from base, not the size.  */
  OMP_CLAUSE_SIZE (node3) = fold_build2 (MINUS_EXPR, ptrdiff_type_node,
					 ptr, base);
}

/* Construct a list of omp_iterator objects for the iterators specified
   in NS.  Initialization statements for the start/end/step expressions
   are added to OUTER_BLOCK.  BLOCK is the tree block that contains the
   iterator variable bindings.  */
static tree
handle_iterator (gfc_namespace *ns, stmtblock_t *outer_block, tree block)
{
  tree list = NULL_TREE;
  for (gfc_symbol *sym = ns->omp_affinity_iterators; sym; sym = sym->tlink)
    {
      gfc_constructor *c;
      gfc_se se;

      tree last = make_omp_iterator ();
      tree iter_var = gfc_get_symbol_decl (sym);
      tree type = TREE_TYPE (iter_var);
      OMP_ITERATOR_VAR (last) = iter_var;
      DECL_CHAIN (iter_var) = BLOCK_VARS (block);
      BLOCK_VARS (block) = iter_var;

      /* begin */
      c = gfc_constructor_first (sym->value->value.constructor);
      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, c->expr);
      gfc_add_block_to_block (outer_block, &se.pre);
      gfc_add_block_to_block (outer_block, &se.post);
      OMP_ITERATOR_BEGIN (last) = fold_convert (type,
						gfc_evaluate_now (se.expr,
								  outer_block));
      /* end */
      c = gfc_constructor_next (c);
      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, c->expr);
      gfc_add_block_to_block (outer_block, &se.pre);
      gfc_add_block_to_block (outer_block, &se.post);
      OMP_ITERATOR_END (last) = fold_convert (type,
					      gfc_evaluate_now (se.expr,
								outer_block));
      /* step */
      c = gfc_constructor_next (c);
      tree step;
      if (c)
	{
	  gfc_init_se (&se, NULL);
	  gfc_conv_expr (&se, c->expr);
	  gfc_add_block_to_block (outer_block, &se.pre);
	  gfc_add_block_to_block (outer_block, &se.post);
	  gfc_conv_expr (&se, c->expr);
	  step = fold_convert (type,
			       gfc_evaluate_now (se.expr,
						 outer_block));
	}
      else
	step = build_int_cst (type, 1);
      OMP_ITERATOR_STEP (last) = step;
      /* orig_step */
      OMP_ITERATOR_ORIG_STEP (last) = save_expr (step);
      TREE_CHAIN (last) = list;
      list = last;
    }
  return list;
}

/* Start an iterator group for the iterators in NS.  OUTER_BLOCK is the
   statement block to hold side-effects from evaluating the iterator
   start/end/step expressions, and ITER_BLOCK is set to a newly initialized
   block for the scope of the iterators.  TREE_BLOCK is set to a new
   tree BLOCK node to hold the iterator variables.  Returns the list of
   omp_iterator objects, as per handle_iterator above.  */
static tree
start_iterator_group (gfc_namespace *ns, stmtblock_t *outer_block,
		      stmtblock_t *iter_block, tree &tree_block)
{
  gfc_init_block (iter_block);
  tree_block = make_node (BLOCK);
  TREE_USED (tree_block) = 1;
  BLOCK_VARS (tree_block) = NULL_TREE;
  return handle_iterator (ns, outer_block, tree_block);
}

/* Finish an iterator group.  LIST identifies the namelist type for the
   clause.  ITER_BLOCK is the statement block within the scope of the
   iterators, and TREE_BLOCK is the block for the iterator variables.
   ITERATOR is the list of omp_iterator objects as previously returned by
   start_iterator_group.  OMP_CLAUSES is the list of clauses the iterators
   apply to, ending at PREV_CLAUSES.  */
static void
finish_iterator_group (int list, stmtblock_t *iter_block, tree tree_block,
		       tree iterator, tree omp_clauses, tree prev_clauses)
{
  gcc_assert (iterator);
  BLOCK_SUBBLOCKS (tree_block) = gfc_finish_block (iter_block);
  OMP_ITERATOR_BLOCK (iterator) = tree_block;
  for (tree c = omp_clauses; c != prev_clauses; c = OMP_CLAUSE_CHAIN (c))
    switch (list)
      {
      case OMP_LIST_AFFINITY:
      case OMP_LIST_DEPEND:
	OMP_CLAUSE_DECL (c) = build_tree_list (iterator, OMP_CLAUSE_DECL (c));
	break;
      case OMP_LIST_MAP:
	if (OMP_CLAUSE_MAP_KIND (c) != GOMP_MAP_FIRSTPRIVATE_POINTER
	    && OMP_CLAUSE_MAP_KIND (c) != GOMP_MAP_FIRSTPRIVATE_REFERENCE)
	  OMP_CLAUSE_ITERATORS (c) = iterator;
	break;
      case OMP_LIST_TO:
      case OMP_LIST_FROM:
      case OMP_LIST_CACHE:
	OMP_CLAUSE_ITERATORS (c) = iterator;
	break;
      default:
	gcc_unreachable ();
      }
}

/* To alleviate quadratic behaviour in checking each entry of a
   gfc_omp_namelist against every other entry, we build a hashtable indexed by
   gfc_symbol pointer, which we can use in the usual case that a map
   expression has a symbol as its root term.  Return a namelist based on the
   root symbol used by N, building a new table in SYM_ROOTED_NL using the
   gfc_omp_namelist N2 (all clauses) if we haven't done so already.  */

static gfc_omp_namelist *
get_symbol_rooted_namelist (hash_map<gfc_symbol *,
				     gfc_omp_namelist *> *&sym_rooted_nl,
			    gfc_omp_namelist *n,
			    gfc_omp_namelist *n2, bool *sym_based)
{
  /* Early-out if we have a NULL clause list (e.g. for OpenACC).  */
  if (!n2)
    return NULL;

  gfc_symbol *use_sym = NULL;

  /* We're only interested in cases where we have an expression, e.g. a
     component access.  */
  if (n->expr && n->expr->expr_type == EXPR_VARIABLE && n->expr->symtree)
    use_sym = n->expr->symtree->n.sym;

  *sym_based = false;

  if (!use_sym)
    return n2;

  if (!sym_rooted_nl)
    {
      sym_rooted_nl = new hash_map<gfc_symbol *, gfc_omp_namelist *> ();

      for (; n2 != NULL; n2 = n2->next)
	{
	  if (!n2->expr
	      || n2->expr->expr_type != EXPR_VARIABLE
	      || !n2->expr->symtree)
	    continue;

	  gfc_omp_namelist *nl_copy = gfc_get_omp_namelist ();
	  memcpy (nl_copy, n2, sizeof *nl_copy);
	  nl_copy->u2.duplicate_of = n2;
	  nl_copy->next = NULL;

	  gfc_symbol *idx_sym = n2->expr->symtree->n.sym;

	  bool existed;
	  gfc_omp_namelist *&entry
	    = sym_rooted_nl->get_or_insert (idx_sym, &existed);
	  if (existed)
	    nl_copy->next = entry;
	  entry = nl_copy;
	}
    }

  gfc_omp_namelist **n2_sym = sym_rooted_nl->get (use_sym);

  if (n2_sym)
    {
      *sym_based = true;
      return *n2_sym;
    }

  return NULL;
}

/* Helper function for gfc_trans_omp_clauses.  Adjust existing and create new
   map nodes for derived-type component array descriptors. Return true if the
   mapping has to be dropped.  */

static bool
gfc_map_array_descriptor (
  tree &node, tree &node2, tree &node3, tree &node4, tree descr, bool openacc,
  location_t map_loc, stmtblock_t *block, gfc_omp_region_type ort,
  gfc_omp_namelist *n,
  hash_map<gfc_symbol *, gfc_omp_namelist *> *&sym_rooted_nl, gfc_se se,
  gfc_omp_clauses *clauses, bool mid_desc_p)
{
  tree type = TREE_TYPE (descr);
  tree ptr = gfc_conv_descriptor_data_get (descr);
  ptr = build_fold_indirect_ref (ptr);
  OMP_CLAUSE_DECL (node) = ptr;
  int rank = GFC_TYPE_ARRAY_RANK (type);
  OMP_CLAUSE_SIZE (node) = gfc_full_array_size (block, descr, rank);
  tree elemsz = TYPE_SIZE_UNIT (gfc_get_element_type (type));

  gomp_map_kind map_kind = OMP_CLAUSE_MAP_KIND (node);
  if (GOMP_MAP_COPY_TO_P (map_kind) || map_kind == GOMP_MAP_ALLOC)
    {
      if (mid_desc_p)
	{
	  /* For an intermediate descriptor, the pointee (i.e. the actual array
	     content) is mapped in a separate set of nodes. This ALLOC is only
	     emitted to comply with the group layout expected by the gimplifier.
	    */
	  OMP_CLAUSE_SET_MAP_KIND (node, GOMP_MAP_ALLOC);
	  OMP_CLAUSE_SIZE (node) = size_zero_node;
	  OMP_CLAUSE_MAP_GIMPLE_ONLY (node) = 1;
	}
      else
	map_kind
	  = ((GOMP_MAP_ALWAYS_P (map_kind) || gfc_expr_attr (n->expr).pointer)
	       ? GOMP_MAP_ALWAYS_TO
	       : GOMP_MAP_TO);
    }
  else if (map_kind == GOMP_MAP_RELEASE || map_kind == GOMP_MAP_DELETE)
    ;
  else if (ort == GFC_ORT_OMP_EXIT_DATA || ort == GFC_ORT_ACC_EXIT_DATA)
    map_kind = GOMP_MAP_RELEASE;
  else if (mid_desc_p)
    {
      /* For an intermediate descriptor, the pointee (i.e. the actual array
	 content) is mapped in a separate set of nodes. This ALLOC is only
	 emitted to comply with the group layout expected by the gimplifier.  */
      OMP_CLAUSE_SET_MAP_KIND (node, GOMP_MAP_ALLOC);
      OMP_CLAUSE_SIZE (node) = size_zero_node;
      OMP_CLAUSE_MAP_GIMPLE_ONLY (node) = 1;
    }
  else
    map_kind = GOMP_MAP_ALLOC;

  if (!openacc && n->expr->ts.type == BT_CHARACTER && n->expr->ts.deferred)
    {
      gcc_assert (se.string_length);
      tree len = fold_convert (size_type_node, se.string_length);
      elemsz = gfc_get_char_type (n->expr->ts.kind);
      elemsz = TYPE_SIZE_UNIT (elemsz);
      elemsz = fold_build2 (MULT_EXPR, size_type_node, len, elemsz);
      node4 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
      OMP_CLAUSE_SET_MAP_KIND (node4, map_kind);
      OMP_CLAUSE_DECL (node4) = se.string_length;
      OMP_CLAUSE_SIZE (node4) = TYPE_SIZE_UNIT (gfc_charlen_type_node);
    }
  elemsz = fold_convert (gfc_array_index_type, elemsz);
  OMP_CLAUSE_SIZE (node) = fold_build2 (MULT_EXPR, gfc_array_index_type,
					OMP_CLAUSE_SIZE (node), elemsz);

  node2 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
  if (map_kind == GOMP_MAP_RELEASE || map_kind == GOMP_MAP_DELETE)
    {
      OMP_CLAUSE_SET_MAP_KIND (node2, map_kind);
      OMP_CLAUSE_RELEASE_DESCRIPTOR (node2) = 1;
    }
  else
    OMP_CLAUSE_SET_MAP_KIND (node2, GOMP_MAP_TO_PSET);
  OMP_CLAUSE_DECL (node2) = descr;
  OMP_CLAUSE_SIZE (node2) = TYPE_SIZE_UNIT (type);

  if (!openacc)
    {
      if (n->expr->ts.type == BT_DERIVED
	  && n->expr->ts.u.derived->attr.alloc_comp)
	{
	  /* Save array descriptor for use
	     in gfc_omp_deep_mapping{,_p,_cnt}; force
	     evaluate to ensure that it is
	     not gimplified + is a decl.  */
	  tree tmp = OMP_CLAUSE_SIZE (node);
	  tree var = gfc_create_var (TREE_TYPE (tmp), NULL);
	  gfc_add_modify_loc (map_loc, block, var, tmp);
	  OMP_CLAUSE_SIZE (node) = var;
	  gfc_allocate_lang_decl (var);
	  GFC_DECL_SAVED_DESCRIPTOR (var) = descr;
	}

      /* If we don't have a mapping of a smaller part
	  of the array -- or we can't prove that we do
	  statically -- set this flag.  If there is a
	  mapping of a smaller part of the array after
	  all, this will turn into a no-op at
	  runtime.  */
      OMP_CLAUSE_MAP_RUNTIME_IMPLICIT_P (node) = 1;

      bool drop_mapping = false;

      if (!mid_desc_p)
	{
	  gfc_omp_namelist *n2 = clauses->lists[OMP_LIST_MAP];

	  bool sym_based;
	  n2 = get_symbol_rooted_namelist (sym_rooted_nl, n, n2, &sym_based);

	  for (; n2 != NULL; n2 = n2->next)
	    {
	      if ((!sym_based && n == n2)
		  || (sym_based && n == n2->u2.duplicate_of) || !n2->expr)
		continue;

	      if (!gfc_omp_expr_prefix_same (n->expr, n2->expr))
		continue;

	      gfc_ref *ref1 = n->expr->ref;
	      gfc_ref *ref2 = n2->expr->ref;

	      /* We know ref1 and ref2 overlap.  We're
		 interested in whether ref2 describes a
		 smaller part of the array than ref1, which
		 we already know refers to the full
		 array.  */

	      while (ref1->next && ref2->next)
		{
		  ref1 = ref1->next;
		  ref2 = ref2->next;
		}

	      if (ref2->next
		  || (ref2->type == REF_ARRAY
		      && (ref2->u.ar.type == AR_ELEMENT
			  || (ref2->u.ar.type == AR_SECTION))))
		{
		  drop_mapping = true;
		  break;
		}
	    }
	  if (drop_mapping)
	    return true;
	}
    }

  if (mid_desc_p && GOMP_MAP_COPY_FROM_P (OMP_CLAUSE_MAP_KIND (node)))
    node = NULL_TREE;

  node3 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
  OMP_CLAUSE_SET_MAP_KIND (node3, GOMP_MAP_ATTACH_DETACH);
  OMP_CLAUSE_DECL (node3) = gfc_conv_descriptor_data_get (descr);
  /* Similar to gfc_trans_omp_array_section (details
     there), we add/keep the cast for OpenMP to prevent
     that an 'alloc:' gets added for node3 ('desc.data')
     as that is part of the whole descriptor (node3).
     TODO: Remove once the ME handles this properly.  */
  if (!openacc)
    OMP_CLAUSE_DECL (node3) = fold_convert (TREE_TYPE (TREE_OPERAND (ptr, 0)),
					    OMP_CLAUSE_DECL (node3));
  else
    STRIP_NOPS (OMP_CLAUSE_DECL (node3));
  OMP_CLAUSE_SIZE (node3) = size_zero_node;
  if (mid_desc_p)
    OMP_CLAUSE_MAP_SIZE_NEEDS_ADJUSTMENT (node3) = 1;

  return false;
}

static tree
gfc_trans_omp_clauses (stmtblock_t *block, gfc_omp_clauses *clauses,
		       locus where, gfc_omp_region_type ort = GFC_ORT_OMP)
{
  bool declare_simd = (ort == GFC_ORT_OMP_DECLARE_SIMD);
  bool openacc = (ort >= GFC_ORT_ACC);
  bool omp_exit_data = (ort == GFC_ORT_OMP_EXIT_DATA);
  tree omp_clauses = NULL_TREE, prev_clauses, chunk_size, c;
  tree iterator = NULL_TREE;
  tree tree_block = NULL_TREE;
  stmtblock_t iter_block;
  int list, ifc;
  enum omp_clause_code clause_code;
  gfc_omp_namelist *prev = NULL;
  gfc_se se;
  auto_vec<gfc_symbol *> descriptors;

  if (clauses == NULL)
    return NULL_TREE;

  hash_map<gfc_symbol *, gfc_omp_namelist *> *sym_rooted_nl = NULL;

  for (list = 0; list < OMP_LIST_NUM; list++)
    {
      gfc_omp_namelist *n = clauses->lists[list];

      if (n == NULL)
	continue;
      switch (list)
	{
	case OMP_LIST_REDUCTION:
	case OMP_LIST_REDUCTION_INSCAN:
	case OMP_LIST_REDUCTION_TASK:
	case OMP_LIST_IN_REDUCTION:
	case OMP_LIST_TASK_REDUCTION:
	  /* An OpenACC async clause indicates the need to set reduction
	     arguments addressable, to allow asynchronous copy-out.  */
	  omp_clauses = gfc_trans_omp_reduction_list (list, n, omp_clauses,
						      where, clauses->async);
	  break;
	case OMP_LIST_PRIVATE:
	  clause_code = OMP_CLAUSE_PRIVATE;
	  goto add_clause;
	case OMP_LIST_SHARED:
	  clause_code = OMP_CLAUSE_SHARED;
	  goto add_clause;
	case OMP_LIST_FIRSTPRIVATE:
	  clause_code = OMP_CLAUSE_FIRSTPRIVATE;
	  goto add_clause;
	case OMP_LIST_LASTPRIVATE:
	  clause_code = OMP_CLAUSE_LASTPRIVATE;
	  goto add_clause;
	case OMP_LIST_COPYIN:
	  clause_code = OMP_CLAUSE_COPYIN;
	  goto add_clause;
	case OMP_LIST_COPYPRIVATE:
	  clause_code = OMP_CLAUSE_COPYPRIVATE;
	  goto add_clause;
	case OMP_LIST_UNIFORM:
	  clause_code = OMP_CLAUSE_UNIFORM;
	  goto add_clause;
	case OMP_LIST_USE_DEVICE:
	case OMP_LIST_USE_DEVICE_PTR:
	  clause_code = OMP_CLAUSE_USE_DEVICE_PTR;
	  goto add_clause;
	case OMP_LIST_USE_DEVICE_ADDR:
	  clause_code = OMP_CLAUSE_USE_DEVICE_ADDR;
	  goto add_clause;
	case OMP_LIST_IS_DEVICE_PTR:
	  clause_code = OMP_CLAUSE_IS_DEVICE_PTR;
	  goto add_clause;
	case OMP_LIST_HAS_DEVICE_ADDR:
	  clause_code = OMP_CLAUSE_HAS_DEVICE_ADDR;
	  goto add_clause;
	case OMP_LIST_NONTEMPORAL:
	  clause_code = OMP_CLAUSE_NONTEMPORAL;
	  goto add_clause;
	case OMP_LIST_SCAN_IN:
	  clause_code = OMP_CLAUSE_INCLUSIVE;
	  goto add_clause;
	case OMP_LIST_SCAN_EX:
	  clause_code = OMP_CLAUSE_EXCLUSIVE;
	  goto add_clause;
	case OMP_LIST_USE:
	  clause_code = OMP_CLAUSE_USE;
	  goto add_clause;
	case OMP_LIST_INTEROP:
	  clause_code = OMP_CLAUSE_INTEROP;
	  goto add_clause;

	add_clause:
	  omp_clauses
	    = gfc_trans_omp_variable_list (clause_code, n, omp_clauses,
					   declare_simd);
	  break;

	case OMP_LIST_DESTROY:
	  for (; n != NULL; n = n->next)
	    if (n->sym->attr.referenced)
	      {
		tree t = gfc_trans_omp_variable (n->sym, declare_simd);
		if (t != error_mark_node)
		  {
		    tree node
		      = build_omp_clause (input_location, OMP_CLAUSE_DESTROY);
		    OMP_CLAUSE_DECL (node) = t;
		    TREE_ADDRESSABLE (OMP_CLAUSE_DECL (node)) = 1;
		    omp_clauses = gfc_trans_add_clause (node, omp_clauses);
		  }
	      }
	  break;

	case OMP_LIST_INIT:
	  {
	    tree pref_type = NULL_TREE;
	    const char *last = NULL;
	    for (; n != NULL; n = n->next)
	      if (n->sym->attr.referenced)
		{
		  tree t = gfc_trans_omp_variable (n->sym, false);
		  if (t == error_mark_node)
		    continue;
		  tree node = build_omp_clause (input_location,
						OMP_CLAUSE_INIT);
		  OMP_CLAUSE_DECL (node) = t;
		  TREE_ADDRESSABLE (OMP_CLAUSE_DECL (node)) = 1;
		  if (n->u.init.target)
		    OMP_CLAUSE_INIT_TARGET (node) = 1;
		  if (n->u.init.targetsync)
		    OMP_CLAUSE_INIT_TARGETSYNC (node) = 1;
		  if (last != n->u2.init_interop)
		    {
		      last = n->u2.init_interop;
		      if (n->u2.init_interop == NULL)
			pref_type = NULL_TREE;
		      else
			{
			  pref_type = build_string (n->u.init.len,
						    n->u2.init_interop);
			  TREE_TYPE (pref_type)
			    = build_array_type_nelts (unsigned_char_type_node,
						      n->u.init.len);
			}
		    }
		  OMP_CLAUSE_INIT_PREFER_TYPE (node) = pref_type;
		  omp_clauses = gfc_trans_add_clause (node, omp_clauses);
		}
	    break;
	  }

	case OMP_LIST_ALIGNED:
	  for (; n != NULL; n = n->next)
	    if (n->sym->attr.referenced || declare_simd)
	      {
		tree t = gfc_trans_omp_variable (n->sym, declare_simd);
		if (t != error_mark_node)
		  {
		    tree node = build_omp_clause (input_location,
						  OMP_CLAUSE_ALIGNED);
		    OMP_CLAUSE_DECL (node) = t;
		    if (n->expr)
		      {
			tree alignment_var;

			if (declare_simd)
			  alignment_var = gfc_conv_constant_to_tree (n->expr);
			else
			  {
			    gfc_init_se (&se, NULL);
			    gfc_conv_expr (&se, n->expr);
			    gfc_add_block_to_block (block, &se.pre);
			    alignment_var = gfc_evaluate_now (se.expr, block);
			    gfc_add_block_to_block (block, &se.post);
			  }
			OMP_CLAUSE_ALIGNED_ALIGNMENT (node) = alignment_var;
		      }
		    omp_clauses = gfc_trans_add_clause (node, omp_clauses);
		  }
	      }
	  break;
	case OMP_LIST_ALLOCATE:
	  {
	    tree allocator_ = NULL_TREE;
	    gfc_expr *alloc_expr = NULL;
	    for (; n != NULL; n = n->next)
	      if (n->sym->attr.referenced)
		{
		  tree t = gfc_trans_omp_variable (n->sym, false);
		  if (t != error_mark_node)
		    {
		      tree node = build_omp_clause (input_location,
						    OMP_CLAUSE_ALLOCATE);
		      OMP_CLAUSE_DECL (node) = t;
		      if (n->u2.allocator)
			{
			  if (alloc_expr != n->u2.allocator)
			    {
			      gfc_init_se (&se, NULL);
			      gfc_conv_expr (&se, n->u2.allocator);
			      gfc_add_block_to_block (block, &se.pre);
			      t = se.expr;
			      if (DECL_P (t) && se.post.head == NULL_TREE)
				allocator_ = (POINTER_TYPE_P (TREE_TYPE (t))
					      ? build_fold_indirect_ref (t): t);
			      else
				allocator_ = gfc_evaluate_now (t, block);
			      gfc_add_block_to_block (block, &se.post);
			    }
			  OMP_CLAUSE_ALLOCATE_ALLOCATOR (node) = allocator_;
			}
		      alloc_expr = n->u2.allocator;
		      if (n->u.align)
			{
			  tree align_;
			  gfc_init_se (&se, NULL);
			  gfc_conv_expr (&se, n->u.align);
			  gcc_assert (CONSTANT_CLASS_P (se.expr)
				      && se.pre.head == NULL
				      && se.post.head == NULL);
			  align_ = se.expr;
			  OMP_CLAUSE_ALLOCATE_ALIGN (node) = align_;
			}
		      omp_clauses = gfc_trans_add_clause (node, omp_clauses);
		    }
		}
	      else
		alloc_expr = n->u2.allocator;
	    }
	  break;
	case OMP_LIST_LINEAR:
	  {
	    gfc_expr *last_step_expr = NULL;
	    tree last_step = NULL_TREE;
	    bool last_step_parm = false;

	    for (; n != NULL; n = n->next)
	      {
		if (n->expr)
		  {
		    last_step_expr = n->expr;
		    last_step = NULL_TREE;
		    last_step_parm = false;
		  }
		if (n->sym->attr.referenced || declare_simd)
		  {
		    tree t = gfc_trans_omp_variable (n->sym, declare_simd);
		    if (t != error_mark_node)
		      {
			tree node = build_omp_clause (input_location,
						      OMP_CLAUSE_LINEAR);
			OMP_CLAUSE_DECL (node) = t;
			omp_clause_linear_kind kind;
			switch (n->u.linear.op)
			  {
			  case OMP_LINEAR_DEFAULT:
			    kind = OMP_CLAUSE_LINEAR_DEFAULT;
			    break;
			  case OMP_LINEAR_REF:
			    kind = OMP_CLAUSE_LINEAR_REF;
			    break;
			  case OMP_LINEAR_VAL:
			    kind = OMP_CLAUSE_LINEAR_VAL;
			    break;
			  case OMP_LINEAR_UVAL:
			    kind = OMP_CLAUSE_LINEAR_UVAL;
			    break;
			  default:
			    gcc_unreachable ();
			  }
			OMP_CLAUSE_LINEAR_KIND (node) = kind;
			OMP_CLAUSE_LINEAR_OLD_LINEAR_MODIFIER (node)
			  = n->u.linear.old_modifier;
			if (last_step_expr && last_step == NULL_TREE)
			  {
			    if (!declare_simd)
			      {
				gfc_init_se (&se, NULL);
				gfc_conv_expr (&se, last_step_expr);
				gfc_add_block_to_block (block, &se.pre);
				last_step = gfc_evaluate_now (se.expr, block);
				gfc_add_block_to_block (block, &se.post);
			      }
			    else if (last_step_expr->expr_type == EXPR_VARIABLE)
			      {
				gfc_symbol *s = last_step_expr->symtree->n.sym;
				last_step = gfc_trans_omp_variable (s, true);
				last_step_parm = true;
			      }
			    else
			      last_step
				= gfc_conv_constant_to_tree (last_step_expr);
			  }
			if (last_step_parm)
			  {
			    OMP_CLAUSE_LINEAR_VARIABLE_STRIDE (node) = 1;
			    OMP_CLAUSE_LINEAR_STEP (node) = last_step;
			  }
			else
			  {
			    if (kind == OMP_CLAUSE_LINEAR_REF)
			      {
				tree type;
				if (n->sym->attr.flavor == FL_PROCEDURE)
				  {
				    type = gfc_get_function_type (n->sym);
				    type = build_pointer_type (type);
				  }
				else
				  type = gfc_sym_type (n->sym);
				if (POINTER_TYPE_P (type))
				  type = TREE_TYPE (type);
				/* Otherwise to be determined what exactly
				   should be done.  */
				tree t = fold_convert (sizetype, last_step);
				t = size_binop (MULT_EXPR, t,
						TYPE_SIZE_UNIT (type));
				OMP_CLAUSE_LINEAR_STEP (node) = t;
			      }
			    else
			      {
				tree type
				  = gfc_typenode_for_spec (&n->sym->ts);
				OMP_CLAUSE_LINEAR_STEP (node)
				  = fold_convert (type, last_step);
			      }
			  }
			if (n->sym->attr.dimension || n->sym->attr.allocatable)
			  OMP_CLAUSE_LINEAR_ARRAY (node) = 1;
			omp_clauses = gfc_trans_add_clause (node, omp_clauses);
		      }
		  }
	      }
	  }
	  break;
	case OMP_LIST_AFFINITY:
	case OMP_LIST_DEPEND:
	  iterator = NULL_TREE;
	  prev = NULL;
	  prev_clauses = omp_clauses;
	  for (; n != NULL; n = n->next)
	    {
	      if (iterator && prev->u2.ns != n->u2.ns)
		{
		  finish_iterator_group (list, &iter_block, tree_block,
					 iterator, omp_clauses, prev_clauses);
		  prev_clauses = omp_clauses;
		  iterator = NULL_TREE;
		}
	      if (n->u2.ns && (!prev || prev->u2.ns != n->u2.ns))

		iterator = start_iterator_group (n->u2.ns, block, &iter_block,
						 tree_block);
	      if (!iterator)
		gfc_init_block (&iter_block);
	      prev = n;
	      if (list == OMP_LIST_DEPEND
		  && (n->u.depend_doacross_op == OMP_DOACROSS_SINK_FIRST
		      || n->u.depend_doacross_op == OMP_DEPEND_SINK_FIRST))
		{
		  tree vec = NULL_TREE;
		  unsigned int i;
		  bool is_depend
		    = n->u.depend_doacross_op == OMP_DEPEND_SINK_FIRST;
		  for (i = 0; ; i++)
		    {
		      tree addend = integer_zero_node, t;
		      bool neg = false;
		      if (n->sym && n->expr)
			{
			  addend = gfc_conv_constant_to_tree (n->expr);
			  if (TREE_CODE (addend) == INTEGER_CST
			      && tree_int_cst_sgn (addend) == -1)
			    {
			      neg = true;
			      addend = const_unop (NEGATE_EXPR,
						   TREE_TYPE (addend), addend);
			    }
			}

		      if (n->sym == NULL)
			t = null_pointer_node;  /* "omp_cur_iteration - 1".  */
		      else
			t = gfc_trans_omp_variable (n->sym, false);
		      if (t != error_mark_node)
			{
			  if (i < vec_safe_length (doacross_steps)
			      && !integer_zerop (addend)
			      && (*doacross_steps)[i])
			    {
			      tree step = (*doacross_steps)[i];
			      addend = fold_convert (TREE_TYPE (step), addend);
			      addend = build2 (TRUNC_DIV_EXPR,
					       TREE_TYPE (step), addend, step);
			    }
			  vec = tree_cons (addend, t, vec);
			  if (neg)
			    OMP_CLAUSE_DOACROSS_SINK_NEGATIVE (vec) = 1;
			}
		      if (n->next == NULL
			  || n->next->u.depend_doacross_op != OMP_DOACROSS_SINK)
			break;
		      n = n->next;
		    }
		  if (vec == NULL_TREE)
		    continue;

		  tree node = build_omp_clause (input_location,
						OMP_CLAUSE_DOACROSS);
		  OMP_CLAUSE_DOACROSS_KIND (node) = OMP_CLAUSE_DOACROSS_SINK;
		  OMP_CLAUSE_DOACROSS_DEPEND (node) = is_depend;
		  OMP_CLAUSE_DECL (node) = nreverse (vec);
		  omp_clauses = gfc_trans_add_clause (node, omp_clauses);
		  continue;
		}

	      if (n->sym && !n->sym->attr.referenced)
		continue;

	      tree node = build_omp_clause (input_location,
					    list == OMP_LIST_DEPEND
					    ? OMP_CLAUSE_DEPEND
					    : OMP_CLAUSE_AFFINITY);
	      if (n->sym == NULL)  /* omp_all_memory  */
		OMP_CLAUSE_DECL (node) = null_pointer_node;
	      else if (n->expr == NULL || n->expr->ref->u.ar.type == AR_FULL)
		{
		  tree decl = gfc_trans_omp_variable (n->sym, false);
		  if (gfc_omp_privatize_by_reference (decl))
		    decl = build_fold_indirect_ref (decl);
		  if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl)))
		    {
		      decl = gfc_conv_descriptor_data_get (decl);
		      gcc_assert (POINTER_TYPE_P (TREE_TYPE (decl)));
		      decl = build_fold_indirect_ref (decl);
		    }
		  else if (n->sym->attr.allocatable || n->sym->attr.pointer)
		    decl = build_fold_indirect_ref (decl);
		  else if (DECL_P (decl))
		    TREE_ADDRESSABLE (decl) = 1;
		  OMP_CLAUSE_DECL (node) = decl;
		}
	      else
		{
		  tree ptr;
		  gfc_init_se (&se, NULL);
		  /* The first ref can be an element selection on the base
		     object while the full expression still denotes an array,
		     e.g. x(j)%a.  Pick the lowering path from the overall
		     expression rank, not from the first REF_ARRAY.  */
		  if (n->expr->rank == 0)
		    {
		      gfc_conv_expr_reference (&se, n->expr);
		      ptr = se.expr;
		    }
		  else
		    {
		      gfc_conv_expr_descriptor (&se, n->expr);
		      ptr = gfc_conv_array_data (se.expr);
		    }
		  gfc_add_block_to_block (&iter_block, &se.pre);
		  gfc_add_block_to_block (&iter_block, &se.post);
		  gcc_assert (POINTER_TYPE_P (TREE_TYPE (ptr)));
		  OMP_CLAUSE_DECL (node) = build_fold_indirect_ref (ptr);
		}
	      if (list == OMP_LIST_DEPEND)
		switch (n->u.depend_doacross_op)
		  {
		  case OMP_DEPEND_IN:
		    OMP_CLAUSE_DEPEND_KIND (node) = OMP_CLAUSE_DEPEND_IN;
		    break;
		  case OMP_DEPEND_OUT:
		    OMP_CLAUSE_DEPEND_KIND (node) = OMP_CLAUSE_DEPEND_OUT;
		    break;
		  case OMP_DEPEND_INOUT:
		    OMP_CLAUSE_DEPEND_KIND (node) = OMP_CLAUSE_DEPEND_INOUT;
		    break;
		  case OMP_DEPEND_INOUTSET:
		    OMP_CLAUSE_DEPEND_KIND (node) = OMP_CLAUSE_DEPEND_INOUTSET;
		    break;
		  case OMP_DEPEND_MUTEXINOUTSET:
		    OMP_CLAUSE_DEPEND_KIND (node)
		      = OMP_CLAUSE_DEPEND_MUTEXINOUTSET;
		    break;
		  case OMP_DEPEND_DEPOBJ:
		    OMP_CLAUSE_DEPEND_KIND (node) = OMP_CLAUSE_DEPEND_DEPOBJ;
		    break;
		  default:
		    gcc_unreachable ();
		  }
	      if (!iterator)
		gfc_add_block_to_block (block, &iter_block);
	      omp_clauses = gfc_trans_add_clause (node, omp_clauses);
	    }
	  if (iterator)
	    finish_iterator_group (list, &iter_block, tree_block,
				   iterator, omp_clauses, prev_clauses);
	  break;
	case OMP_LIST_MAP:
	  iterator = NULL_TREE;
	  prev = NULL;
	  prev_clauses = omp_clauses;
	  for (; n != NULL; n = n->next)
	    {
	      if (!openacc)
		{
		  // Remove 'always' from storage/alloc/release as being pointless.
		  if (n->u.map.always && (n->u.map.op & ~0x3) == 0)
		    n->u.map.always = false;

		  // Remove duplicates
		  bool skip = false;
		  for (gfc_omp_namelist *n2 = n->next; n2 != NULL;
		       n2 = n2->next)
		    {
		      if (n2->sym == n->sym
			  && gfc_dep_compare_expr (n2->expr, n->expr) == 0)
			{
			  if (n2->u.map.always && (n2->u.map.op & ~0x3) == 0)
			    n2->u.map.always = false;
			  /* Only look at OpenMP modifiers; keep order to
			     make it easier for the ME to merge those.
			     Namely, excluded are:
			     'close' - OpenMP but only a hint.
			     'force' - OpenACC, only
			     'readonly' - OpenACC, only  */
			  if (n2->u.map.always == n->u.map.always
			      && n2->u.map.delete_p == n->u.map.delete_p
			      && n2->u.map.present == n->u.map.present
			      && n2->u.map.self == n->u.map.self
			      && n2->u.map.ref_ptr == n->u.map.ref_ptr
			      && n2->u.map.ref_ptee == n->u.map.ref_ptee)
			    {
			      if (n2->u.map.op == n->u.map.op)
				{
				  skip = true;
				  break;
				}
			      else if ((n2->u.map.op & ~0xF)
					== (n->u.map.op & ~0xF))
				{
				  /* It is alloc/release/storage (last two bits)
				     or to/from/tofrom (next two bits). Merge!
				     Alloc/release will become storage (= 0)
				     and 'to | from' is tofrom; 0xC = b1100. */
				  n2->u.map.op
				    = (enum gfc_omp_map_op)
				      ((n->u.map.op & 0xC)
				       | (n2->u.map.op & 0xC));
				  skip = true;
				  break;
				}
			    }
			}
		    }
		  if (skip)
		    continue;
		}

	      if (!n->sym->attr.referenced
		  || n->sym->attr.flavor == FL_PARAMETER)
		continue;

	      if (iterator && prev->u2.ns != n->u2.ns)
		{
		  finish_iterator_group (list, &iter_block, tree_block,
					 iterator, omp_clauses, prev_clauses);
		  prev_clauses = omp_clauses;
		  iterator = NULL_TREE;
		}
	      if (n->u2.ns && (!prev || prev->u2.ns != n->u2.ns))
		{
		  iterator = start_iterator_group (n->u2.ns, block,
						   &iter_block, tree_block);
		  prev_clauses = omp_clauses;
		}
	      if (!iterator)
		gfc_init_block (&iter_block);
	      prev = n;

	      location_t map_loc = gfc_get_location (&n->where);
	      bool always_modifier = false;
	      tree node = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
	      tree node2 = NULL_TREE;
	      tree node3 = NULL_TREE;
	      tree node4 = NULL_TREE;
	      tree node5 = NULL_TREE;

	      /* OpenMP: automatically map pointer targets with the pointer;
		 hence, always update the descriptor/pointer itself.  */
	      if (!openacc
		  && ((n->expr == NULL && n->sym->attr.pointer)
		      || (n->expr && gfc_expr_attr (n->expr).pointer)))
		always_modifier = true;

	      if (n->u.map.readonly)
		OMP_CLAUSE_MAP_READONLY (node) = 1;

	      bool map_exiting = (ort == GFC_ORT_OMP_EXIT_DATA
				  || ort == GFC_ORT_ACC_EXIT_DATA);
	      if (n->u.map.self)
		sorry_at (map_loc, "%<self%> modifier");
	      if (n->u.map.delete_p
		  && (!map_exiting
		      || (n->u.map.op != OMP_MAP_STORAGE
			  && n->u.map.op != OMP_MAP_RELEASE)))
		sorry_at (map_loc,
			  "%<delete%> modifier only supported with map type "
			  "%<storage%> or %<release%> on map-exiting "
			  "constructs");
	      else if (n->u.map.present && map_exiting)
		sorry_at (map_loc,
			  "%<present%> modifier on map-exiting constructs");
	      /* Note: 'close' modifier is ignored.  */
	      gomp_map_kind main_map_kind;
	      switch (n->u.map.op)
		{
		case OMP_MAP_ALLOC:
		case OMP_MAP_RELEASE:
		case OMP_MAP_STORAGE:
		  main_map_kind = (n->u.map.delete_p
				   ? GOMP_MAP_DELETE
				   : map_exiting ? GOMP_MAP_RELEASE
				   : n->u.map.force ? GOMP_MAP_FORCE_ALLOC
				   : n->u.map.present ? GOMP_MAP_PRESENT_ALLOC
				   : GOMP_MAP_ALLOC);
		  break;
		case OMP_MAP_TO:
		  main_map_kind = (n->u.map.always && n->u.map.present
				   ? GOMP_MAP_ALWAYS_PRESENT_TO
				   : n->u.map.always ? GOMP_MAP_ALWAYS_TO
				   : n->u.map.present ? GOMP_MAP_PRESENT_TO
				   : n->u.map.force ? GOMP_MAP_FORCE_TO
				   : GOMP_MAP_TO);
		  always_modifier |= n->u.map.always;
		  break;
		case OMP_MAP_FROM:
		  main_map_kind = (n->u.map.always && n->u.map.present
				   ? GOMP_MAP_ALWAYS_PRESENT_FROM
				   : n->u.map.always ? GOMP_MAP_ALWAYS_FROM
				   : n->u.map.present ? GOMP_MAP_PRESENT_FROM
				   : n->u.map.force ? GOMP_MAP_FORCE_FROM
				   : GOMP_MAP_FROM);
		  always_modifier |= n->u.map.always;
		  break;
		case OMP_MAP_TOFROM:
		  main_map_kind = (n->u.map.always && n->u.map.present
				   ? GOMP_MAP_ALWAYS_PRESENT_TOFROM
				   : n->u.map.always ? GOMP_MAP_ALWAYS_TOFROM
				   : n->u.map.present ? GOMP_MAP_PRESENT_TOFROM
				   : n->u.map.force ? GOMP_MAP_FORCE_TOFROM
				   : GOMP_MAP_TOFROM);
		  always_modifier |= n->u.map.always;
		  break;
		case OMP_MAP_IF_PRESENT: main_map_kind = GOMP_MAP_IF_PRESENT; break;
		case OMP_MAP_ATTACH: main_map_kind = GOMP_MAP_ATTACH; break;
		case OMP_MAP_DETACH: main_map_kind = GOMP_MAP_DETACH; break;
		case OMP_MAP_UNSET: main_map_kind = GOMP_MAP_UNSET; break;
		case OMP_MAP_FORCE_PRESENT:
		  main_map_kind = GOMP_MAP_FORCE_PRESENT;
		  break;
		case OMP_MAP_FORCE_DEVICEPTR:
		  main_map_kind = GOMP_MAP_FORCE_DEVICEPTR;
		  break;
		default:
		  gcc_unreachable ();
		}
	      OMP_CLAUSE_SET_MAP_KIND (node, main_map_kind);

	      tree decl = gfc_trans_omp_variable (n->sym, false);
	      if (DECL_P (decl))
		TREE_ADDRESSABLE (decl) = 1;

	      gfc_ref *lastref = NULL;

	      if (n->expr)
		for (gfc_ref *ref = n->expr->ref; ref; ref = ref->next)
		  if (ref->type == REF_COMPONENT || ref->type == REF_ARRAY)
		    lastref = ref;

	      bool allocatable = false, pointer = false;

	      if (lastref && lastref->type == REF_COMPONENT)
		{
		  gfc_component *c = lastref->u.c.component;

		  if (c->ts.type == BT_CLASS)
		    {
		      pointer = CLASS_DATA (c)->attr.class_pointer;
		      allocatable = CLASS_DATA (c)->attr.allocatable;
		    }
		  else
		    {
		      pointer = c->attr.pointer;
		      allocatable = c->attr.allocatable;
		    }
		}

	      if (n->expr == NULL
		  || (n->expr->ref->type == REF_ARRAY
		      && n->expr->ref->u.ar.type == AR_FULL))
		{
		  gomp_map_kind map_kind;
		  tree type = TREE_TYPE (decl);
		  if (n->sym->ts.type == BT_CHARACTER
		      && n->sym->ts.deferred
		      && (n->sym->attr.omp_declare_target
			  || n->sym->attr.omp_declare_target_link
			  || n->sym->attr.omp_declare_target_local)
		      && (always_modifier || n->sym->attr.pointer)
		      && !omp_exit_data
		      && !(map_exiting && n->u.map.delete_p)
		      && n->u.map.op != OMP_MAP_RELEASE)
		    {
		      gcc_assert (n->sym->ts.u.cl->backend_decl);
		      node5 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
		      OMP_CLAUSE_SET_MAP_KIND (node5, GOMP_MAP_ALWAYS_TO);
		      OMP_CLAUSE_DECL (node5) = n->sym->ts.u.cl->backend_decl;
		      OMP_CLAUSE_SIZE (node5)
			= TYPE_SIZE_UNIT (gfc_charlen_type_node);
		    }

		  tree present = gfc_omp_check_optional_argument (decl, true);
		  if (openacc && n->sym->ts.type == BT_CLASS)
		    {
		      if (n->sym->attr.optional)
			sorry_at (gfc_get_location (&n->where),
				  "optional class parameter");
		      tree ptr = gfc_class_data_get (decl);
		      ptr = build_fold_indirect_ref (ptr);
		      OMP_CLAUSE_DECL (node) = ptr;
		      OMP_CLAUSE_SIZE (node) = gfc_class_vtab_size_get (decl);
		      node2 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
		      OMP_CLAUSE_SET_MAP_KIND (node2, GOMP_MAP_ATTACH_DETACH);
		      OMP_CLAUSE_DECL (node2) = gfc_class_data_get (decl);
		      OMP_CLAUSE_SIZE (node2) = size_int (0);
		      goto finalize_map_clause;
		    }
		  else if (POINTER_TYPE_P (type)
			   && (gfc_omp_privatize_by_reference (decl)
			       || GFC_DECL_GET_SCALAR_POINTER (decl)
			       || GFC_DECL_GET_SCALAR_ALLOCATABLE (decl)
			       || GFC_DECL_CRAY_POINTEE (decl)
			       || GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (type))
			       || (n->sym->ts.type == BT_DERIVED
				   && (n->sym->ts.u.derived->ts.f90_type
				       != BT_VOID))))
		    {
		      tree orig_decl = decl;
		      bool bare_attach_detach
			= (openacc
			   && (n->u.map.op == OMP_MAP_ATTACH
			       || n->u.map.op == OMP_MAP_DETACH)
			   && !GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl))
			   && !(POINTER_TYPE_P (TREE_TYPE (decl))
				&& GFC_DESCRIPTOR_TYPE_P (TREE_TYPE
							  (TREE_TYPE (decl)))));

		      /* For nonallocatable, nonpointer arrays, a temporary
			 variable is generated, but this one is only defined if
			 the variable is present; hence, we now set it to NULL
			 to avoid accessing undefined variables.  We cannot use
			 a temporary variable here as otherwise the replacement
			 of the variables in omp-low.cc will not work.  */
		      if (present && GFC_ARRAY_TYPE_P (type))
			{
			  tree tmp = fold_build2_loc (input_location,
						      MODIFY_EXPR,
						      void_type_node, decl,
						      null_pointer_node);
			  tree cond = fold_build1_loc (input_location,
						       TRUTH_NOT_EXPR,
						       boolean_type_node,
						       present);
			  gfc_add_expr_to_block (&iter_block,
						 build3_loc (input_location,
							     COND_EXPR,
							     void_type_node,
							     cond, tmp,
							     NULL_TREE));
			}
		      /* Bare OpenACC attach/detach on scalar pointer-like
			 variables wants a single attach operation on the
			 pointer itself, not a standalone pointer-mapping
			 node.  Component and descriptor cases have dedicated
			 handling below; this covers the plain scalar path.  */
		      if (bare_attach_detach)
			{
			  decl = build_fold_indirect_ref (decl);
			  OMP_CLAUSE_DECL (node) = build_fold_addr_expr (decl);
			  OMP_CLAUSE_SIZE (node) = size_zero_node;
			  goto finalize_map_clause;
			}
		      /* For descriptor types, the unmapping happens below.  */
		      if (!omp_exit_data
			  || !GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl)))
			{
			  enum gomp_map_kind gmk = GOMP_MAP_POINTER;
			  if (omp_exit_data && n->u.map.delete_p)
			    gmk = GOMP_MAP_DELETE;
			  else if (omp_exit_data)
			    gmk = GOMP_MAP_RELEASE;
			  tree size;
			  if (gmk == GOMP_MAP_RELEASE || gmk == GOMP_MAP_DELETE)
			    size = TYPE_SIZE_UNIT (TREE_TYPE (decl));
			  else
			    size = size_int (0);
			  node4 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
			  OMP_CLAUSE_SET_MAP_KIND (node4, gmk);
			  OMP_CLAUSE_DECL (node4) = decl;
			  OMP_CLAUSE_SIZE (node4) = size;
			}
		      decl = build_fold_indirect_ref (decl);
		      if ((TREE_CODE (TREE_TYPE (orig_decl)) == REFERENCE_TYPE
			   || gfc_omp_is_optional_argument (orig_decl))
			  && (GFC_DECL_GET_SCALAR_POINTER (orig_decl)
			      || GFC_DECL_GET_SCALAR_ALLOCATABLE (orig_decl)))
			{
			  enum gomp_map_kind gmk;
			  if (omp_exit_data && n->u.map.delete_p)
			    gmk = GOMP_MAP_DELETE;
			  else if (omp_exit_data)
			    gmk = GOMP_MAP_RELEASE;
			  else
			    gmk = GOMP_MAP_POINTER;
			  tree size;
			  if (gmk == GOMP_MAP_RELEASE || gmk == GOMP_MAP_DELETE)
			    size = TYPE_SIZE_UNIT (TREE_TYPE (decl));
			  else
			    size = size_int (0);
			  node3 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
			  OMP_CLAUSE_SET_MAP_KIND (node3, gmk);
			  OMP_CLAUSE_DECL (node3) = decl;
			  OMP_CLAUSE_SIZE (node3) = size;
			  decl = build_fold_indirect_ref (decl);
			}
		    }
		  if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl)))
		    {
		      tree type = TREE_TYPE (decl);
		      tree ptr = gfc_conv_descriptor_data_get (decl);
		      if (present)
			ptr = gfc_build_cond_assign_expr (&iter_block,
							  present, ptr,
							  null_pointer_node);
		      gcc_assert (POINTER_TYPE_P (TREE_TYPE (ptr)));
		      ptr = build_fold_indirect_ref (ptr);
		      OMP_CLAUSE_DECL (node) = ptr;
		      node2 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
		      OMP_CLAUSE_DECL (node2) = decl;
		      OMP_CLAUSE_SIZE (node2) = TYPE_SIZE_UNIT (type);
		      if (map_exiting && n->u.map.delete_p)
			map_kind = GOMP_MAP_DELETE;
		      else if (omp_exit_data || n->u.map.op == OMP_MAP_RELEASE)
			map_kind = GOMP_MAP_RELEASE;
		      else
			map_kind = GOMP_MAP_TO_PSET;
		      OMP_CLAUSE_SET_MAP_KIND (node2, map_kind);

		      if (!omp_exit_data
			  && !(map_exiting && n->u.map.delete_p)
			  && n->u.map.op != OMP_MAP_RELEASE)
			{
			  node3 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
			  if (present)
			    {
			      ptr = gfc_conv_descriptor_data_get (decl);
			      ptr = gfc_build_addr_expr (NULL, ptr);
			      ptr = gfc_build_cond_assign_expr (
				&iter_block, present, ptr, null_pointer_node);
			      ptr = build_fold_indirect_ref (ptr);
			      OMP_CLAUSE_DECL (node3) = ptr;
			    }
			  else
			    OMP_CLAUSE_DECL (node3)
			      = gfc_conv_descriptor_data_get (decl);
			  OMP_CLAUSE_SIZE (node3) = size_int (0);

			  if (n->u.map.op == OMP_MAP_ATTACH)
			    {
			      /* Standalone attach clauses used with arrays with
				 descriptors must copy the descriptor to the
				 target, else they won't have anything to
				 perform the attachment onto (see OpenACC 2.6,
				 "2.6.3. Data Structures with Pointers").  */
			      OMP_CLAUSE_SET_MAP_KIND (node3, GOMP_MAP_ATTACH);
			      /* We don't want to map PTR at all in this case,
				 so delete its node and shuffle the others
				 down.  */
			      node = node2;
			      node2 = node3;
			      node3 = NULL;
			      goto finalize_map_clause;
			    }
			  else if (n->u.map.op == OMP_MAP_DETACH)
			    {
			      OMP_CLAUSE_SET_MAP_KIND (node3, GOMP_MAP_DETACH);
			      /* Similarly to above, we don't want to unmap PTR
				 here.  */
			      node = node2;
			      node2 = node3;
			      node3 = NULL;
			      goto finalize_map_clause;
			    }
			  else
			    OMP_CLAUSE_SET_MAP_KIND (node3,
						     always_modifier
						     ? GOMP_MAP_ALWAYS_POINTER
						     : GOMP_MAP_POINTER);
			}

		      /* We have to check for n->sym->attr.dimension because
			 of scalar coarrays.  */
		      if ((n->sym->attr.pointer || n->sym->attr.allocatable)
			  && n->sym->attr.dimension)
			{
			  stmtblock_t cond_block;
			  tree size
			    = gfc_create_var (gfc_array_index_type, NULL);
			  tree tem, then_b, else_b, zero, cond;

			  gfc_init_block (&cond_block);
			  tem
			    = gfc_full_array_size (&cond_block, decl,
						   GFC_TYPE_ARRAY_RANK (type));
			  tree elemsz;
			  if (n->sym->ts.type == BT_CHARACTER
			      && n->sym->ts.deferred)
			    {
			      tree len = n->sym->ts.u.cl->backend_decl;
			      len = fold_convert (size_type_node, len);
			      elemsz = gfc_get_char_type (n->sym->ts.kind);
			      elemsz = TYPE_SIZE_UNIT (elemsz);
			      elemsz = fold_build2 (MULT_EXPR, size_type_node,
						    len, elemsz);
			    }
			  else
			    elemsz
			      = TYPE_SIZE_UNIT (gfc_get_element_type (type));
			  elemsz = fold_convert (gfc_array_index_type, elemsz);
			  tem = fold_build2 (MULT_EXPR, gfc_array_index_type,
					     tem, elemsz);
			  gfc_add_modify (&cond_block, size, tem);
			  then_b = gfc_finish_block (&cond_block);
			  gfc_init_block (&cond_block);
			  zero = build_int_cst (gfc_array_index_type, 0);
			  gfc_add_modify (&cond_block, size, zero);
			  else_b = gfc_finish_block (&cond_block);
			  tem = gfc_conv_descriptor_data_get (decl);
			  tem = fold_convert (pvoid_type_node, tem);
			  cond = fold_build2_loc (input_location, NE_EXPR,
						  boolean_type_node,
						  tem, null_pointer_node);
			  if (present)
			    cond = fold_build2_loc (input_location,
						    TRUTH_ANDIF_EXPR,
						    boolean_type_node,
						    present, cond);
			  gfc_add_expr_to_block (&iter_block,
						 build3_loc (input_location,
							     COND_EXPR,
							     void_type_node,
							     cond, then_b,
							     else_b));
			  OMP_CLAUSE_SIZE (node) = size;
			}
		      else if (n->sym->attr.dimension)
			{
			  stmtblock_t cond_block;
			  gfc_init_block (&cond_block);
			  tree size = gfc_full_array_size (&cond_block, decl,
					GFC_TYPE_ARRAY_RANK (type));
			  tree elemsz
			    = TYPE_SIZE_UNIT (gfc_get_element_type (type));
			  elemsz = fold_convert (gfc_array_index_type, elemsz);
			  size = fold_build2 (MULT_EXPR, gfc_array_index_type,
					      size, elemsz);
			  size = gfc_evaluate_now (size, &cond_block);
			  if (present)
			    {
			      tree var = gfc_create_var (gfc_array_index_type,
							 NULL);
			      gfc_add_modify (&cond_block, var, size);
			      tree cond_body = gfc_finish_block (&cond_block);
			      tree cond = build3_loc (input_location, COND_EXPR,
						      void_type_node, present,
						      cond_body, NULL_TREE);
			      gfc_add_expr_to_block (&iter_block, cond);
			      OMP_CLAUSE_SIZE (node) = var;
			    }
			  else
			    {
			      gfc_add_block_to_block (&iter_block, &cond_block);
			      OMP_CLAUSE_SIZE (node) = size;
			    }
			}
		    }
		  else if (present
			   && INDIRECT_REF_P (decl)
			   && INDIRECT_REF_P (TREE_OPERAND (decl, 0)))
		    {
		      /* A single indirectref is handled by the middle end.  */
		      gcc_assert (!POINTER_TYPE_P (TREE_TYPE (decl)));
		      tree tmp = TREE_OPERAND (decl, 0);
		      tmp = gfc_build_cond_assign_expr (&iter_block,
							present, tmp,
							null_pointer_node);
		      OMP_CLAUSE_DECL (node) = build_fold_indirect_ref (tmp);
		    }
		  else
		    OMP_CLAUSE_DECL (node) = decl;

		  if (!n->sym->attr.dimension
		      && n->sym->ts.type == BT_CHARACTER
		      && n->sym->ts.deferred)
		    {
		      if (!DECL_P (decl))
			{
			  gcc_assert (TREE_CODE (decl) == INDIRECT_REF);
			  decl = TREE_OPERAND (decl, 0);
			}
		      tree cond = fold_build2_loc (input_location, NE_EXPR,
						   boolean_type_node,
						   decl, null_pointer_node);
		      if (present)
			cond = fold_build2_loc (input_location,
						TRUTH_ANDIF_EXPR,
						boolean_type_node,
						present, cond);
		      tree len = n->sym->ts.u.cl->backend_decl;
		      len = fold_convert (size_type_node, len);
		      tree size = gfc_get_char_type (n->sym->ts.kind);
		      size = TYPE_SIZE_UNIT (size);
		      size = fold_build2 (MULT_EXPR, size_type_node, len, size);
		      size = build3_loc (input_location,
							 COND_EXPR,
							 size_type_node,
							 cond, size,
							 size_zero_node);
		      size = gfc_evaluate_now (size, &iter_block);
		      OMP_CLAUSE_SIZE (node) = size;
		    }
		  if ((TREE_CODE (decl) != PARM_DECL
		       || DECL_ARTIFICIAL (OMP_CLAUSE_DECL (node)))
		      && n->sym->ts.type == BT_DERIVED
		      && n->sym->ts.u.derived->attr.alloc_comp)
		    {
		      /* Save array descriptor for use in
			 gfc_omp_deep_mapping{,_p,_cnt}; force evaluate
			 to ensure that it is not gimplified + is a decl.  */
		      tree tmp = OMP_CLAUSE_SIZE (node);
		      if (tmp == NULL_TREE)
			tmp = DECL_P (decl) ? DECL_SIZE_UNIT (decl)
					    : TYPE_SIZE_UNIT (TREE_TYPE (decl));
		      tree var = gfc_create_var (TREE_TYPE (tmp), NULL);
		      gfc_add_modify_loc (input_location, &iter_block,
					  var, tmp);
		      OMP_CLAUSE_SIZE (node) = var;
		      gfc_allocate_lang_decl (var);
		      if (TREE_CODE (decl) == INDIRECT_REF)
			decl = TREE_OPERAND (decl, 0);
		      if (TREE_CODE (decl) == INDIRECT_REF)
			decl = TREE_OPERAND (decl, 0);
		      if (DECL_LANG_SPECIFIC (decl)
			  && GFC_DECL_SAVED_DESCRIPTOR (decl))
			GFC_DECL_SAVED_DESCRIPTOR (var)
			  = GFC_DECL_SAVED_DESCRIPTOR (decl);
		      else
			GFC_DECL_SAVED_DESCRIPTOR (var) = decl;
		    }
		}
	      else if (n->expr
		       && n->expr->expr_type == EXPR_VARIABLE
		       && n->expr->ref->type == REF_ARRAY
		       && !n->expr->ref->next)
		{
		  /* An array element or array section which is not part of a
		     derived type, etc.  */
		  bool element = n->expr->ref->u.ar.type == AR_ELEMENT;
		  tree type = TREE_TYPE (decl);
		  gomp_map_kind k = GOMP_MAP_POINTER;
		  if (!openacc
		      && !GFC_DESCRIPTOR_TYPE_P (type)
		      && !(POINTER_TYPE_P (type)
			   && GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (type))))
		    k = GOMP_MAP_FIRSTPRIVATE_POINTER;
		  gfc_trans_omp_array_section (&iter_block,
					       ort, n, decl, element,
					       k, node, node2, node3, node4,
					       iterator);
		}
	      else if (n->expr
		       && n->expr->expr_type == EXPR_VARIABLE
		       && (n->expr->ref->type == REF_COMPONENT
			   || n->expr->ref->type == REF_ARRAY)
		       && lastref
		       && lastref->type == REF_COMPONENT
		       && lastref->u.c.component->ts.type != BT_CLASS
		       && lastref->u.c.component->ts.type != BT_DERIVED
		       && !lastref->u.c.component->attr.dimension)
		{
		  /* Derived type access with last component being a scalar.  */
		  gfc_init_se (&se, NULL);

		  gfc_conv_expr (&se, n->expr);
		  gfc_add_block_to_block (&iter_block, &se.pre);
		  /* For BT_CHARACTER a pointer is returned.  */
		  OMP_CLAUSE_DECL (node)
		    = POINTER_TYPE_P (TREE_TYPE (se.expr))
		      ? build_fold_indirect_ref (se.expr) : se.expr;
		  gfc_add_block_to_block (&iter_block, &se.post);
		  if (pointer || allocatable)
		    {
		      /* If it's a bare attach/detach clause, we just want
			 to perform a single attach/detach operation, of the
			 pointer itself, not of the pointed-to object.  */
		      if (openacc
			  && (n->u.map.op == OMP_MAP_ATTACH
			      || n->u.map.op == OMP_MAP_DETACH))
			{
			  OMP_CLAUSE_DECL (node)
			    = build_fold_addr_expr (OMP_CLAUSE_DECL (node));
			  OMP_CLAUSE_SIZE (node) = size_zero_node;
			  goto finalize_map_clause;
			}

		      node2 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
		      OMP_CLAUSE_SET_MAP_KIND (node2, GOMP_MAP_ATTACH_DETACH);
		      OMP_CLAUSE_DECL (node2)
			= POINTER_TYPE_P (TREE_TYPE (se.expr))
			  ? se.expr
			  : gfc_build_addr_expr (NULL, se.expr);
		      OMP_CLAUSE_SIZE (node2) = size_int (0);
		      if (!openacc
			  && n->expr->ts.type == BT_CHARACTER
			  && n->expr->ts.deferred)
			{
			  gcc_assert (se.string_length);
			  tree tmp
			    = gfc_get_char_type (n->expr->ts.kind);
			  OMP_CLAUSE_SIZE (node)
			    = fold_build2 (MULT_EXPR, size_type_node,
					   fold_convert (size_type_node,
					       se.string_length),
					   TYPE_SIZE_UNIT (tmp));
			  gomp_map_kind kind;
			  if (map_exiting && n->u.map.delete_p)
			    kind = GOMP_MAP_DELETE;
			  else if (omp_exit_data)
			    kind = GOMP_MAP_RELEASE;
			  else
			    kind = GOMP_MAP_TO;
			  node3 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
			  OMP_CLAUSE_SET_MAP_KIND (node3, kind);
			  OMP_CLAUSE_DECL (node3) = se.string_length;
			  OMP_CLAUSE_SIZE (node3)
			    = TYPE_SIZE_UNIT (gfc_charlen_type_node);
			}
		      if (!openacc
			  && n->expr->ts.type == BT_DERIVED
			  && n->expr->ts.u.derived->attr.alloc_comp)
			{
			  /* Save array descriptor for use in
			     gfc_omp_deep_mapping{,_p,_cnt}; force evaluate
			     to ensure that it is not gimplified + is a decl.  */
			  tree tmp = OMP_CLAUSE_SIZE (node);
			  if (tmp == NULL_TREE)
			    tmp = (DECL_P (se.expr)
				   ? DECL_SIZE_UNIT (se.expr)
				   : TYPE_SIZE_UNIT (TREE_TYPE (se.expr)));
			  tree var = gfc_create_var (TREE_TYPE (tmp), NULL);
			  gfc_add_modify_loc (input_location, &iter_block,
					      var, tmp);
			  OMP_CLAUSE_SIZE (node) = var;
			  gfc_allocate_lang_decl (var);
			  if (TREE_CODE (se.expr) == INDIRECT_REF)
			    se.expr = TREE_OPERAND (se.expr, 0);
			  if (DECL_LANG_SPECIFIC (se.expr)
			      && GFC_DECL_SAVED_DESCRIPTOR (se.expr))
			    GFC_DECL_SAVED_DESCRIPTOR (var)
			      = GFC_DECL_SAVED_DESCRIPTOR (se.expr);
			  else
			    GFC_DECL_SAVED_DESCRIPTOR (var) = se.expr;
			}
		    }
		}
	      else if (n->expr
		       && n->expr->expr_type == EXPR_VARIABLE
		       && (n->expr->ref->type == REF_COMPONENT
			   || n->expr->ref->type == REF_ARRAY))
		{
		  gfc_init_se (&se, NULL);
		  se.expr = gfc_maybe_dereference_var (n->sym, decl);
		  auto_vec<tree> mid_descr;
		  auto_vec<gfc_ref *> midref;

		  for (gfc_ref *ref = n->expr->ref; ref; ref = ref->next)
		    {
		      if (ref->type == REF_COMPONENT)
			{
			  if (ref->u.c.sym->attr.extension)
			    conv_parent_component_references (&se, ref);

			  gfc_conv_component_ref (&se, ref);
			  if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (se.expr)))
			    {
			      mid_descr.safe_push (se.expr);
			      midref.safe_push (ref);
			    }
			}
		      else if (ref->type == REF_ARRAY)
			{
			  if (ref->u.ar.type == AR_ELEMENT && ref->next)
			    gfc_conv_array_ref (&se, &ref->u.ar, n->expr,
						&n->expr->where);
			  else
			    gcc_assert (!ref->next);
			}
		      else
			sorry_at (gfc_get_location (&n->where),
				  "unhandled expression type");
		    }

		  tree inner = se.expr;
		  gfc_add_block_to_block (&iter_block, &se.pre);
		  gfc_add_block_to_block (&iter_block, &se.post);

		  /* Last component is a derived type or class pointer.  */
		  if (lastref->type == REF_COMPONENT
		      && (lastref->u.c.component->ts.type == BT_DERIVED
			  || lastref->u.c.component->ts.type == BT_CLASS)
		      && lastref->u.c.component->ts.f90_type != BT_VOID)
		    {
		      if (pointer || allocatable)
			{
			  /* If it's a bare attach/detach clause, we just want
			     to perform a single attach/detach operation, of the
			     pointer itself, not of the pointed-to object.  */
			  if (openacc
			      && (n->u.map.op == OMP_MAP_ATTACH
				  || n->u.map.op == OMP_MAP_DETACH))
			    {
			      OMP_CLAUSE_DECL (node)
				= build_fold_addr_expr (inner);
			      OMP_CLAUSE_SIZE (node) = size_zero_node;
			      goto finalize_map_clause;
			    }
			  else if (n->u.map.ref_ptr && !n->u.map.ref_ptee)
			    {
			      /* TODO: In some cases, ref_ptr vs. automatic
				 mapping, especially related to Fortran deep
				 mapping of allocatable components fails at
				 runtime. Additionally, there is a compile-time
				 issue mostly related to pointers which yields
				 the errors of the following form (related issue,
				 but not handled by this 'sorry'): "error: data
				 movement for component 'p.ptr' is not
				 compatible with movement for struct 'p'".
				 This is likely neither complete and might reject
				 working code, but is a quick fix.  */
			      tree t = lastref->u.c.component->backend_decl;
			      if ((allocatable
				   && (lastref->u.c.component->ts.type
				       == BT_DERIVED))
				  || gfc_has_alloc_comps (TREE_TYPE (t), t,
							  true, false))
				sorry_at (gfc_get_location (&n->where),
					  "pointer attachment with user-defined"
					  " mapper for the allocated component "
					  "of type %qs",
					  gfc_typename  (
					    &lastref->u.c.component->ts,
					    false));
			      /* For a scalar pointer/allocatable component,
				 undo the INDIRECT_REF added by
				 gfc_conv_component_ref so we map the pointer
				 itself.  */
			      if (!GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (inner))
				  && INDIRECT_REF_P (inner))
				inner = build_fold_addr_expr (inner);
			      OMP_CLAUSE_DECL (node) = inner;
			      OMP_CLAUSE_SIZE (node)
				= TYPE_SIZE_UNIT (TREE_TYPE (inner));
			      goto map_intermediate_descriptors;
			    }

			  gfc_omp_namelist *n2
			    = openacc ? NULL : clauses->lists[OMP_LIST_MAP];

			  bool sym_based;
			  n2 = get_symbol_rooted_namelist (sym_rooted_nl, n,
							   n2, &sym_based);

			  /* If the last reference is a pointer to a derived
			     type ("foo%dt_ptr"), check if any subcomponents
			     of the same derived type member are being mapped
			     elsewhere in the clause list ("foo%dt_ptr%x",
			     etc.).  If we have such subcomponent mappings,
			     we only create an ALLOC node for the pointer
			     itself, and inhibit mapping the whole derived
			     type.  */

			  for (; n2 != NULL; n2 = n2->next)
			    {
			      if ((!sym_based && n == n2)
				  || (sym_based && n == n2->u2.duplicate_of)
				  || !n2->expr)
				continue;

			      if (!gfc_omp_expr_prefix_same (n->expr,
							     n2->expr))
				continue;

			      gfc_ref *ref1 = n->expr->ref;
			      gfc_ref *ref2 = n2->expr->ref;

			      while (ref1->next && ref2->next)
				{
				  ref1 = ref1->next;
				  ref2 = ref2->next;
				}

			      if (ref2->next)
				{
				  inner = build_fold_addr_expr (inner);
				  OMP_CLAUSE_SET_MAP_KIND (node,
							   GOMP_MAP_ALLOC);
				  OMP_CLAUSE_DECL (node) = inner;
				  OMP_CLAUSE_SIZE (node)
				    = TYPE_SIZE_UNIT (TREE_TYPE (inner));
				  goto finalize_map_clause;
				}
			    }

			  tree data, size;

			  if (lastref->u.c.component->ts.type == BT_CLASS)
			    {
			      data = gfc_class_data_get (inner);
			      gcc_assert (POINTER_TYPE_P (TREE_TYPE (data)));
			      data = build_fold_indirect_ref (data);
			      size = gfc_class_vtab_size_get (inner);
			    }
			  else  /* BT_DERIVED.  */
			    {
			      data = inner;
			      size = TYPE_SIZE_UNIT (TREE_TYPE (inner));
			    }

			  OMP_CLAUSE_DECL (node) = data;
			  OMP_CLAUSE_SIZE (node) = size;
			  node2 = build_omp_clause (map_loc, OMP_CLAUSE_MAP);
			  OMP_CLAUSE_SET_MAP_KIND (node2,
						   GOMP_MAP_ATTACH_DETACH);
			  OMP_CLAUSE_DECL (node2) = build_fold_addr_expr (data);
			  OMP_CLAUSE_SIZE (node2) = size_int (0);
			}
		      else
			{
			  OMP_CLAUSE_DECL (node) = inner;
			  OMP_CLAUSE_SIZE (node)
			    = TYPE_SIZE_UNIT (TREE_TYPE (inner));
			}
		      if (!openacc
			  && n->expr->ts.type == BT_DERIVED
			  && n->expr->ts.u.derived->attr.alloc_comp)
			{
			  /* Save array descriptor for use in
			     gfc_omp_deep_mapping{,_p,_cnt}; force evaluate
			     to ensure that it is not gimplified + is a decl.  */
			  tree tmp = OMP_CLAUSE_SIZE (node);
			  tree var = gfc_create_var (TREE_TYPE (tmp), NULL);
			  gfc_add_modify_loc (input_location, &iter_block,
					      var, tmp);
			  OMP_CLAUSE_SIZE (node) = var;
			  gfc_allocate_lang_decl (var);
			  if (TREE_CODE (inner) == INDIRECT_REF)
			    inner = TREE_OPERAND (inner, 0);
			  GFC_DECL_SAVED_DESCRIPTOR (var) = inner;
			}
		    }
		  else if (lastref->type == REF_ARRAY
			   && lastref->u.ar.type == AR_FULL)
		    {
		      /* Bare attach and detach clauses don't want any
			 additional nodes.  */
		      if ((n->u.map.op == OMP_MAP_ATTACH
			   || n->u.map.op == OMP_MAP_DETACH)
			  && (POINTER_TYPE_P (TREE_TYPE (inner))
			      || GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (inner))))
			{
			  if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (inner)))
			    {
			      tree ptr = gfc_conv_descriptor_data_get (inner);
			      OMP_CLAUSE_DECL (node) = ptr;
			    }
			  else
			    OMP_CLAUSE_DECL (node) = inner;
			  OMP_CLAUSE_SIZE (node) = size_zero_node;
			  goto finalize_map_clause;
			}
		      else if (n->u.map.ref_ptr && !n->u.map.ref_ptee)
			{
			  /* TODO: In some cases, ref_ptr vs. automatic
			     mapping, especially related to Fortran deep
			     mapping of allocatable components fails at
			     runtime. Additionally, there is a compile-time
			     issue mostly related to pointers which yields
			     the errors of the following form (related issue,
			     but not handled by this 'sorry'): "error: data
			     movement for component 'p.ptr' is not
			     compatible with movement for struct 'p'".
			     This is likely neither complete and might reject
			     working code, but is a quick fix.  */
			  tree t = lastref->u.c.component->backend_decl;
			  if ((allocatable
			       && (lastref->u.c.component->ts.type
				   == BT_DERIVED))
			      || gfc_has_alloc_comps (TREE_TYPE (t), t,
						      true, false))
			    sorry_at (gfc_get_location (&n->where),
				      "pointer attachment with user-defined "
				      "mapper for the allocated component of "
				      "type %qs",
				      gfc_typename  (
					&lastref->u.c.component->ts, false));
			  OMP_CLAUSE_DECL (node) = inner;
			  OMP_CLAUSE_SIZE (node)
			    = TYPE_SIZE_UNIT (TREE_TYPE (inner));
			  goto map_intermediate_descriptors;
			}

		      if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (inner)))
			{
			  bool drop_mapping = gfc_map_array_descriptor (
			    node, node2, node3, node4, inner, openacc, map_loc,
			    &iter_block, ort, n, sym_rooted_nl, se, clauses,
			    false);
			  if (drop_mapping)
			    continue;
			}
		      else
			OMP_CLAUSE_DECL (node) = inner;
		    }
		  else if (lastref->type == REF_ARRAY)
		    {
		      /* An array element or section.  */
		      bool element = lastref->u.ar.type == AR_ELEMENT;
		      gomp_map_kind kind = GOMP_MAP_ATTACH_DETACH;
		      gfc_trans_omp_array_section (&iter_block, ort, n, inner,
						   element, kind,
						   node, node2, node3, node4,
						   iterator);
		    }
		  else
		    gcc_unreachable ();

		map_intermediate_descriptors:
		  /* Map intermediate array descriptors.  */
		  if (!openacc && !mid_descr.is_empty ())
		    for (size_t i = 0; i < mid_descr.length (); i++)
		      if (mid_descr[i] != inner
			  && !descriptors.contains (midref[i]->u.c.sym))
			{
			  descriptors.safe_push (midref[i]->u.c.sym);
			  tree node1 = copy_node (node);
			  tree node2 = NULL_TREE;
			  tree node3 = NULL_TREE;
			  tree node4 = NULL_TREE;
			  gfc_map_array_descriptor (node1, node2, node3, node4,
						    mid_descr[i], openacc,
						    map_loc, &iter_block,
						    ort, n,
						    sym_rooted_nl, se, clauses,
						    true);

			  if (node1 != NULL_TREE)
			    omp_clauses
			      = gfc_trans_add_clause (node1, omp_clauses);
			  if (node2 != NULL_TREE)
			    omp_clauses
			      = gfc_trans_add_clause (node2, omp_clauses);
			  if (node3 != NULL_TREE)
			    omp_clauses
			      = gfc_trans_add_clause (node3, omp_clauses);
			  if (node4 != NULL_TREE)
			    omp_clauses
			      = gfc_trans_add_clause (node4, omp_clauses);
			}
		}
	      else
		sorry_at (gfc_get_location (&n->where), "unhandled expression");

	      finalize_map_clause:

	      if (!iterator)
		gfc_add_block_to_block (block, &iter_block);

	      omp_clauses = gfc_trans_add_clause (node, omp_clauses);
	      if (node2)
		omp_clauses = gfc_trans_add_clause (node2, omp_clauses);
	      if (node3)
		omp_clauses = gfc_trans_add_clause (node3, omp_clauses);
	      if (node4)
		omp_clauses = gfc_trans_add_clause (node4, omp_clauses);
	      if (node5)
		omp_clauses = gfc_trans_add_clause (node5, omp_clauses);
	    }
	  if (iterator)
	    finish_iterator_group (list, &iter_block, tree_block,
				   iterator, omp_clauses, prev_clauses);
	  break;
	case OMP_LIST_TO:
	case OMP_LIST_FROM:
	case OMP_LIST_CACHE:
	  iterator = NULL_TREE;
	  prev = NULL;
	  prev_clauses = omp_clauses;
	  for (; n != NULL; n = n->next)
	    {
	      if (!n->sym->attr.referenced
		  && n->sym->attr.flavor != FL_PARAMETER)
		continue;

	      if (iterator && prev->u2.ns != n->u2.ns)
		{
		  finish_iterator_group (list, &iter_block, tree_block,
					 iterator, omp_clauses, prev_clauses);
		  prev_clauses = omp_clauses;
		  iterator = NULL_TREE;
		}
	      if (n->u2.ns && (!prev || prev->u2.ns != n->u2.ns))
		{
		  /* Start a new iterator group.  */
		  iterator = start_iterator_group (n->u2.ns, block,
						   &iter_block, tree_block);
		  prev_clauses = omp_clauses;
		}
	      if (!iterator)
		gfc_init_block (&iter_block);
	      prev = n;

	      switch (list)
		{
		case OMP_LIST_TO:
		  clause_code = OMP_CLAUSE_TO;
		  break;
		case OMP_LIST_FROM:
		  clause_code = OMP_CLAUSE_FROM;
		  break;
		case OMP_LIST_CACHE:
		  clause_code = OMP_CLAUSE__CACHE_;
		  break;
		default:
		  gcc_unreachable ();
		}
	      tree node = build_omp_clause (gfc_get_location (&n->where),
					    clause_code);
	      if (n->expr == NULL
		  || (n->expr->ref->type == REF_ARRAY
		      && n->expr->ref->u.ar.type == AR_FULL
		      && n->expr->ref->next == NULL))
		{
		  tree decl = gfc_trans_omp_variable (n->sym, false);
		  if (gfc_omp_privatize_by_reference (decl))
		    {
		      if (gfc_omp_is_allocatable_or_ptr (decl))
			decl = build_fold_indirect_ref (decl);
		      decl = build_fold_indirect_ref (decl);
		    }
		  else if (DECL_P (decl))
		    TREE_ADDRESSABLE (decl) = 1;
		  if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (decl)))
		    {
		      tree type = TREE_TYPE (decl);
		      tree ptr = gfc_conv_descriptor_data_get (decl);
		      gcc_assert (POINTER_TYPE_P (TREE_TYPE (ptr)));
		      ptr = build_fold_indirect_ref (ptr);
		      OMP_CLAUSE_DECL (node) = ptr;
		      OMP_CLAUSE_SIZE (node)
			= gfc_full_array_size (&iter_block, decl,
					       GFC_TYPE_ARRAY_RANK (type));
		      tree elemsz
			= TYPE_SIZE_UNIT (gfc_get_element_type (type));
		      elemsz = fold_convert (gfc_array_index_type, elemsz);
		      OMP_CLAUSE_SIZE (node)
			= fold_build2 (MULT_EXPR, gfc_array_index_type,
				       OMP_CLAUSE_SIZE (node), elemsz);
		    }
		  else
		    {
		      OMP_CLAUSE_DECL (node) = decl;
		      if (gfc_omp_is_allocatable_or_ptr (decl))
			OMP_CLAUSE_SIZE (node)
				= TYPE_SIZE_UNIT (TREE_TYPE (TREE_TYPE (decl)));
		    }
		}
	      else
		{
		  tree ptr;
		  gfc_init_se (&se, NULL);
		  if (n->expr->rank == 0)
		    {
		      gfc_conv_expr_reference (&se, n->expr);
		      ptr = se.expr;
		      gfc_add_block_to_block (&iter_block, &se.pre);
		      OMP_CLAUSE_SIZE (node)
			= TYPE_SIZE_UNIT (TREE_TYPE (TREE_TYPE (ptr)));
		    }
		  else
		    {
		      gfc_conv_expr_descriptor (&se, n->expr);
		      ptr = gfc_conv_array_data (se.expr);
		      tree type = TREE_TYPE (se.expr);
		      gfc_add_block_to_block (&iter_block, &se.pre);
		      OMP_CLAUSE_SIZE (node)
			= gfc_full_array_size (&iter_block, se.expr,
					       GFC_TYPE_ARRAY_RANK (type));
		      tree elemsz
			= TYPE_SIZE_UNIT (gfc_get_element_type (type));
		      elemsz = fold_convert (gfc_array_index_type, elemsz);
		      OMP_CLAUSE_SIZE (node)
			= fold_build2 (MULT_EXPR, gfc_array_index_type,
				       OMP_CLAUSE_SIZE (node), elemsz);
		    }
		  gfc_add_block_to_block (&iter_block, &se.post);
		  gcc_assert (POINTER_TYPE_P (TREE_TYPE (ptr)));
		  OMP_CLAUSE_DECL (node) = build_fold_indirect_ref (ptr);
		}
	      if (n->u.present_modifier)
		OMP_CLAUSE_MOTION_PRESENT (node) = 1;
	      if (list == OMP_LIST_CACHE && n->u.map.readonly)
		OMP_CLAUSE__CACHE__READONLY (node) = 1;
	      if (!iterator)
		gfc_add_block_to_block (block, &iter_block);
	      omp_clauses = gfc_trans_add_clause (node, omp_clauses);
	    }
	  if (iterator)
	    finish_iterator_group (list, &iter_block, tree_block,
				   iterator, omp_clauses, prev_clauses);
	  break;
	case OMP_LIST_USES_ALLOCATORS:
	  for (; n != NULL; n = n->next)
	    {
	      if (!n->sym->attr.referenced)
		continue;
	      tree node = build_omp_clause (input_location,
					    OMP_CLAUSE_USES_ALLOCATORS);
	      tree t;
	      if (n->sym->attr.flavor == FL_VARIABLE)
		t = gfc_get_symbol_decl (n->sym);
	      else
		{
		  t = gfc_conv_mpz_to_tree (n->sym->value->value.integer,
					    n->sym->ts.kind);
		  t = fold_convert (ptr_type_node, t);
		}
	      OMP_CLAUSE_USES_ALLOCATORS_ALLOCATOR(node) = t;
	      if (n->u.memspace_sym)
		{
		  gcc_checking_assert (n->u.memspace_sym->attr.flavor
				       == FL_PARAMETER
				       && !n->u.memspace_sym->attr.dimension);
		  n->u.memspace_sym->attr.referenced = true;
		  gfc_init_se (&se, NULL);
		  gfc_conv_expr (&se, n->u.memspace_sym->value);
		  OMP_CLAUSE_USES_ALLOCATORS_MEMSPACE (node) = se.expr;
		}
	      if (n->u2.traits_sym)
		{
		  n->u2.traits_sym->attr.referenced = true;
		  OMP_CLAUSE_USES_ALLOCATORS_TRAITS (node)
		    = gfc_get_symbol_decl (n->u2.traits_sym);
		}
	      omp_clauses = gfc_trans_add_clause (node, omp_clauses);
	    }
	  break;
	default:
	  break;
	}
    }

  /* Free hashmap if we built it.  */
  if (sym_rooted_nl)
    {
      typedef hash_map<gfc_symbol *, gfc_omp_namelist *>::iterator hti;
      for (hti it = sym_rooted_nl->begin (); it != sym_rooted_nl->end (); ++it)
	{
	  gfc_omp_namelist *&nl = (*it).second;
	  while (nl)
	    {
	      gfc_omp_namelist *next = nl->next;
	      free (nl);
	      nl = next;
	    }
	}
      delete sym_rooted_nl;
    }

  if (clauses->if_expr)
    {
      tree if_var;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->if_expr);
      gfc_add_block_to_block (block, &se.pre);
      if_var = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_IF);
      OMP_CLAUSE_IF_MODIFIER (c) = ERROR_MARK;
      OMP_CLAUSE_IF_EXPR (c) = if_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  for (ifc = 0; ifc < OMP_IF_LAST; ifc++)
    if (clauses->if_exprs[ifc])
      {
	tree if_var;

	gfc_init_se (&se, NULL);
	gfc_conv_expr (&se, clauses->if_exprs[ifc]);
	gfc_add_block_to_block (block, &se.pre);
	if_var = gfc_evaluate_now (se.expr, block);
	gfc_add_block_to_block (block, &se.post);

	c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_IF);
	switch (ifc)
	  {
	  case OMP_IF_CANCEL:
	    OMP_CLAUSE_IF_MODIFIER (c) = VOID_CST;
	    break;
	  case OMP_IF_PARALLEL:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_PARALLEL;
	    break;
	  case OMP_IF_SIMD:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_SIMD;
	    break;
	  case OMP_IF_TASK:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_TASK;
	    break;
	  case OMP_IF_TASKLOOP:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_TASKLOOP;
	    break;
	  case OMP_IF_TARGET:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_TARGET;
	    break;
	  case OMP_IF_TARGET_DATA:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_TARGET_DATA;
	    break;
	  case OMP_IF_TARGET_UPDATE:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_TARGET_UPDATE;
	    break;
	  case OMP_IF_TARGET_ENTER_DATA:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_TARGET_ENTER_DATA;
	    break;
	  case OMP_IF_TARGET_EXIT_DATA:
	    OMP_CLAUSE_IF_MODIFIER (c) = OMP_TARGET_EXIT_DATA;
	    break;
	  default:
	    gcc_unreachable ();
	  }
	OMP_CLAUSE_IF_EXPR (c) = if_var;
	omp_clauses = gfc_trans_add_clause (c, omp_clauses);
      }

  if (clauses->self_expr)
    {
      tree self_var;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->self_expr);
      gfc_add_block_to_block (block, &se.pre);
      self_var = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_SELF);
      OMP_CLAUSE_SELF_EXPR (c) = self_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->final_expr)
    {
      tree final_var;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->final_expr);
      gfc_add_block_to_block (block, &se.pre);
      final_var = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_FINAL);
      OMP_CLAUSE_FINAL_EXPR (c) = final_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->message || clauses->severity != OMP_SEVERITY_UNSET)
    {
      tree message = NULL_TREE;
      tree len = NULL_TREE;

      if (clauses->message)
	{
	  gfc_init_se (&se, NULL);
	  gfc_conv_expr (&se, clauses->message);
	  gfc_add_block_to_block (block, &se.pre);
	  message = se.expr;
	  len = se.string_length;
	  if (!DECL_P (se.expr))
	    message = gfc_evaluate_now (message, block);
	  gfc_add_block_to_block (block, &se.post);

	  if (!POINTER_TYPE_P (TREE_TYPE (message)))
	    /* To ensure an ARRAY_TYPE is not passed as such.  */
	    message = gfc_build_addr_expr (NULL, message);
	}

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_MESSAGE);
      OMP_CLAUSE_MESSAGE_EXPR (c) = message;
      OMP_CLAUSE_MESSAGE_LEN (c) = len;
      if (clauses->severity == OMP_SEVERITY_WARNING)
	OMP_CLAUSE_MESSAGE_SEVERITY_WARN (c) = 1;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->novariants)
    {
      tree novariants_var;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->novariants);
      gfc_add_block_to_block (block, &se.pre);
      novariants_var = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NOVARIANTS);
      OMP_CLAUSE_NOVARIANTS_EXPR (c) = novariants_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->nocontext)
    {
      tree nocontext_var;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->nocontext);
      gfc_add_block_to_block (block, &se.pre);
      nocontext_var = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NOCONTEXT);
      OMP_CLAUSE_NOCONTEXT_EXPR (c) = nocontext_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->num_threads_list)
    {
      tree num_threads = NULL_TREE;
      for (gfc_expr_list *el = clauses->num_threads_list; el; el = el->next)
	num_threads = tree_cons (NULL_TREE,
				 gfc_convert_expr_to_tree (block, el->expr),
				 num_threads);
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NUM_THREADS);
      OMP_CLAUSE_NUM_THREADS_EXPR (c) = nreverse (num_threads);
      OMP_CLAUSE_NUM_THREADS_STRICT (c) = clauses->num_threads_strict;
      OMP_CLAUSE_NUM_THREADS_DIMS (c) = clauses->num_threads_dims;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->device_type != OMP_DEVICE_TYPE_UNSET)
    {
      enum omp_clause_device_type_kind type;
      switch (clauses->device_type)
	{
	case OMP_DEVICE_TYPE_HOST:
	  type = OMP_CLAUSE_DEVICE_TYPE_HOST;
	  break;
	case OMP_DEVICE_TYPE_NOHOST:
	  type = OMP_CLAUSE_DEVICE_TYPE_NOHOST;
	  break;
	case OMP_DEVICE_TYPE_ANY:
	  type = OMP_CLAUSE_DEVICE_TYPE_ANY;
	  break;
	case OMP_DEVICE_TYPE_UNSET:
	default:
	  gcc_unreachable ();
	}
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_DEVICE_TYPE);
      OMP_CLAUSE_DEVICE_TYPE_KIND (c) = type;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->dyn_groupprivate)
    {
      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->dyn_groupprivate);
      gfc_add_block_to_block (block, &se.pre);
      tree expr = (CONSTANT_CLASS_P (se.expr) || DECL_P (se.expr)
		   ? se.expr : gfc_evaluate_now (se.expr, block));
      gfc_add_block_to_block (block, &se.post);

      enum omp_clause_fallback_kind kind = OMP_CLAUSE_FALLBACK_UNSPECIFIED;
      switch (clauses->fallback)
	{
	case OMP_FALLBACK_ABORT:
	  kind = OMP_CLAUSE_FALLBACK_ABORT;
	  break;
	case OMP_FALLBACK_DEFAULT_MEM:
	  kind = OMP_CLAUSE_FALLBACK_DEFAULT_MEM;
	  break;
	case OMP_FALLBACK_NULL:
	  kind = OMP_CLAUSE_FALLBACK_NULL;
	  break;
	case OMP_FALLBACK_NONE:
	  break;
	}
      location_t loc = gfc_get_location (&clauses->dyn_groupprivate->where);
      c = build_omp_clause (loc, OMP_CLAUSE_DYN_GROUPPRIVATE);
      OMP_CLAUSE_DYN_GROUPPRIVATE_KIND (c) = kind;
      OMP_CLAUSE_DYN_GROUPPRIVATE_EXPR (c) = expr;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  chunk_size = NULL_TREE;
  if (clauses->chunk_size)
    {
      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->chunk_size);
      gfc_add_block_to_block (block, &se.pre);
      chunk_size = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);
    }

  if (clauses->sched_kind != OMP_SCHED_NONE)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_SCHEDULE);
      OMP_CLAUSE_SCHEDULE_CHUNK_EXPR (c) = chunk_size;
      switch (clauses->sched_kind)
	{
	case OMP_SCHED_STATIC:
	  OMP_CLAUSE_SCHEDULE_KIND (c) = OMP_CLAUSE_SCHEDULE_STATIC;
	  break;
	case OMP_SCHED_DYNAMIC:
	  OMP_CLAUSE_SCHEDULE_KIND (c) = OMP_CLAUSE_SCHEDULE_DYNAMIC;
	  break;
	case OMP_SCHED_GUIDED:
	  OMP_CLAUSE_SCHEDULE_KIND (c) = OMP_CLAUSE_SCHEDULE_GUIDED;
	  break;
	case OMP_SCHED_RUNTIME:
	  OMP_CLAUSE_SCHEDULE_KIND (c) = OMP_CLAUSE_SCHEDULE_RUNTIME;
	  break;
	case OMP_SCHED_AUTO:
	  OMP_CLAUSE_SCHEDULE_KIND (c) = OMP_CLAUSE_SCHEDULE_AUTO;
	  break;
	default:
	  gcc_unreachable ();
	}
      if (clauses->sched_monotonic)
	OMP_CLAUSE_SCHEDULE_KIND (c)
	  = (omp_clause_schedule_kind) (OMP_CLAUSE_SCHEDULE_KIND (c)
					| OMP_CLAUSE_SCHEDULE_MONOTONIC);
      else if (clauses->sched_nonmonotonic)
	OMP_CLAUSE_SCHEDULE_KIND (c)
	  = (omp_clause_schedule_kind) (OMP_CLAUSE_SCHEDULE_KIND (c)
					| OMP_CLAUSE_SCHEDULE_NONMONOTONIC);
      if (clauses->sched_simd)
	OMP_CLAUSE_SCHEDULE_SIMD (c) = 1;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->default_sharing != OMP_DEFAULT_UNKNOWN)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_DEFAULT);
      switch (clauses->default_sharing)
	{
	case OMP_DEFAULT_NONE:
	  OMP_CLAUSE_DEFAULT_KIND (c) = OMP_CLAUSE_DEFAULT_NONE;
	  break;
	case OMP_DEFAULT_SHARED:
	  OMP_CLAUSE_DEFAULT_KIND (c) = OMP_CLAUSE_DEFAULT_SHARED;
	  break;
	case OMP_DEFAULT_PRIVATE:
	  OMP_CLAUSE_DEFAULT_KIND (c) = OMP_CLAUSE_DEFAULT_PRIVATE;
	  break;
	case OMP_DEFAULT_FIRSTPRIVATE:
	  OMP_CLAUSE_DEFAULT_KIND (c) = OMP_CLAUSE_DEFAULT_FIRSTPRIVATE;
	  break;
	case OMP_DEFAULT_PRESENT:
	  OMP_CLAUSE_DEFAULT_KIND (c) = OMP_CLAUSE_DEFAULT_PRESENT;
	  break;
	default:
	  gcc_unreachable ();
	}
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->nowait)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NOWAIT);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->full)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_FULL);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->partial)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_PARTIAL);
      OMP_CLAUSE_PARTIAL_EXPR (c)
	= (clauses->partial > 0
	   ? build_int_cst (integer_type_node, clauses->partial)
	   : NULL_TREE);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->sizes_list)
    {
      tree list = NULL_TREE;
      for (gfc_expr_list *el = clauses->sizes_list; el; el = el->next)
	list = tree_cons (NULL_TREE, gfc_convert_expr_to_tree (block, el->expr),
			  list);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_SIZES);
      OMP_CLAUSE_SIZES_LIST (c) = nreverse (list);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->ordered)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_ORDERED);
      OMP_CLAUSE_ORDERED_EXPR (c)
	= clauses->orderedc ? build_int_cst (integer_type_node,
					     clauses->orderedc) : NULL_TREE;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->order_concurrent)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_ORDER);
      OMP_CLAUSE_ORDER_UNCONSTRAINED (c) = clauses->order_unconstrained;
      OMP_CLAUSE_ORDER_REPRODUCIBLE (c) = clauses->order_reproducible;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->untied)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_UNTIED);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->mergeable)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_MERGEABLE);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->collapse)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_COLLAPSE);
      OMP_CLAUSE_COLLAPSE_EXPR (c)
	= build_int_cst (integer_type_node, clauses->collapse);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->inbranch)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_INBRANCH);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->notinbranch)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NOTINBRANCH);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  switch (clauses->cancel)
    {
    case OMP_CANCEL_UNKNOWN:
      break;
    case OMP_CANCEL_PARALLEL:
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_PARALLEL);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
      break;
    case OMP_CANCEL_SECTIONS:
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_SECTIONS);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
      break;
    case OMP_CANCEL_DO:
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_FOR);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
      break;
    case OMP_CANCEL_TASKGROUP:
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_TASKGROUP);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
      break;
    }

  if (clauses->proc_bind != OMP_PROC_BIND_UNKNOWN)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_PROC_BIND);
      switch (clauses->proc_bind)
	{
	case OMP_PROC_BIND_PRIMARY:
	  OMP_CLAUSE_PROC_BIND_KIND (c) = OMP_CLAUSE_PROC_BIND_PRIMARY;
	  break;
	case OMP_PROC_BIND_MASTER:
	  OMP_CLAUSE_PROC_BIND_KIND (c) = OMP_CLAUSE_PROC_BIND_MASTER;
	  break;
	case OMP_PROC_BIND_SPREAD:
	  OMP_CLAUSE_PROC_BIND_KIND (c) = OMP_CLAUSE_PROC_BIND_SPREAD;
	  break;
	case OMP_PROC_BIND_CLOSE:
	  OMP_CLAUSE_PROC_BIND_KIND (c) = OMP_CLAUSE_PROC_BIND_CLOSE;
	  break;
	default:
	  gcc_unreachable ();
	}
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->safelen_expr)
    {
      tree safelen_var;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->safelen_expr);
      gfc_add_block_to_block (block, &se.pre);
      safelen_var = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_SAFELEN);
      OMP_CLAUSE_SAFELEN_EXPR (c) = safelen_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->simdlen_expr)
    {
      c = build_omp_clause (gfc_get_location (&clauses->simdlen_expr->where),
			    OMP_CLAUSE_SIMDLEN);
      OMP_CLAUSE_SIMDLEN_EXPR (c)
	= gfc_conv_constant_to_tree (clauses->simdlen_expr);
      if (clauses->simdlen_type.type != BT_UNKNOWN)
	{
	  gfc_typespec ts = {};
	  ts.type = clauses->simdlen_type.type;
	  ts.kind = clauses->simdlen_type.kind;
	  OMP_CLAUSE_SIMDLEN_TYPE (c)
		= gfc_typenode_for_spec (&ts, 0);
	}
      if (clauses->simdlen_divisor)
	OMP_CLAUSE_SIMDLEN_DIVISOR (c)
	  = gfc_conv_constant_to_tree (clauses->simdlen_divisor);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);

      if (declare_simd && OMP_CLAUSE_SIMDLEN_TYPE (c))
	/* By contrast, for 'simd', the sorry is in the middle end.  */
	sorry_at (OMP_CLAUSE_LOCATION (c),
		  "%<simdlen%> clause with %<scaled%> modifier");
    }

  if (clauses->num_teams_list)
    {
      tree num_teams = NULL_TREE;
      for (gfc_expr_list *el = clauses->num_teams_list; el; el = el->next)
	num_teams = tree_cons (NULL_TREE,
			       gfc_convert_expr_to_tree (block, el->expr),
			       num_teams);
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NUM_TEAMS);
      if (clauses->num_teams_dims)
	{
	  OMP_CLAUSE_NUM_TEAMS_LOWER_EXPR (c) = NULL_TREE;
	  OMP_CLAUSE_NUM_TEAMS_UPPER_EXPR (c) = nreverse (num_teams);
	  OMP_CLAUSE_NUM_TEAMS_DIMS (c) = clauses->num_teams_dims;
	}
      else
	{
	  OMP_CLAUSE_NUM_TEAMS_UPPER_EXPR (c) = TREE_VALUE (num_teams);
	  if (TREE_CHAIN(num_teams))
	    OMP_CLAUSE_NUM_TEAMS_LOWER_EXPR (c)
	      = TREE_VALUE (TREE_CHAIN (num_teams));
	}
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->device)
    {
      tree device;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->device);
      gfc_add_block_to_block (block, &se.pre);
      device = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_DEVICE);
      OMP_CLAUSE_DEVICE_ID (c) = device;

      if (clauses->ancestor)
	OMP_CLAUSE_DEVICE_ANCESTOR (c) = 1;

      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->thread_limit_list)
    {
      tree thread_limit = NULL_TREE;
      for (gfc_expr_list *el = clauses->thread_limit_list; el; el = el->next)
	thread_limit = tree_cons (NULL_TREE,
				  gfc_convert_expr_to_tree (block, el->expr),
				  thread_limit);
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_THREAD_LIMIT);
      OMP_CLAUSE_THREAD_LIMIT_EXPR (c) = nreverse (thread_limit);
      OMP_CLAUSE_THREAD_LIMIT_STRICT (c) = clauses->thread_limit_strict;
      OMP_CLAUSE_THREAD_LIMIT_DIMS (c) = clauses->thread_limit_dims;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  chunk_size = NULL_TREE;
  if (clauses->dist_chunk_size)
    {
      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->dist_chunk_size);
      gfc_add_block_to_block (block, &se.pre);
      chunk_size = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);
    }

  if (clauses->dist_sched_kind != OMP_SCHED_NONE)
    {
      c = build_omp_clause (gfc_get_location (&where),
			    OMP_CLAUSE_DIST_SCHEDULE);
      OMP_CLAUSE_DIST_SCHEDULE_CHUNK_EXPR (c) = chunk_size;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->grainsize)
    {
      tree grainsize;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->grainsize);
      gfc_add_block_to_block (block, &se.pre);
      grainsize = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_GRAINSIZE);
      OMP_CLAUSE_GRAINSIZE_EXPR (c) = grainsize;
      if (clauses->grainsize_strict)
	OMP_CLAUSE_GRAINSIZE_STRICT (c) = 1;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->num_tasks)
    {
      tree num_tasks;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->num_tasks);
      gfc_add_block_to_block (block, &se.pre);
      num_tasks = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NUM_TASKS);
      OMP_CLAUSE_NUM_TASKS_EXPR (c) = num_tasks;
      if (clauses->num_tasks_strict)
	OMP_CLAUSE_NUM_TASKS_STRICT (c) = 1;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->priority)
    {
      tree priority;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->priority);
      gfc_add_block_to_block (block, &se.pre);
      priority = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_PRIORITY);
      OMP_CLAUSE_PRIORITY_EXPR (c) = priority;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->detach)
    {
      tree detach;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->detach);
      gfc_add_block_to_block (block, &se.pre);
      detach = se.expr;
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_DETACH);
      TREE_ADDRESSABLE (detach) = 1;
      OMP_CLAUSE_DECL (c) = detach;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->filter)
    {
      tree filter;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->filter);
      gfc_add_block_to_block (block, &se.pre);
      filter = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_FILTER);
      OMP_CLAUSE_FILTER_EXPR (c) = filter;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->hint)
    {
      tree hint;

      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, clauses->hint);
      gfc_add_block_to_block (block, &se.pre);
      hint = gfc_evaluate_now (se.expr, block);
      gfc_add_block_to_block (block, &se.post);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_HINT);
      OMP_CLAUSE_HINT_EXPR (c) = hint;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->simd)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_SIMD);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->threads)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_THREADS);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->nogroup)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NOGROUP);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  for (int i = 0; i < OMP_DEFAULTMAP_CAT_NUM; i++)
    {
      if (clauses->defaultmap[i] == OMP_DEFAULTMAP_UNSET)
       continue;
      enum omp_clause_defaultmap_kind behavior, category;
      switch ((gfc_omp_defaultmap_category) i)
	{
	case OMP_DEFAULTMAP_CAT_UNCATEGORIZED:
	  category = OMP_CLAUSE_DEFAULTMAP_CATEGORY_UNSPECIFIED;
	  break;
	case OMP_DEFAULTMAP_CAT_ALL:
	  category = OMP_CLAUSE_DEFAULTMAP_CATEGORY_ALL;
	  break;
	case OMP_DEFAULTMAP_CAT_SCALAR:
	  category = OMP_CLAUSE_DEFAULTMAP_CATEGORY_SCALAR;
	  break;
	case OMP_DEFAULTMAP_CAT_AGGREGATE:
	  category = OMP_CLAUSE_DEFAULTMAP_CATEGORY_AGGREGATE;
	  break;
	case OMP_DEFAULTMAP_CAT_ALLOCATABLE:
	  category = OMP_CLAUSE_DEFAULTMAP_CATEGORY_ALLOCATABLE;
	  break;
	case OMP_DEFAULTMAP_CAT_POINTER:
	  category = OMP_CLAUSE_DEFAULTMAP_CATEGORY_POINTER;
	  break;
	default: gcc_unreachable ();
	}
      switch (clauses->defaultmap[i])
	{
	case OMP_DEFAULTMAP_ALLOC:
	  behavior = OMP_CLAUSE_DEFAULTMAP_ALLOC;
	  break;
	case OMP_DEFAULTMAP_TO: behavior = OMP_CLAUSE_DEFAULTMAP_TO; break;
	case OMP_DEFAULTMAP_FROM: behavior = OMP_CLAUSE_DEFAULTMAP_FROM; break;
	case OMP_DEFAULTMAP_TOFROM:
	  behavior = OMP_CLAUSE_DEFAULTMAP_TOFROM;
	  break;
	case OMP_DEFAULTMAP_FIRSTPRIVATE:
	  behavior = OMP_CLAUSE_DEFAULTMAP_FIRSTPRIVATE;
	  break;
	case OMP_DEFAULTMAP_PRESENT:
	  behavior = OMP_CLAUSE_DEFAULTMAP_PRESENT;
	  break;
	case OMP_DEFAULTMAP_NONE: behavior = OMP_CLAUSE_DEFAULTMAP_NONE; break;
	case OMP_DEFAULTMAP_DEFAULT:
	  behavior = OMP_CLAUSE_DEFAULTMAP_DEFAULT;
	  break;
	default: gcc_unreachable ();
	}
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_DEFAULTMAP);
      OMP_CLAUSE_DEFAULTMAP_SET_KIND (c, behavior, category);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->doacross_source)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_DOACROSS);
      OMP_CLAUSE_DOACROSS_KIND (c) = OMP_CLAUSE_DOACROSS_SOURCE;
      OMP_CLAUSE_DOACROSS_DEPEND (c) = clauses->depend_source;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }

  if (clauses->async)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_ASYNC);
      if (clauses->async_expr)
	OMP_CLAUSE_ASYNC_EXPR (c)
	  = gfc_convert_expr_to_tree (block, clauses->async_expr);
      else
	OMP_CLAUSE_ASYNC_EXPR (c) = NULL;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->seq)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_SEQ);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->par_auto)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_AUTO);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->if_present)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_IF_PRESENT);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->finalize)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_FINALIZE);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->independent)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_INDEPENDENT);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->wait_list)
    {
      gfc_expr_list *el;

      for (el = clauses->wait_list; el; el = el->next)
	{
	  c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_WAIT);
	  OMP_CLAUSE_DECL (c) = gfc_convert_expr_to_tree (block, el->expr);
	  OMP_CLAUSE_CHAIN (c) = omp_clauses;
	  omp_clauses = c;
	}
    }
  if (clauses->num_gangs_expr)
    {
      tree num_gangs_var
	= gfc_convert_expr_to_tree (block, clauses->num_gangs_expr);
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NUM_GANGS);
      OMP_CLAUSE_NUM_GANGS_EXPR (c) = num_gangs_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->num_workers_expr)
    {
      tree num_workers_var
	= gfc_convert_expr_to_tree (block, clauses->num_workers_expr);
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_NUM_WORKERS);
      OMP_CLAUSE_NUM_WORKERS_EXPR (c) = num_workers_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->vector_length_expr)
    {
      tree vector_length_var
	= gfc_convert_expr_to_tree (block, clauses->vector_length_expr);
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_VECTOR_LENGTH);
      OMP_CLAUSE_VECTOR_LENGTH_EXPR (c) = vector_length_var;
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->tile_list)
    {
      tree list = NULL_TREE;
      for (gfc_expr_list *el = clauses->tile_list; el; el = el->next)
	list = tree_cons (NULL_TREE, gfc_convert_expr_to_tree (block, el->expr),
			  list);

      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_TILE);
      OMP_CLAUSE_TILE_LIST (c) = nreverse (list);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
    }
  if (clauses->vector)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_VECTOR);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);

      if (clauses->vector_expr)
	{
	  tree vector_var
	    = gfc_convert_expr_to_tree (block, clauses->vector_expr);
	  OMP_CLAUSE_VECTOR_EXPR (c) = vector_var;

	  /* TODO: We're not capturing location information for individual
	     clauses.  However, if we have an expression attached to the
	     clause, that one provides better location information.  */
	  OMP_CLAUSE_LOCATION (c)
	    = gfc_get_location (&clauses->vector_expr->where);
	}
    }
  if (clauses->worker)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_WORKER);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);

      if (clauses->worker_expr)
	{
	  tree worker_var
	    = gfc_convert_expr_to_tree (block, clauses->worker_expr);
	  OMP_CLAUSE_WORKER_EXPR (c) = worker_var;

	  /* TODO: We're not capturing location information for individual
	     clauses.  However, if we have an expression attached to the
	     clause, that one provides better location information.  */
	  OMP_CLAUSE_LOCATION (c)
	    = gfc_get_location (&clauses->worker_expr->where);
	}
    }
  if (clauses->gang)
    {
      tree arg;
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_GANG);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);

      if (clauses->gang_num_expr)
	{
	  arg = gfc_convert_expr_to_tree (block, clauses->gang_num_expr);
	  OMP_CLAUSE_GANG_EXPR (c) = arg;

	  /* TODO: We're not capturing location information for individual
	     clauses.  However, if we have an expression attached to the
	     clause, that one provides better location information.  */
	  OMP_CLAUSE_LOCATION (c)
	    = gfc_get_location (&clauses->gang_num_expr->where);
	}

      if (clauses->gang_static)
	{
	  arg = clauses->gang_static_expr
	    ? gfc_convert_expr_to_tree (block, clauses->gang_static_expr)
	    : integer_minus_one_node;
	  OMP_CLAUSE_GANG_STATIC_EXPR (c) = arg;
	}
    }
  if (clauses->bind != OMP_BIND_UNSET)
    {
      c = build_omp_clause (gfc_get_location (&where), OMP_CLAUSE_BIND);
      omp_clauses = gfc_trans_add_clause (c, omp_clauses);
      switch (clauses->bind)
	{
	case OMP_BIND_TEAMS:
	  OMP_CLAUSE_BIND_KIND (c) = OMP_CLAUSE_BIND_TEAMS;
	  break;
	case OMP_BIND_PARALLEL:
	  OMP_CLAUSE_BIND_KIND (c) = OMP_CLAUSE_BIND_PARALLEL;
	  break;
	case OMP_BIND_THREAD:
	  OMP_CLAUSE_BIND_KIND (c) = OMP_CLAUSE_BIND_THREAD;
	  break;
	default:
	  gcc_unreachable ();
	}
    }
  /* OpenACC 'nohost' clauses cannot appear here.  */
  gcc_checking_assert (!clauses->nohost);

  /* OpenACC 'device_num' and 'device_type' clauses cannot appear here.  */
  gcc_checking_assert (!clauses->device_num_expr
		       && !clauses->oacc_device_type_present);

  return nreverse (omp_clauses);
}

/* Like gfc_trans_code, but force creation of a BIND_EXPR around it.  */

static tree
gfc_trans_omp_code (gfc_code *code, bool force_empty)
{
  tree stmt;

  pushlevel ();
  stmt = gfc_trans_code (code);
  if (TREE_CODE (stmt) != BIND_EXPR)
    {
      if (!IS_EMPTY_STMT (stmt) || force_empty)
	{
	  tree block = poplevel (1, 0);
	  stmt = build3_v (BIND_EXPR, NULL, stmt, block);
	}
      else
	poplevel (0, 0);
    }
  else
    poplevel (0, 0);
  return stmt;
}

/* Translate OpenACC 'parallel', 'kernels', 'serial', 'data', 'host_data'
   construct. */

static tree
gfc_trans_oacc_construct (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, oacc_clauses;
  enum tree_code construct_code;

  switch (code->op)
    {
      case EXEC_OACC_PARALLEL:
	construct_code = OACC_PARALLEL;
	break;
      case EXEC_OACC_KERNELS:
	construct_code = OACC_KERNELS;
	break;
      case EXEC_OACC_SERIAL:
	construct_code = OACC_SERIAL;
	break;
      case EXEC_OACC_DATA:
	construct_code = OACC_DATA;
	break;
      case EXEC_OACC_HOST_DATA:
	construct_code = OACC_HOST_DATA;
	break;
      default:
	gcc_unreachable ();
    }

  gfc_start_block (&block);
  oacc_clauses = gfc_trans_omp_clauses (&block, code->ext.omp_clauses,
					code->loc, GFC_ORT_ACC);
  pushlevel ();
  stmt = gfc_trans_omp_code (code->block->next, true);
  stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  stmt = build2_loc (gfc_get_location (&code->loc), construct_code,
		     void_type_node, stmt, oacc_clauses);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

/* update, enter_data, exit_data, cache, init, set, shutdown.  */
static tree
gfc_trans_oacc_executable_directive (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, oacc_clauses;
  enum tree_code construct_code;

  switch (code->op)
    {
      case EXEC_OACC_UPDATE:
	construct_code = OACC_UPDATE;
	break;
      case EXEC_OACC_ENTER_DATA:
	construct_code = OACC_ENTER_DATA;
	break;
      case EXEC_OACC_EXIT_DATA:
	construct_code = OACC_EXIT_DATA;
	break;
      case EXEC_OACC_CACHE:
	construct_code = OACC_CACHE;
	break;
      case EXEC_OACC_INIT:
      case EXEC_OACC_SHUTDOWN:
      case EXEC_OACC_SET:
	goto builtin_oacc_exec_directive;
      default:
	gcc_unreachable ();
    }

  gfc_start_block (&block);
  oacc_clauses
    = gfc_trans_omp_clauses (&block, code->ext.omp_clauses, code->loc,
			     construct_code == OACC_EXIT_DATA
			     ? GFC_ORT_ACC_EXIT_DATA
			     : GFC_ORT_ACC);
  stmt = build1_loc (input_location, construct_code, void_type_node,
		     oacc_clauses);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);

builtin_oacc_exec_directive:

  enum built_in_function builtin_code;

  switch (code->op)
  {
    case EXEC_OACC_INIT:
      builtin_code = BUILT_IN_GOACC_INIT;
      break;
    case EXEC_OACC_SHUTDOWN:
      builtin_code = BUILT_IN_GOACC_SHUTDOWN;
      break;
    case EXEC_OACC_SET:
      builtin_code = BUILT_IN_GOACC_SET_DEVICE;
      break;
    default:
      gcc_unreachable ();
  }

  location_t loc = input_location;
  gfc_omp_clauses *clauses = code->ext.omp_clauses;

  gfc_start_block (&block);

  tree n_device;
  if (clauses->device_num_expr)
    n_device = gfc_convert_expr_to_tree (&block, clauses->device_num_expr);
  else
    /* no 'device_num' clause specified by
       the user, we don't modify the value of ICV
       'acc-current-device-num-var' or we do not
       take any action in init and shutdown directive
       using -1 value.  */
    n_device = build_int_cst (integer_type_node, -1);

  /* GOMP_DEVICE_NONE is used to make the operation
     in all the devices.

     GOMP_DEVICE_DEFAULT is used in set directive
     to do nothing if the clause do not appear.  */
  int device_type = code->op == EXEC_OACC_SET ?
		    GOMP_DEVICE_DEFAULT	      :
		    GOMP_DEVICE_NONE;
  if (clauses->oacc_device_type_present)
    device_type = clauses->oacc_device_type;

  tree d_type = build_int_cst (integer_type_node, device_type);

  stmt = builtin_decl_explicit (builtin_code);

  stmt = build_call_expr_loc (loc, stmt, 2, n_device, d_type);

  if (clauses->if_expr)
    stmt = build3_loc (input_location, COND_EXPR, void_type_node,
		       gfc_convert_expr_to_tree (&block, clauses->if_expr),
		       stmt, NULL_TREE);

  gfc_add_expr_to_block (&block, stmt);

  return gfc_finish_block (&block);
}

static tree
gfc_trans_oacc_wait_directive (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, t;
  vec<tree, va_gc> *args;
  int nparms = 0;
  gfc_expr_list *el;
  gfc_omp_clauses *clauses = code->ext.omp_clauses;
  location_t loc = input_location;

  for (el = clauses->wait_list; el; el = el->next)
    nparms++;

  vec_alloc (args, nparms + 2);
  stmt = builtin_decl_explicit (BUILT_IN_GOACC_WAIT);

  gfc_start_block (&block);

  if (clauses->async_expr)
    t = gfc_convert_expr_to_tree (&block, clauses->async_expr);
  else
    t = build_int_cst (integer_type_node, -2);

  args->quick_push (t);
  args->quick_push (build_int_cst (integer_type_node, nparms));

  for (el = clauses->wait_list; el; el = el->next)
    args->quick_push (gfc_convert_expr_to_tree (&block, el->expr));

  stmt = build_call_expr_loc_vec (loc, stmt, args);
  if (clauses->if_expr)
    stmt = build3_loc (input_location, COND_EXPR, void_type_node,
		       gfc_convert_expr_to_tree (&block, clauses->if_expr),
		       stmt, NULL_TREE);
  gfc_add_expr_to_block (&block, stmt);

  vec_free (args);

  return gfc_finish_block (&block);
}

static tree gfc_trans_omp_sections (gfc_code *, gfc_omp_clauses *);
static tree gfc_trans_omp_workshare (gfc_code *, gfc_omp_clauses *);

static tree
gfc_trans_omp_allocators (gfc_code *code)
{
  static bool warned = false;
  gfc_omp_namelist *omp_allocate
    = code->ext.omp_clauses->lists[OMP_LIST_ALLOCATE];
  if (!flag_openmp_allocators && !warned)
    {
      omp_allocate = NULL;
      gfc_error ("%<!$OMP %s%> at %L requires %<-fopenmp-allocators%>",
		 code->op == EXEC_OMP_ALLOCATE ? "ALLOCATE" : "ALLOCATORS",
		 &code->loc);
      warning (0, "All files that might deallocate such a variable must be "
		  "compiled with %<-fopenmp-allocators%>");
      inform (UNKNOWN_LOCATION,
	      "This includes explicit DEALLOCATE, reallocation on intrinsic "
	      "assignment, INTENT(OUT) for allocatable dummy arguments, and "
	      "reallocation of allocatable components allocated with an "
	      "OpenMP allocator");
      warned = true;
    }
  return gfc_trans_allocate (code->block->next, omp_allocate);
}

static tree
gfc_trans_omp_assume (gfc_code *code)
{
  stmtblock_t block;
  gfc_init_block (&block);
  gfc_omp_assumptions *assume = code->ext.omp_clauses->assume;
  if (assume)
    for (gfc_expr_list *el = assume->holds; el; el = el->next)
      {
	location_t loc = gfc_get_location (&el->expr->where);
	gfc_se se;
	gfc_init_se (&se, NULL);
	gfc_conv_expr (&se, el->expr);
	tree t;
	if (se.pre.head == NULL_TREE && se.post.head == NULL_TREE)
	  t = se.expr;
	else
	  {
	    tree var = create_tmp_var_raw (boolean_type_node);
	    DECL_CONTEXT (var) = current_function_decl;
	    stmtblock_t block2;
	    gfc_init_block (&block2);
	    gfc_add_block_to_block (&block2, &se.pre);
	    gfc_add_modify_loc (loc, &block2, var,
	    			fold_convert_loc (loc, boolean_type_node,
						  se.expr));
	    gfc_add_block_to_block (&block2, &se.post);
	    t = gfc_finish_block (&block2);
	    t = build4 (TARGET_EXPR, boolean_type_node, var, t, NULL, NULL);
	  }
	t = build_call_expr_internal_loc (loc, IFN_ASSUME,
					  void_type_node, 1, t);
	gfc_add_expr_to_block (&block, t);
      }
  gfc_add_expr_to_block (&block, gfc_trans_omp_code (code->block->next, true));
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_atomic (gfc_code *code)
{
  gfc_code *atomic_code = code->block;
  gfc_se lse;
  gfc_se rse;
  gfc_se vse;
  gfc_expr *expr1, *expr2, *e, *capture_expr1 = NULL, *capture_expr2 = NULL;
  gfc_symbol *var;
  stmtblock_t block;
  tree lhsaddr, type, rhs, x, compare = NULL_TREE, comp_tgt = NULL_TREE;
  enum tree_code op = ERROR_MARK;
  enum tree_code aop = OMP_ATOMIC;
  bool var_on_left = false, else_branch = false;
  enum omp_memory_order mo, fail_mo;
  switch (atomic_code->ext.omp_clauses->memorder)
    {
    case OMP_MEMORDER_UNSET: mo = OMP_MEMORY_ORDER_UNSPECIFIED; break;
    case OMP_MEMORDER_ACQ_REL: mo = OMP_MEMORY_ORDER_ACQ_REL; break;
    case OMP_MEMORDER_ACQUIRE: mo = OMP_MEMORY_ORDER_ACQUIRE; break;
    case OMP_MEMORDER_RELAXED: mo = OMP_MEMORY_ORDER_RELAXED; break;
    case OMP_MEMORDER_RELEASE: mo = OMP_MEMORY_ORDER_RELEASE; break;
    case OMP_MEMORDER_SEQ_CST: mo = OMP_MEMORY_ORDER_SEQ_CST; break;
    default: gcc_unreachable ();
    }
  switch (atomic_code->ext.omp_clauses->fail)
    {
    case OMP_MEMORDER_UNSET: fail_mo = OMP_FAIL_MEMORY_ORDER_UNSPECIFIED; break;
    case OMP_MEMORDER_ACQUIRE: fail_mo = OMP_FAIL_MEMORY_ORDER_ACQUIRE; break;
    case OMP_MEMORDER_RELAXED: fail_mo = OMP_FAIL_MEMORY_ORDER_RELAXED; break;
    case OMP_MEMORDER_SEQ_CST: fail_mo = OMP_FAIL_MEMORY_ORDER_SEQ_CST; break;
    default: gcc_unreachable ();
    }
  mo = (omp_memory_order) (mo | fail_mo);

  code = code->block->next;
  if (atomic_code->ext.omp_clauses->compare)
    {
      gfc_expr *comp_expr;
      if (code->op == EXEC_IF)
	{
	  comp_expr = code->block->expr1;
	  gcc_assert (code->block->next->op == EXEC_ASSIGN);
	  expr1 = code->block->next->expr1;
	  expr2 = code->block->next->expr2;
	  if (code->block->block)
	    {
	      gcc_assert (atomic_code->ext.omp_clauses->capture
			  && code->block->block->next->op == EXEC_ASSIGN);
	      else_branch = true;
	      aop = OMP_ATOMIC_CAPTURE_OLD;
	      capture_expr1 = code->block->block->next->expr1;
	      capture_expr2 = code->block->block->next->expr2;
	    }
	  else if (atomic_code->ext.omp_clauses->capture)
	    {
	      gcc_assert (code->next->op == EXEC_ASSIGN);
	      aop = OMP_ATOMIC_CAPTURE_NEW;
	      capture_expr1 = code->next->expr1;
	      capture_expr2 = code->next->expr2;
	    }
	}
      else
	{
	  gcc_assert (atomic_code->ext.omp_clauses->capture
		      && code->op == EXEC_ASSIGN
		      && code->next->op == EXEC_IF);
	  aop = OMP_ATOMIC_CAPTURE_OLD;
	  capture_expr1 = code->expr1;
	  capture_expr2 = code->expr2;
	  expr1 = code->next->block->next->expr1;
	  expr2 = code->next->block->next->expr2;
	  comp_expr = code->next->block->expr1;
	}
      gfc_init_se (&lse, NULL);
      gfc_conv_expr (&lse, comp_expr->value.op.op2);
      gfc_add_block_to_block (&block, &lse.pre);
      compare = lse.expr;
      var = expr1->symtree->n.sym;
    }
  else
    {
      gcc_assert (code->op == EXEC_ASSIGN);
      expr1 = code->expr1;
      expr2 = code->expr2;
      if (atomic_code->ext.omp_clauses->capture
	  && (expr2->expr_type == EXPR_VARIABLE
	      || (expr2->expr_type == EXPR_FUNCTION
		  && expr2->value.function.isym
		  && expr2->value.function.isym->id == GFC_ISYM_CONVERSION
		  && (expr2->value.function.actual->expr->expr_type
		      == EXPR_VARIABLE))))
	{
	  capture_expr1 = expr1;
	  capture_expr2 = expr2;
	  expr1 = code->next->expr1;
	  expr2 = code->next->expr2;
	  aop = OMP_ATOMIC_CAPTURE_OLD;
	}
      else if (atomic_code->ext.omp_clauses->capture)
	{
	  aop = OMP_ATOMIC_CAPTURE_NEW;
	  capture_expr1 = code->next->expr1;
	  capture_expr2 = code->next->expr2;
	}
      var = expr1->symtree->n.sym;
    }

  gfc_init_se (&lse, NULL);
  gfc_init_se (&rse, NULL);
  gfc_init_se (&vse, NULL);
  gfc_start_block (&block);

  if (((atomic_code->ext.omp_clauses->atomic_op & GFC_OMP_ATOMIC_MASK)
       != GFC_OMP_ATOMIC_WRITE)
      && expr2->expr_type == EXPR_FUNCTION
      && expr2->value.function.isym
      && expr2->value.function.isym->id == GFC_ISYM_CONVERSION)
    expr2 = expr2->value.function.actual->expr;

  if ((atomic_code->ext.omp_clauses->atomic_op & GFC_OMP_ATOMIC_MASK)
      == GFC_OMP_ATOMIC_READ)
    {
      gfc_conv_expr (&vse, expr1);
      gfc_add_block_to_block (&block, &vse.pre);

      gfc_conv_expr (&lse, expr2);
      gfc_add_block_to_block (&block, &lse.pre);
      type = TREE_TYPE (lse.expr);
      lhsaddr = gfc_build_addr_expr (NULL, lse.expr);

      x = build1 (OMP_ATOMIC_READ, type, lhsaddr);
      OMP_ATOMIC_MEMORY_ORDER (x) = mo;
      x = convert (TREE_TYPE (vse.expr), x);
      gfc_add_modify (&block, vse.expr, x);

      gfc_add_block_to_block (&block, &lse.pre);
      gfc_add_block_to_block (&block, &rse.pre);

      return gfc_finish_block (&block);
    }

  if (capture_expr2
      && capture_expr2->expr_type == EXPR_FUNCTION
      && capture_expr2->value.function.isym
      && capture_expr2->value.function.isym->id == GFC_ISYM_CONVERSION)
    capture_expr2 = capture_expr2->value.function.actual->expr;
  gcc_assert (!capture_expr2 || capture_expr2->expr_type == EXPR_VARIABLE);

  if (aop == OMP_ATOMIC_CAPTURE_OLD)
    {
      gfc_conv_expr (&vse, capture_expr1);
      gfc_add_block_to_block (&block, &vse.pre);
      gfc_conv_expr (&lse, capture_expr2);
      gfc_add_block_to_block (&block, &lse.pre);
      gfc_init_se (&lse, NULL);
    }

  gfc_conv_expr (&lse, expr1);
  gfc_add_block_to_block (&block, &lse.pre);
  type = TREE_TYPE (lse.expr);
  lhsaddr = gfc_build_addr_expr (NULL, lse.expr);

  if (((atomic_code->ext.omp_clauses->atomic_op & GFC_OMP_ATOMIC_MASK)
       == GFC_OMP_ATOMIC_WRITE)
      || (atomic_code->ext.omp_clauses->atomic_op & GFC_OMP_ATOMIC_SWAP)
      || compare)
    {
      gfc_conv_expr (&rse, expr2);
      gfc_add_block_to_block (&block, &rse.pre);
    }
  else if (expr2->expr_type == EXPR_OP)
    {
      gfc_expr *e;
      switch (expr2->value.op.op)
	{
	case INTRINSIC_PLUS:
	  op = PLUS_EXPR;
	  break;
	case INTRINSIC_TIMES:
	  op = MULT_EXPR;
	  break;
	case INTRINSIC_MINUS:
	  op = MINUS_EXPR;
	  break;
	case INTRINSIC_DIVIDE:
	  if (expr2->ts.type == BT_INTEGER)
	    op = TRUNC_DIV_EXPR;
	  else
	    op = RDIV_EXPR;
	  break;
	case INTRINSIC_AND:
	  op = TRUTH_ANDIF_EXPR;
	  break;
	case INTRINSIC_OR:
	  op = TRUTH_ORIF_EXPR;
	  break;
	case INTRINSIC_EQV:
	  op = EQ_EXPR;
	  break;
	case INTRINSIC_NEQV:
	  op = NE_EXPR;
	  break;
	default:
	  gcc_unreachable ();
	}
      e = expr2->value.op.op1;
      if (e->expr_type == EXPR_FUNCTION
	  && e->value.function.isym
	  && e->value.function.isym->id == GFC_ISYM_CONVERSION)
	e = e->value.function.actual->expr;
      if (e->expr_type == EXPR_VARIABLE
	  && e->symtree != NULL
	  && e->symtree->n.sym == var)
	{
	  expr2 = expr2->value.op.op2;
	  var_on_left = true;
	}
      else
	{
	  e = expr2->value.op.op2;
	  if (e->expr_type == EXPR_FUNCTION
	      && e->value.function.isym
	      && e->value.function.isym->id == GFC_ISYM_CONVERSION)
	    e = e->value.function.actual->expr;
	  gcc_assert (e->expr_type == EXPR_VARIABLE
		      && e->symtree != NULL
		      && e->symtree->n.sym == var);
	  expr2 = expr2->value.op.op1;
	  var_on_left = false;
	}
      gfc_conv_expr (&rse, expr2);
      gfc_add_block_to_block (&block, &rse.pre);
    }
  else
    {
      gcc_assert (expr2->expr_type == EXPR_FUNCTION);
      switch (expr2->value.function.isym->id)
	{
	case GFC_ISYM_MIN:
	  op = MIN_EXPR;
	  break;
	case GFC_ISYM_MAX:
	  op = MAX_EXPR;
	  break;
	case GFC_ISYM_IAND:
	  op = BIT_AND_EXPR;
	  break;
	case GFC_ISYM_IOR:
	  op = BIT_IOR_EXPR;
	  break;
	case GFC_ISYM_IEOR:
	  op = BIT_XOR_EXPR;
	  break;
	default:
	  gcc_unreachable ();
	}
      e = expr2->value.function.actual->expr;
      if (e->expr_type == EXPR_FUNCTION
	  && e->value.function.isym
	  && e->value.function.isym->id == GFC_ISYM_CONVERSION)
	e = e->value.function.actual->expr;
      gcc_assert (e->expr_type == EXPR_VARIABLE
		  && e->symtree != NULL
		  && e->symtree->n.sym == var);

      gfc_conv_expr (&rse, expr2->value.function.actual->next->expr);
      gfc_add_block_to_block (&block, &rse.pre);
      if (expr2->value.function.actual->next->next != NULL)
	{
	  tree accum = gfc_create_var (TREE_TYPE (rse.expr), NULL);
	  gfc_actual_arglist *arg;

	  gfc_add_modify (&block, accum, rse.expr);
	  for (arg = expr2->value.function.actual->next->next; arg;
	       arg = arg->next)
	    {
	      gfc_init_block (&rse.pre);
	      gfc_conv_expr (&rse, arg->expr);
	      gfc_add_block_to_block (&block, &rse.pre);
	      x = fold_build2_loc (input_location, op, TREE_TYPE (accum),
				   accum, rse.expr);
	      gfc_add_modify (&block, accum, x);
	    }

	  rse.expr = accum;
	}

      expr2 = expr2->value.function.actual->next->expr;
    }

  lhsaddr = save_expr (lhsaddr);
  if (TREE_CODE (lhsaddr) != SAVE_EXPR
      && (TREE_CODE (lhsaddr) != ADDR_EXPR
	  || !VAR_P (TREE_OPERAND (lhsaddr, 0))))
    {
      /* Make sure LHS is simple enough so that goa_lhs_expr_p can recognize
	 it even after unsharing function body.  */
      tree var = create_tmp_var_raw (TREE_TYPE (lhsaddr));
      DECL_CONTEXT (var) = current_function_decl;
      lhsaddr = build4 (TARGET_EXPR, TREE_TYPE (lhsaddr), var, lhsaddr,
			NULL_TREE, NULL_TREE);
    }

  if (compare)
    {
      tree var = create_tmp_var_raw (TREE_TYPE (lhsaddr));
      DECL_CONTEXT (var) = current_function_decl;
      lhsaddr = build4 (TARGET_EXPR, TREE_TYPE (lhsaddr), var, lhsaddr, NULL,
			NULL);
      lse.expr = build_fold_indirect_ref_loc (input_location, lhsaddr);
      compare = convert (TREE_TYPE (lse.expr), compare);
      compare = fold_build2_loc (input_location, EQ_EXPR, boolean_type_node,
				 lse.expr, compare);
    }

  if (expr2->expr_type == EXPR_VARIABLE || compare)
    rhs = rse.expr;
  else
    rhs = gfc_evaluate_now (rse.expr, &block);

  if (((atomic_code->ext.omp_clauses->atomic_op & GFC_OMP_ATOMIC_MASK)
       == GFC_OMP_ATOMIC_WRITE)
      || (atomic_code->ext.omp_clauses->atomic_op & GFC_OMP_ATOMIC_SWAP)
      || compare)
    x = rhs;
  else
    {
      x = convert (TREE_TYPE (rhs),
		   build_fold_indirect_ref_loc (input_location, lhsaddr));
      if (var_on_left)
	x = fold_build2_loc (input_location, op, TREE_TYPE (rhs), x, rhs);
      else
	x = fold_build2_loc (input_location, op, TREE_TYPE (rhs), rhs, x);
    }

  if (TREE_CODE (TREE_TYPE (rhs)) == COMPLEX_TYPE
      && TREE_CODE (type) != COMPLEX_TYPE)
    x = fold_build1_loc (input_location, REALPART_EXPR,
			 TREE_TYPE (TREE_TYPE (rhs)), x);

  gfc_add_block_to_block (&block, &lse.pre);
  gfc_add_block_to_block (&block, &rse.pre);

  if (aop == OMP_ATOMIC_CAPTURE_NEW)
    {
      gfc_conv_expr (&vse, capture_expr1);
      gfc_add_block_to_block (&block, &vse.pre);
      gfc_add_block_to_block (&block, &lse.pre);
    }

  if (compare && else_branch)
    {
      tree var2 = create_tmp_var_raw (boolean_type_node);
      DECL_CONTEXT (var2) = current_function_decl;
      comp_tgt = build4 (TARGET_EXPR, boolean_type_node, var2,
			 boolean_false_node, NULL, NULL);
      compare = fold_build2_loc (input_location, MODIFY_EXPR, TREE_TYPE (var2),
				 var2, compare);
      TREE_OPERAND (compare, 0) = comp_tgt;
      compare = omit_one_operand_loc (input_location, boolean_type_node,
				      compare, comp_tgt);
    }

  if (compare)
    x = build3_loc (input_location, COND_EXPR, type, compare,
		    convert (type, x), lse.expr);

  if (aop == OMP_ATOMIC)
    {
      x = build2_v (OMP_ATOMIC, lhsaddr, convert (type, x));
      OMP_ATOMIC_MEMORY_ORDER (x) = mo;
      OMP_ATOMIC_WEAK (x) = atomic_code->ext.omp_clauses->weak;
      gfc_add_expr_to_block (&block, x);
    }
  else
    {
      x = build2 (aop, type, lhsaddr, convert (type, x));
      OMP_ATOMIC_MEMORY_ORDER (x) = mo;
      OMP_ATOMIC_WEAK (x) = atomic_code->ext.omp_clauses->weak;
      if (compare && else_branch)
	{
	  tree vtmp = create_tmp_var_raw (TREE_TYPE (x));
	  DECL_CONTEXT (vtmp) = current_function_decl;
	  x = fold_build2_loc (input_location, MODIFY_EXPR,
			       TREE_TYPE (vtmp), vtmp, x);
	  vtmp = build4 (TARGET_EXPR, TREE_TYPE (vtmp), vtmp,
			 build_zero_cst (TREE_TYPE (vtmp)), NULL, NULL);
	  TREE_OPERAND (x, 0) = vtmp;
	  tree x2 = convert (TREE_TYPE (vse.expr), vtmp);
	  x2 = fold_build2_loc (input_location, MODIFY_EXPR,
			       TREE_TYPE (vse.expr), vse.expr, x2);
	  x2 = build3_loc (input_location, COND_EXPR, void_type_node, comp_tgt,
			   void_node, x2);
	  x = omit_one_operand_loc (input_location, TREE_TYPE (x2), x2, x);
	  gfc_add_expr_to_block (&block, x);
	}
      else
	{
	  x = convert (TREE_TYPE (vse.expr), x);
	  gfc_add_modify (&block, vse.expr, x);
	}
    }

  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_barrier (void)
{
  tree decl = builtin_decl_explicit (BUILT_IN_GOMP_BARRIER);
  return build_call_expr_loc (input_location, decl, 1,
			      build_int_cst (integer_type_node,
					     GOMP_BARRIER_EXPLICIT));
}

static tree
gfc_trans_omp_cancel (gfc_code *code)
{
  int mask = 0;
  tree ifc = boolean_true_node;
  stmtblock_t block;
  switch (code->ext.omp_clauses->cancel)
    {
    case OMP_CANCEL_PARALLEL: mask = 1; break;
    case OMP_CANCEL_DO: mask = 2; break;
    case OMP_CANCEL_SECTIONS: mask = 4; break;
    case OMP_CANCEL_TASKGROUP: mask = 8; break;
    default: gcc_unreachable ();
    }
  gfc_start_block (&block);
  if (code->ext.omp_clauses->if_expr
      || code->ext.omp_clauses->if_exprs[OMP_IF_CANCEL])
    {
      gfc_se se;
      tree if_var;

      gcc_assert ((code->ext.omp_clauses->if_expr == NULL)
		  ^ (code->ext.omp_clauses->if_exprs[OMP_IF_CANCEL] == NULL));
      gfc_init_se (&se, NULL);
      gfc_conv_expr (&se, code->ext.omp_clauses->if_expr != NULL
			  ? code->ext.omp_clauses->if_expr
			  : code->ext.omp_clauses->if_exprs[OMP_IF_CANCEL]);
      gfc_add_block_to_block (&block, &se.pre);
      if_var = gfc_evaluate_now (se.expr, &block);
      gfc_add_block_to_block (&block, &se.post);
      tree type = TREE_TYPE (if_var);
      ifc = fold_build2_loc (input_location, NE_EXPR,
			     boolean_type_node, if_var,
			     build_zero_cst (type));
    }
  tree decl = builtin_decl_explicit (BUILT_IN_GOMP_CANCEL);
  tree c_bool_type = TREE_TYPE (TREE_TYPE (decl));
  ifc = fold_convert (c_bool_type, ifc);
  gfc_add_expr_to_block (&block,
			 build_call_expr_loc (input_location, decl, 2,
					      build_int_cst (integer_type_node,
							     mask), ifc));
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_cancellation_point (gfc_code *code)
{
  int mask = 0;
  switch (code->ext.omp_clauses->cancel)
    {
    case OMP_CANCEL_PARALLEL: mask = 1; break;
    case OMP_CANCEL_DO: mask = 2; break;
    case OMP_CANCEL_SECTIONS: mask = 4; break;
    case OMP_CANCEL_TASKGROUP: mask = 8; break;
    default: gcc_unreachable ();
    }
  tree decl = builtin_decl_explicit (BUILT_IN_GOMP_CANCELLATION_POINT);
  return build_call_expr_loc (input_location, decl, 1,
			      build_int_cst (integer_type_node, mask));
}

static tree
gfc_trans_omp_critical (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, name = NULL_TREE;
  if (code->ext.omp_clauses->critical_name != NULL)
    name = get_identifier (code->ext.omp_clauses->critical_name);
  gfc_start_block (&block);
  stmt = make_node (OMP_CRITICAL);
  SET_EXPR_LOCATION (stmt, gfc_get_location (&code->loc));
  TREE_TYPE (stmt) = void_type_node;
  OMP_CRITICAL_BODY (stmt) = gfc_trans_code (code->block->next);
  OMP_CRITICAL_NAME (stmt) = name;
  OMP_CRITICAL_CLAUSES (stmt) = gfc_trans_omp_clauses (&block,
						       code->ext.omp_clauses,
						       code->loc);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

typedef struct dovar_init_d {
  gfc_symbol *sym;
  tree var;
  tree init;
  bool non_unit_iter;
} dovar_init;

static bool
gfc_nonrect_loop_expr (stmtblock_t *pblock, gfc_se *sep, int loop_n,
		       gfc_code *code, gfc_expr *expr, vec<dovar_init> *inits,
		       int simple, gfc_expr *curr_loop_var)
{
  int i;
  for (i = 0; i < loop_n; i++)
    {
      gcc_assert (code->ext.iterator->var->expr_type == EXPR_VARIABLE);
      if (gfc_find_sym_in_expr (code->ext.iterator->var->symtree->n.sym, expr))
	break;
      code = code->block->next;
    }
  if (i >= loop_n)
    return false;

  /* Canonical format: TREE_VEC with [var, multiplier, offset].  */
  gfc_symbol *var = code->ext.iterator->var->symtree->n.sym;

  tree tree_var = NULL_TREE;
  tree a1 = integer_one_node;
  tree a2 = integer_zero_node;

  if (!simple)
    {
      /* FIXME: Handle non-const iter steps, cf. PR fortran/110735.  */
      sorry_at (gfc_get_location (&curr_loop_var->where),
		"non-rectangular loop nest with non-constant step for %qs",
		curr_loop_var->symtree->n.sym->name);
      return false;
    }

  dovar_init *di;
  unsigned ix;
  FOR_EACH_VEC_ELT (*inits, ix, di)
    if (di->sym == var)
      {
	if (!di->non_unit_iter)
	  {
	    tree_var = di->init;
	    gcc_assert (DECL_P (tree_var));
	    break;
	  }
	else
	  {
	    /* FIXME: Handle non-const iter steps, cf. PR fortran/110735.  */
	    sorry_at (gfc_get_location (&code->loc),
		      "non-rectangular loop nest with non-constant step "
		      "for %qs", var->name);
	    inform (gfc_get_location (&expr->where), "Used here");
	    return false;
	  }
      }
  if (tree_var == NULL_TREE)
    tree_var = var->backend_decl;

  if (expr->expr_type == EXPR_VARIABLE)
    gcc_assert (expr->symtree->n.sym == var);
  else if (expr->expr_type != EXPR_OP
	   || (expr->value.op.op != INTRINSIC_TIMES
	       && expr->value.op.op != INTRINSIC_PLUS
	       && expr->value.op.op != INTRINSIC_MINUS))
    gcc_unreachable ();
  else
    {
      gfc_se se;
      gfc_expr *et = NULL, *eo = NULL, *e = expr;
      if (expr->value.op.op != INTRINSIC_TIMES)
	{
	  if (gfc_find_sym_in_expr (var, expr->value.op.op1))
	    {
	      e = expr->value.op.op1;
	      eo = expr->value.op.op2;
	    }
	  else
	    {
	      eo = expr->value.op.op1;
	      e = expr->value.op.op2;
	    }
	}
      if (e->value.op.op == INTRINSIC_TIMES)
	{
	  if (e->value.op.op1->expr_type == EXPR_VARIABLE
	      && e->value.op.op1->symtree->n.sym == var)
	    et = e->value.op.op2;
	  else
	    {
	      et = e->value.op.op1;
	      gcc_assert (e->value.op.op2->expr_type == EXPR_VARIABLE
			  && e->value.op.op2->symtree->n.sym == var);
	    }
	}
      else
	gcc_assert (e->expr_type == EXPR_VARIABLE && e->symtree->n.sym == var);
      if (et != NULL)
	{
	  gfc_init_se (&se, NULL);
	  gfc_conv_expr_val (&se, et);
	  gfc_add_block_to_block (pblock, &se.pre);
	  a1 = se.expr;
	}
      if (eo != NULL)
	{
	  gfc_init_se (&se, NULL);
	  gfc_conv_expr_val (&se, eo);
	  gfc_add_block_to_block (pblock, &se.pre);
	  a2 = se.expr;
	  if (expr->value.op.op == INTRINSIC_MINUS && expr->value.op.op2 == eo)
	    /* outer-var - a2.  */
	    a2 = fold_build1 (NEGATE_EXPR, TREE_TYPE (a2), a2);
	  else if (expr->value.op.op == INTRINSIC_MINUS)
	    /* a2 - outer-var.  */
	    a1 = fold_build1 (NEGATE_EXPR, TREE_TYPE (a1), a1);
	}
      a1 = DECL_P (a1) ? a1 : gfc_evaluate_now (a1, pblock);
      a2 = DECL_P (a2) ? a2 : gfc_evaluate_now (a2, pblock);
    }

  gfc_init_se (sep, NULL);
  sep->expr = make_tree_vec (3);
  TREE_VEC_ELT (sep->expr, 0) = tree_var;
  TREE_VEC_ELT (sep->expr, 1) = fold_convert (TREE_TYPE (tree_var), a1);
  TREE_VEC_ELT (sep->expr, 2) = fold_convert (TREE_TYPE (tree_var), a2);

  return true;
}

int
gfc_expr_list_len (gfc_expr_list *list)
{
  unsigned len = 0;
  for (; list; list = list->next)
    len++;

  return len;
}

static tree
gfc_trans_omp_do (gfc_code *code, gfc_exec_op op, stmtblock_t *pblock,
		  gfc_omp_clauses *do_clauses, tree par_clauses)
{
  gfc_se se;
  tree dovar, stmt, from, to, step, type, init, cond, incr, orig_decls;
  tree local_dovar = NULL_TREE, cycle_label, tmp, omp_clauses;
  stmtblock_t block;
  stmtblock_t body;
  gfc_omp_clauses *clauses = code->ext.omp_clauses;
  int i, collapse = clauses->collapse;
  vec<dovar_init> inits = vNULL;
  dovar_init *di;
  unsigned ix;
  vec<tree, va_heap, vl_embed> *saved_doacross_steps = doacross_steps;
  gfc_expr_list *oacc_tile
    = do_clauses ? do_clauses->tile_list : clauses->tile_list;
  gfc_expr_list *sizes
    = do_clauses ? do_clauses->sizes_list : clauses->sizes_list;
  gfc_code *orig_code = code;

  /* Both collapsed and tiled loops are lowered the same way.  In
     OpenACC, those clauses are not compatible, so prioritize the tile
     clause, if present.  */
  if (oacc_tile)
    collapse = gfc_expr_list_len (oacc_tile);
  else if (sizes)
    collapse = gfc_expr_list_len (sizes);

  doacross_steps = NULL;
  if (clauses->orderedc)
    collapse = clauses->orderedc;
  if (collapse <= 0)
    collapse = 1;

  code = code->block->next;

  init = make_tree_vec (collapse);
  cond = make_tree_vec (collapse);
  incr = make_tree_vec (collapse);
  orig_decls = clauses->ordered ? make_tree_vec (collapse) : NULL_TREE;

  if (pblock == NULL)
    {
      gfc_start_block (&block);
      pblock = &block;
    }

  /* simd schedule modifier is only useful for composite do simd and other
     constructs including that, where gfc_trans_omp_do is only called
     on the simd construct and DO's clauses are translated elsewhere.  */
  do_clauses->sched_simd = false;

  omp_clauses = gfc_trans_omp_clauses (pblock, do_clauses, code->loc);

  for (i = 0; i < collapse; i++)
    {
      int simple = 0;
      int dovar_found = 0;
      tree dovar_decl;

      if (code->op == EXEC_OMP_TILE || code->op == EXEC_OMP_UNROLL)
	{
	  TREE_VEC_ELT (init, i) = NULL_TREE;
	  TREE_VEC_ELT (cond, i) = NULL_TREE;
	  TREE_VEC_ELT (incr, i) = NULL_TREE;
	  TREE_VEC_ELT (incr, i) = NULL_TREE;
	  if (orig_decls)
	    TREE_VEC_ELT (orig_decls, i) = NULL_TREE;
	  continue;
	}
      gcc_assert (code->op == EXEC_DO);
      if (clauses)
	{
	  gfc_omp_namelist *n = NULL;
	  if (op == EXEC_OMP_SIMD && collapse == 1)
	    for (n = clauses->lists[OMP_LIST_LINEAR];
		 n != NULL; n = n->next)
	      if (code->ext.iterator->var->symtree->n.sym == n->sym)
		{
		  dovar_found = 3;
		  break;
		}
	  if (n == NULL && op != EXEC_OMP_DISTRIBUTE)
	    for (n = clauses->lists[OMP_LIST_LASTPRIVATE];
		 n != NULL; n = n->next)
	      if (code->ext.iterator->var->symtree->n.sym == n->sym)
		{
		  dovar_found = 2;
		  break;
		}
	  if (n == NULL)
	    for (n = clauses->lists[OMP_LIST_PRIVATE]; n != NULL; n = n->next)
	      if (code->ext.iterator->var->symtree->n.sym == n->sym)
		{
		  dovar_found = 1;
		  break;
		}
	}

      /* Evaluate all the expressions in the iterator.  */
      gfc_init_se (&se, NULL);
      gfc_conv_expr_lhs (&se, code->ext.iterator->var);
      gfc_add_block_to_block (pblock, &se.pre);
      local_dovar = dovar_decl = dovar = se.expr;
      type = TREE_TYPE (dovar);
      gcc_assert (TREE_CODE (type) == INTEGER_TYPE);

      gfc_init_se (&se, NULL);
      gfc_conv_expr_val (&se, code->ext.iterator->step);
      gfc_add_block_to_block (pblock, &se.pre);
      step = gfc_evaluate_now (se.expr, pblock);

      if (TREE_CODE (step) == INTEGER_CST)
	simple = tree_int_cst_sgn (step);

      gfc_init_se (&se, NULL);
      if (!clauses->non_rectangular
	  || !gfc_nonrect_loop_expr (pblock, &se, i, orig_code->block->next,
				     code->ext.iterator->start, &inits, simple,
				     code->ext.iterator->var))
	{
	  gfc_conv_expr_val (&se, code->ext.iterator->start);
	  gfc_add_block_to_block (pblock, &se.pre);
	  if (!DECL_P (se.expr))
	    se.expr = gfc_evaluate_now (se.expr, pblock);
	}
      from = se.expr;

      gfc_init_se (&se, NULL);
      if (!clauses->non_rectangular
	  || !gfc_nonrect_loop_expr (pblock, &se, i, orig_code->block->next,
				     code->ext.iterator->end, &inits, simple,
				     code->ext.iterator->var))
	{
	  gfc_conv_expr_val (&se, code->ext.iterator->end);
	  gfc_add_block_to_block (pblock, &se.pre);
	  if (!DECL_P (se.expr))
	    se.expr = gfc_evaluate_now (se.expr, pblock);
	}
      to = se.expr;

      /* Count the iterations if an index-name could overflow.  */
      tree count_type = type;
      bool counted = false;
      if (code->ext.iterator->index_name)
	if (tree t = gfc_index_counter_type (from, to, step))
	  {
	    count_type = t;
	    counted = true;
	    simple = 0;
	  }

      if (!DECL_P (dovar))
	dovar_decl
	  = gfc_trans_omp_variable (code->ext.iterator->var->symtree->n.sym,
				    false);
      if (simple && !DECL_P (dovar))
	{
	  const char *name = code->ext.iterator->var->symtree->n.sym->name;
	  local_dovar = gfc_create_var (type, name);
	  dovar_init e = {code->ext.iterator->var->symtree->n.sym,
			  dovar, local_dovar, false};
	  inits.safe_push (e);
	}
      /* Loop body.  */
      if (simple)
	{
	  TREE_VEC_ELT (init, i) = build2_v (MODIFY_EXPR, local_dovar, from);
	  /* The condition should not be folded.  */
	  TREE_VEC_ELT (cond, i) = build2_loc (input_location, simple > 0
					       ? LE_EXPR : GE_EXPR,
					       logical_type_node, local_dovar,
					       to);
	  TREE_VEC_ELT (incr, i) = fold_build2_loc (input_location, PLUS_EXPR,
						    type, local_dovar, step);
	  TREE_VEC_ELT (incr, i) = fold_build2_loc (input_location,
						    MODIFY_EXPR,
						    type, local_dovar,
						    TREE_VEC_ELT (incr, i));
	  if (orig_decls && !clauses->orderedc)
	    orig_decls = NULL;
	  else if (orig_decls)
	    TREE_VEC_ELT (orig_decls, i) = dovar_decl;
	}
      else
	{
	  /* STEP is not 1 or -1, or COUNTED.  Use:
	     for (count = 0; count < (to + step - from) / step; count++)
	       {
		 dovar = from + count * step;
		 body;
	       cycle_label:;
	       }  */
	  if (counted)
	    tmp = gfc_loop_count_expr (from, to, step, count_type,
				       input_location);
	  else
	    {
	      tmp = fold_build2_loc (input_location, MINUS_EXPR, type, step,
				     from);
	      tmp = fold_build2_loc (input_location, PLUS_EXPR, type, to, tmp);
	      tmp = fold_build2_loc (input_location, TRUNC_DIV_EXPR, type, tmp,
				     step);
	    }
	  tmp = gfc_evaluate_now (tmp, pblock);
	  local_dovar = gfc_create_var (count_type, "count");
	  TREE_VEC_ELT (init, i) = build2_v (MODIFY_EXPR, local_dovar,
					     build_int_cst (count_type, 0));
	  /* The condition should not be folded.  */
	  TREE_VEC_ELT (cond, i) = build2_loc (input_location, LT_EXPR,
					       logical_type_node,
					       local_dovar, tmp);
	  TREE_VEC_ELT (incr, i) = fold_build2_loc (input_location, PLUS_EXPR,
						    count_type, local_dovar,
						    build_int_cst (count_type,
								   1));
	  TREE_VEC_ELT (incr, i) = fold_build2_loc (input_location,
						    MODIFY_EXPR, count_type,
						    local_dovar,
						    TREE_VEC_ELT (incr, i));

	  /* Initialize DOVAR.  COUNT * STEP may overflow if COUNTED.  */
	  tree itype = counted ? unsigned_type_for (type) : type;
	  tmp = fold_build2_loc (input_location, MULT_EXPR, itype,
				 fold_convert (itype, local_dovar),
				 fold_convert (itype, step));
	  tmp = fold_build2_loc (input_location, PLUS_EXPR, itype,
				 fold_convert (itype, from), tmp);
	  tmp = fold_convert (type, tmp);
	  dovar_init e = {code->ext.iterator->var->symtree->n.sym,
			  dovar, tmp, true};
	  inits.safe_push (e);
	  if (clauses->orderedc)
	    {
	      if (doacross_steps == NULL)
		vec_safe_grow_cleared (doacross_steps, clauses->orderedc, true);
	      (*doacross_steps)[i] = step;
	    }
	  if (orig_decls)
	    TREE_VEC_ELT (orig_decls, i) = dovar_decl;
	}

      if (dovar_found == 3
	  && op == EXEC_OMP_SIMD
	  && collapse == 1
	  && local_dovar != dovar)
	{
	  for (tmp = omp_clauses; tmp; tmp = OMP_CLAUSE_CHAIN (tmp))
	    if (OMP_CLAUSE_CODE (tmp) == OMP_CLAUSE_LINEAR
		&& OMP_CLAUSE_DECL (tmp) == dovar)
	      {
		OMP_CLAUSE_LINEAR_NO_COPYIN (tmp) = 1;
		break;
	      }
	}
      if (!dovar_found && op == EXEC_OMP_SIMD && !counted)
	{
	  if (collapse == 1)
	    {
	      tmp = build_omp_clause (input_location, OMP_CLAUSE_LINEAR);
	      OMP_CLAUSE_LINEAR_STEP (tmp) = step;
	      OMP_CLAUSE_LINEAR_NO_COPYIN (tmp) = 1;
	      OMP_CLAUSE_DECL (tmp) = dovar_decl;
	      omp_clauses = gfc_trans_add_clause (tmp, omp_clauses);
	      if (local_dovar != dovar)
		dovar_found = 3;
	    }
	  else if (local_dovar != dovar
		   && !code->ext.iterator->var->symtree->n.sym->attr.pointer)
	    {
	      /* The body sets DOVAR from the counter, so it is no longer the
		 predetermined lastprivate iteration variable.  */
	      tmp = build_omp_clause (input_location, OMP_CLAUSE_LASTPRIVATE);
	      OMP_CLAUSE_DECL (tmp) = dovar_decl;
	      omp_clauses = gfc_trans_add_clause (tmp, omp_clauses);
	      dovar_found = 2;
	    }
	}
      else if (!dovar_found && local_dovar != dovar)
	{
	  tmp = build_omp_clause (input_location, OMP_CLAUSE_PRIVATE);
	  OMP_CLAUSE_DECL (tmp) = dovar_decl;
	  omp_clauses = gfc_trans_add_clause (tmp, omp_clauses);
	}
      if (dovar_found > 1)
	{
	  tree c = NULL;

	  tmp = NULL;
	  if (local_dovar != dovar)
	    {
	      /* If dovar is lastprivate, but different counter is used,
		 dovar += step needs to be added to
		 OMP_CLAUSE_LASTPRIVATE_STMT, otherwise the copied dovar
		 will have the value on entry of the last loop, rather
		 than value after iterator increment.  */
	      if (clauses->orderedc)
		{
		  if (clauses->collapse <= 1 || i >= clauses->collapse)
		    tmp = local_dovar;
		  else
		    tmp = fold_build2_loc (input_location, PLUS_EXPR,
					   type, local_dovar,
					   build_one_cst (type));
		  tmp = fold_build2_loc (input_location, MULT_EXPR, type,
					 tmp, step);
		  tmp = fold_build2_loc (input_location, PLUS_EXPR, type,
					 from, tmp);
		}
	      else
		tmp = fold_build2_loc (input_location, PLUS_EXPR, type,
				       dovar, step);
	      tmp = fold_build2_loc (input_location, MODIFY_EXPR, type,
				     dovar, tmp);
	      for (c = omp_clauses; c ; c = OMP_CLAUSE_CHAIN (c))
		if (OMP_CLAUSE_CODE (c) == OMP_CLAUSE_LASTPRIVATE
		    && OMP_CLAUSE_DECL (c) == dovar_decl)
		  {
		    OMP_CLAUSE_LASTPRIVATE_STMT (c) = tmp;
		    break;
		  }
		else if (OMP_CLAUSE_CODE (c) == OMP_CLAUSE_LINEAR
			 && OMP_CLAUSE_DECL (c) == dovar_decl)
		  {
		    OMP_CLAUSE_LINEAR_STMT (c) = tmp;
		    break;
		  }
	    }
	  if (c == NULL && op == EXEC_OMP_DO && par_clauses != NULL)
	    {
	      for (c = par_clauses; c ; c = OMP_CLAUSE_CHAIN (c))
		if (OMP_CLAUSE_CODE (c) == OMP_CLAUSE_LASTPRIVATE
		    && OMP_CLAUSE_DECL (c) == dovar_decl)
		  {
		    tree l = build_omp_clause (input_location,
					       OMP_CLAUSE_LASTPRIVATE);
		    if (OMP_CLAUSE_LASTPRIVATE_CONDITIONAL (c))
		      OMP_CLAUSE_LASTPRIVATE_CONDITIONAL (l) = 1;
		    OMP_CLAUSE_DECL (l) = dovar_decl;
		    OMP_CLAUSE_CHAIN (l) = omp_clauses;
		    OMP_CLAUSE_LASTPRIVATE_STMT (l) = tmp;
		    omp_clauses = l;
		    OMP_CLAUSE_SET_CODE (c, OMP_CLAUSE_SHARED);
		    break;
		  }
	    }
	  gcc_assert (local_dovar == dovar || c != NULL);
	}
      if (local_dovar != dovar)
	{
	  if (op != EXEC_OMP_SIMD || dovar_found == 1)
	    tmp = build_omp_clause (input_location, OMP_CLAUSE_PRIVATE);
	  else if (collapse == 1)
	    {
	      tmp = build_omp_clause (input_location, OMP_CLAUSE_LINEAR);
	      OMP_CLAUSE_LINEAR_STEP (tmp) = build_int_cst (count_type, 1);
	      OMP_CLAUSE_LINEAR_NO_COPYIN (tmp) = 1;
	      OMP_CLAUSE_LINEAR_NO_COPYOUT (tmp) = 1;
	    }
	  else
	    tmp = build_omp_clause (input_location, OMP_CLAUSE_LASTPRIVATE);
	  OMP_CLAUSE_DECL (tmp) = local_dovar;
	  omp_clauses = gfc_trans_add_clause (tmp, omp_clauses);
	}

      if (i + 1 < collapse)
	code = code->block->next;
    }

  if (pblock != &block)
    {
      pushlevel ();
      gfc_start_block (&block);
    }

  gfc_start_block (&body);

  FOR_EACH_VEC_ELT (inits, ix, di)
    gfc_add_modify (&body, di->var, di->init);
  inits.release ();

  /* Cycle statement is implemented with a goto.  Exit statement must not be
     present for this loop.  */
  cycle_label = gfc_build_label_decl (NULL_TREE);

  /* Put these labels where they can be found later.  */

  code->cycle_label = cycle_label;
  code->exit_label = NULL_TREE;

  /* Main loop body.  */
  if (clauses->lists[OMP_LIST_REDUCTION_INSCAN])
    {
      gfc_code *code1, *scan, *code2, *tmpcode;
      code1 = tmpcode = code->block->next;
      if (tmpcode && tmpcode->op != EXEC_OMP_SCAN)
	while (tmpcode && tmpcode->next && tmpcode->next->op != EXEC_OMP_SCAN)
	  tmpcode = tmpcode->next;
      scan = tmpcode->op == EXEC_OMP_SCAN ? tmpcode : tmpcode->next;
      if (code1 != scan)
	tmpcode->next = NULL;
      code2 = scan->next;
      gcc_assert (scan->op == EXEC_OMP_SCAN);
      location_t loc = gfc_get_location (&scan->loc);

      tmp = code1 != scan ? gfc_trans_code (code1) : build_empty_stmt (loc);
      tmp = build2 (OMP_SCAN, void_type_node, tmp, NULL_TREE);
      SET_EXPR_LOCATION (tmp, loc);
      gfc_add_expr_to_block (&body, tmp);
      input_location = loc;
      tree c = gfc_trans_omp_clauses (&body, scan->ext.omp_clauses, scan->loc);
      tmp = code2 ? gfc_trans_code (code2) : build_empty_stmt (loc);
      tmp = build2 (OMP_SCAN, void_type_node, tmp, c);
      SET_EXPR_LOCATION (tmp, loc);
      if (code1 != scan)
	tmpcode->next = scan;
    }
  else if (code->op == EXEC_OMP_TILE || code->op == EXEC_OMP_UNROLL)
    tmp = gfc_trans_omp_code (code, true);
  else
    tmp = gfc_trans_omp_code (code->block->next, true);
  gfc_add_expr_to_block (&body, tmp);

  /* Label for cycle statements (if needed).  */
  if (TREE_USED (cycle_label))
    {
      tmp = build1_v (LABEL_EXPR, cycle_label);
      gfc_add_expr_to_block (&body, tmp);
    }

  /* End of loop body.  */
  switch (op)
    {
    case EXEC_OMP_SIMD: stmt = make_node (OMP_SIMD); break;
    case EXEC_OMP_DO: stmt = make_node (OMP_FOR); break;
    case EXEC_OMP_DISTRIBUTE: stmt = make_node (OMP_DISTRIBUTE); break;
    case EXEC_OMP_LOOP: stmt = make_node (OMP_LOOP); break;
    case EXEC_OMP_TASKLOOP: stmt = make_node (OMP_TASKLOOP); break;
    case EXEC_OACC_LOOP: stmt = make_node (OACC_LOOP); break;
    case EXEC_OMP_TILE: stmt = make_node (OMP_TILE); break;
    case EXEC_OMP_UNROLL: stmt = make_node (OMP_UNROLL); break;
    default: gcc_unreachable ();
    }

  SET_EXPR_LOCATION (stmt, gfc_get_location (&orig_code->loc));
  TREE_TYPE (stmt) = void_type_node;
  OMP_FOR_BODY (stmt) = gfc_finish_block (&body);
  OMP_FOR_CLAUSES (stmt) = omp_clauses;
  OMP_FOR_INIT (stmt) = init;
  OMP_FOR_COND (stmt) = cond;
  OMP_FOR_INCR (stmt) = incr;
  if (orig_decls)
    OMP_FOR_ORIG_DECLS (stmt) = orig_decls;
  OMP_FOR_NON_RECTANGULAR (stmt) = clauses->non_rectangular;
  gfc_add_expr_to_block (&block, stmt);

  vec_free (doacross_steps);
  doacross_steps = saved_doacross_steps;

  return gfc_finish_block (&block);
}

/* Translate combined OpenACC 'parallel loop', 'kernels loop', 'serial loop'
   construct. */

static tree
gfc_trans_oacc_combined_directive (gfc_code *code)
{
  stmtblock_t block, *pblock = NULL;
  gfc_omp_clauses construct_clauses, loop_clauses;
  tree stmt, oacc_clauses = NULL_TREE;
  enum tree_code construct_code;
  location_t loc = input_location;

  switch (code->op)
    {
      case EXEC_OACC_PARALLEL_LOOP:
	construct_code = OACC_PARALLEL;
	break;
      case EXEC_OACC_KERNELS_LOOP:
	construct_code = OACC_KERNELS;
	break;
      case EXEC_OACC_SERIAL_LOOP:
	construct_code = OACC_SERIAL;
	break;
      default:
	gcc_unreachable ();
    }

  gfc_start_block (&block);

  memset (&loop_clauses, 0, sizeof (loop_clauses));
  if (code->ext.omp_clauses != NULL)
    {
      memcpy (&construct_clauses, code->ext.omp_clauses,
	      sizeof (construct_clauses));
      loop_clauses.collapse = construct_clauses.collapse;
      loop_clauses.gang = construct_clauses.gang;
      loop_clauses.gang_static = construct_clauses.gang_static;
      loop_clauses.gang_num_expr = construct_clauses.gang_num_expr;
      loop_clauses.gang_static_expr = construct_clauses.gang_static_expr;
      loop_clauses.vector = construct_clauses.vector;
      loop_clauses.vector_expr = construct_clauses.vector_expr;
      loop_clauses.worker = construct_clauses.worker;
      loop_clauses.worker_expr = construct_clauses.worker_expr;
      loop_clauses.seq = construct_clauses.seq;
      loop_clauses.par_auto = construct_clauses.par_auto;
      loop_clauses.independent = construct_clauses.independent;
      loop_clauses.tile_list = construct_clauses.tile_list;
      loop_clauses.lists[OMP_LIST_PRIVATE]
	= construct_clauses.lists[OMP_LIST_PRIVATE];
      loop_clauses.lists[OMP_LIST_REDUCTION]
	= construct_clauses.lists[OMP_LIST_REDUCTION];
      construct_clauses.gang = false;
      construct_clauses.gang_static = false;
      construct_clauses.gang_num_expr = NULL;
      construct_clauses.gang_static_expr = NULL;
      construct_clauses.vector = false;
      construct_clauses.vector_expr = NULL;
      construct_clauses.worker = false;
      construct_clauses.worker_expr = NULL;
      construct_clauses.seq = false;
      construct_clauses.par_auto = false;
      construct_clauses.independent = false;
      construct_clauses.independent = false;
      construct_clauses.tile_list = NULL;
      construct_clauses.lists[OMP_LIST_PRIVATE] = NULL;
      if (construct_code == OACC_KERNELS)
	construct_clauses.lists[OMP_LIST_REDUCTION] = NULL;
      oacc_clauses = gfc_trans_omp_clauses (&block, &construct_clauses,
					    code->loc, GFC_ORT_ACC);
    }
  if (!loop_clauses.seq)
    pblock = &block;
  else
    pushlevel ();
  stmt = gfc_trans_omp_do (code, EXEC_OACC_LOOP, pblock, &loop_clauses, NULL);
  protected_set_expr_location (stmt, loc);
  if (TREE_CODE (stmt) != BIND_EXPR)
    stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  else
    poplevel (0, 0);
  stmt = build2_loc (loc, construct_code, void_type_node, stmt, oacc_clauses);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_depobj (gfc_code *code)
{
  stmtblock_t block;
  gfc_se se;
  gfc_init_se (&se, NULL);
  gfc_init_block (&block);
  gfc_conv_expr (&se, code->ext.omp_clauses->depobj);
  gcc_assert (se.pre.head == NULL && se.post.head == NULL);
  tree depobj = se.expr;
  location_t loc = EXPR_LOCATION (depobj);
  if (!POINTER_TYPE_P (TREE_TYPE (depobj)))
    depobj = gfc_build_addr_expr (NULL, depobj);
  depobj = fold_convert (build_pointer_type_for_mode (ptr_type_node,
						      TYPE_MODE (ptr_type_node),
						      true), depobj);
  gfc_omp_namelist *n = code->ext.omp_clauses->lists[OMP_LIST_DEPEND];
  if (n)
    {
      tree var;
      if (!n->sym)  /* omp_all_memory.  */
	var = null_pointer_node;
      else if (n->expr && n->expr->ref->u.ar.type != AR_FULL)
	{
	  gfc_init_se (&se, NULL);
	  if (n->expr->rank == 0)
	    {
	      gfc_conv_expr_reference (&se, n->expr);
	      var = se.expr;
	    }
	  else
	    {
	      gfc_conv_expr_descriptor (&se, n->expr);
	      var = gfc_conv_array_data (se.expr);
	    }
	  gfc_add_block_to_block (&block, &se.pre);
	  gfc_add_block_to_block (&block, &se.post);
	  gcc_assert (POINTER_TYPE_P (TREE_TYPE (var)));
	}
      else
	{
	  var = gfc_get_symbol_decl (n->sym);
	  if (POINTER_TYPE_P (TREE_TYPE (var))
	      && GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (TREE_TYPE (var))))
	    var = build_fold_indirect_ref (var);
	  if (GFC_DESCRIPTOR_TYPE_P (TREE_TYPE (var)))
	    {
	      var = gfc_conv_descriptor_data_get (var);
	      gcc_assert (POINTER_TYPE_P (TREE_TYPE (var)));
	    }
	  else if ((n->sym->attr.allocatable || n->sym->attr.pointer)
		   && n->sym->attr.dummy)
	    var = build_fold_indirect_ref (var);
	  else if (!POINTER_TYPE_P (TREE_TYPE (var))
		   || (n->sym->ts.f90_type == BT_VOID
		       && !POINTER_TYPE_P (TREE_TYPE (TREE_TYPE (var)))
		       && !GFC_ARRAY_TYPE_P (TREE_TYPE (TREE_TYPE (var)))))
	    {
	      TREE_ADDRESSABLE (var) = 1;
	      var = gfc_build_addr_expr (NULL, var);
	    }
	}
      depobj = save_expr (depobj);
      tree r = build_fold_indirect_ref_loc (loc, depobj);
      gfc_add_expr_to_block (&block,
			     build2 (MODIFY_EXPR, void_type_node, r, var));
    }

  /* Only one may be set. */
  gcc_assert (((int)(n != NULL) + (int)(code->ext.omp_clauses->destroy)
	      + (int)(code->ext.omp_clauses->depobj_update != OMP_DEPEND_UNSET))
	      == 1);
  int k = -1; /* omp_clauses->destroy */
  if (!code->ext.omp_clauses->destroy)
    switch (code->ext.omp_clauses->depobj_update != OMP_DEPEND_UNSET
	    ? code->ext.omp_clauses->depobj_update : n->u.depend_doacross_op)
      {
      case OMP_DEPEND_IN: k = GOMP_DEPEND_IN; break;
      case OMP_DEPEND_OUT: k = GOMP_DEPEND_OUT; break;
      case OMP_DEPEND_INOUT: k = GOMP_DEPEND_INOUT; break;
      case OMP_DEPEND_INOUTSET: k = GOMP_DEPEND_INOUTSET; break;
      case OMP_DEPEND_MUTEXINOUTSET: k = GOMP_DEPEND_MUTEXINOUTSET; break;
      default: gcc_unreachable ();
      }
  tree t = build_int_cst (ptr_type_node, k);
  depobj = build2_loc (loc, POINTER_PLUS_EXPR, TREE_TYPE (depobj), depobj,
                       TYPE_SIZE_UNIT (ptr_type_node));
  depobj = build_fold_indirect_ref_loc (loc, depobj);
  gfc_add_expr_to_block (&block, build2 (MODIFY_EXPR, void_type_node, depobj, t));

  return gfc_finish_block (&block);
}

/* Callback for walk_tree to find an OMP dispatch call and wrap it into an
 * IFN_GOMP_DISPATCH.  */

static tree
replace_omp_dispatch_call (tree *tp, int *, void *decls_p)
{
  tree t = *tp;
  tree decls = (tree) decls_p;
  tree orig_fn_decl = TREE_PURPOSE (decls);
  tree dup_fn_decl = TREE_VALUE (decls);
  if (TREE_CODE (t) == CALL_EXPR)
    {
      if (CALL_EXPR_FN (t) == dup_fn_decl)
	CALL_EXPR_FN (t) = orig_fn_decl;
      else if (TREE_CODE (CALL_EXPR_FN (t)) == ADDR_EXPR
	       && TREE_OPERAND (CALL_EXPR_FN (t), 0) == dup_fn_decl)
	TREE_OPERAND (CALL_EXPR_FN (t), 0) = dup_fn_decl;
      else
	return NULL_TREE;
      *tp = build_call_expr_internal_loc (input_location, IFN_GOMP_DISPATCH,
					  TREE_TYPE (t), 1, t);
      return *tp;
    }

  return NULL_TREE;
}

static tree
gfc_trans_omp_dispatch (gfc_code *code)
{
  stmtblock_t block;
  gfc_code *next = code->block->next;
  // assume ill-formed "function dispatch structured
  // block" have already been rejected by resolve_omp_dispatch
  gcc_assert (next->op == EXEC_CALL || next->op == EXEC_ASSIGN);

  // Make duplicate decl for dispatch function call to make it easy to spot
  // after translation
  gfc_symbol *orig_fn_sym;
  gfc_expr *call_expr = next->op == EXEC_CALL ? next->expr1 : next->expr2;
  if (call_expr != NULL) // function
    {
      if (call_expr->value.function.isym != NULL) // dig into convert intrinsics
	call_expr = call_expr->value.function.actual->expr;
      gcc_assert (call_expr->expr_type == EXPR_FUNCTION);
      orig_fn_sym = call_expr->value.function.esym
		      ? call_expr->value.function.esym
		      : call_expr->symtree->n.sym;
    }
  else // subroutine
    {
      orig_fn_sym = next->resolved_sym;
    }
  if (!orig_fn_sym->backend_decl)
    gfc_get_symbol_decl (orig_fn_sym);
  gfc_symbol dup_fn_sym = *orig_fn_sym;
  dup_fn_sym.backend_decl = copy_node (orig_fn_sym->backend_decl);
  if (call_expr != NULL)
    call_expr->value.function.esym = &dup_fn_sym;
  else
    next->resolved_sym = &dup_fn_sym;

  tree body = gfc_trans_code (next);

  // Walk the tree to find the duplicate decl, wrap IFN call and replace
  // dup decl with original
  tree fn_decls
    = build_tree_list (orig_fn_sym->backend_decl, dup_fn_sym.backend_decl);
  tree dispatch_call
    = walk_tree (&body, replace_omp_dispatch_call, fn_decls, NULL);
  gcc_assert (dispatch_call != NULL_TREE);

  gfc_start_block (&block);
  tree omp_clauses
    = gfc_trans_omp_clauses (&block, code->ext.omp_clauses, code->loc);

  // Extract depend clauses and create taskwait
  tree depend_clauses = NULL_TREE;
  tree *depend_clauses_ptr = &depend_clauses;
  for (tree c = omp_clauses; c; c = OMP_CLAUSE_CHAIN (c))
    {
      if (OMP_CLAUSE_CODE (c) == OMP_CLAUSE_DEPEND)
	{
	  *depend_clauses_ptr = c;
	  depend_clauses_ptr = &OMP_CLAUSE_CHAIN (c);
	}
    }
  if (depend_clauses != NULL_TREE)
    {
      tree stmt = make_node (OMP_TASK);
      TREE_TYPE (stmt) = void_node;
      OMP_TASK_CLAUSES (stmt) = depend_clauses;
      OMP_TASK_BODY (stmt) = NULL_TREE;
      SET_EXPR_LOCATION (stmt, gfc_get_location (&code->loc));
      gfc_add_expr_to_block (&block, stmt);
    }

  tree stmt = make_node (OMP_DISPATCH);
  SET_EXPR_LOCATION (stmt, gfc_get_location (&code->loc));
  TREE_TYPE (stmt) = void_type_node;
  OMP_DISPATCH_BODY (stmt) = body;
  OMP_DISPATCH_CLAUSES (stmt) = omp_clauses;

  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_error (gfc_code *code)
{
  stmtblock_t block;
  gfc_se se;
  tree len, message;
  bool fatal = code->ext.omp_clauses->severity == OMP_SEVERITY_FATAL;
  tree fndecl = builtin_decl_explicit (fatal ? BUILT_IN_GOMP_ERROR
					     : BUILT_IN_GOMP_WARNING);
  gfc_start_block (&block);
  gfc_init_se (&se, NULL );
  if (!code->ext.omp_clauses->message)
    {
      message = null_pointer_node;
      len = build_int_cst (size_type_node, 0);
    }
  else
    {
      gfc_conv_expr (&se, code->ext.omp_clauses->message);
      message = se.expr;
      if (!POINTER_TYPE_P (TREE_TYPE (message)))
	/* To ensure an ARRAY_TYPE is not passed as such.  */
	message = gfc_build_addr_expr (NULL, message);
      len = se.string_length;
    }
  gfc_add_block_to_block (&block, &se.pre);
  gfc_add_expr_to_block (&block, build_call_expr_loc (input_location, fndecl,
						      2, message, len));
  gfc_add_block_to_block (&block, &se.post);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_flush (gfc_code *code)
{
  tree call;
  if (!code->ext.omp_clauses
      || code->ext.omp_clauses->memorder == OMP_MEMORDER_UNSET
      || code->ext.omp_clauses->memorder == OMP_MEMORDER_SEQ_CST)
    {
      call = builtin_decl_explicit (BUILT_IN_SYNC_SYNCHRONIZE);
      call = build_call_expr_loc (input_location, call, 0);
    }
  else
    {
      enum memmodel mo = MEMMODEL_LAST;
      switch (code->ext.omp_clauses->memorder)
	{
	case OMP_MEMORDER_ACQ_REL: mo = MEMMODEL_ACQ_REL; break;
	case OMP_MEMORDER_RELEASE: mo = MEMMODEL_RELEASE; break;
	case OMP_MEMORDER_ACQUIRE: mo = MEMMODEL_ACQUIRE; break;
	default: gcc_unreachable (); break;
	}
      call = builtin_decl_explicit (BUILT_IN_ATOMIC_THREAD_FENCE);
      call = build_call_expr_loc (input_location, call, 1,
				  build_int_cst (integer_type_node, mo));
    }
  return call;
}

static tree
gfc_trans_omp_master (gfc_code *code)
{
  tree stmt = gfc_trans_code (code->block->next);
  if (IS_EMPTY_STMT (stmt))
    return stmt;
  return build1_v (OMP_MASTER, stmt);
}

static tree
gfc_trans_omp_masked (gfc_code *code, gfc_omp_clauses *clauses)
{
  stmtblock_t block;
  tree body = gfc_trans_code (code->block->next);
  if (IS_EMPTY_STMT (body))
    return body;
  if (!clauses)
    clauses = code->ext.omp_clauses;
  gfc_start_block (&block);
  tree omp_clauses = gfc_trans_omp_clauses (&block, clauses, code->loc);
  tree stmt = make_node (OMP_MASKED);
  SET_EXPR_LOCATION (stmt, gfc_get_location (&code->loc));
  TREE_TYPE (stmt) = void_type_node;
  OMP_MASKED_BODY (stmt) = body;
  OMP_MASKED_CLAUSES (stmt) = omp_clauses;
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}


static tree
gfc_trans_omp_ordered (gfc_code *code)
{
  if (!flag_openmp)
    {
      if (!code->ext.omp_clauses->simd)
	return gfc_trans_code (code->block ? code->block->next : NULL);
      code->ext.omp_clauses->threads = 0;
    }
  tree omp_clauses = gfc_trans_omp_clauses (NULL, code->ext.omp_clauses,
					    code->loc);
  return build2_loc (input_location, OMP_ORDERED, void_type_node,
		     code->block ? gfc_trans_code (code->block->next)
		     : NULL_TREE, omp_clauses);
}

static tree
gfc_trans_omp_parallel (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, omp_clauses;

  gfc_start_block (&block);
  omp_clauses = gfc_trans_omp_clauses (&block, code->ext.omp_clauses,
				       code->loc);
  pushlevel ();
  stmt = gfc_trans_omp_code (code->block->next, true);
  stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  stmt = build2_loc (input_location, OMP_PARALLEL, void_type_node, stmt,
		     omp_clauses);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

enum
{
  GFC_OMP_SPLIT_SIMD,
  GFC_OMP_SPLIT_DO,
  GFC_OMP_SPLIT_PARALLEL,
  GFC_OMP_SPLIT_DISTRIBUTE,
  GFC_OMP_SPLIT_TEAMS,
  GFC_OMP_SPLIT_TARGET,
  GFC_OMP_SPLIT_TASKLOOP,
  GFC_OMP_SPLIT_MASKED,
  GFC_OMP_SPLIT_NUM
};

enum
{
  GFC_OMP_MASK_SIMD = (1 << GFC_OMP_SPLIT_SIMD),
  GFC_OMP_MASK_DO = (1 << GFC_OMP_SPLIT_DO),
  GFC_OMP_MASK_PARALLEL = (1 << GFC_OMP_SPLIT_PARALLEL),
  GFC_OMP_MASK_DISTRIBUTE = (1 << GFC_OMP_SPLIT_DISTRIBUTE),
  GFC_OMP_MASK_TEAMS = (1 << GFC_OMP_SPLIT_TEAMS),
  GFC_OMP_MASK_TARGET = (1 << GFC_OMP_SPLIT_TARGET),
  GFC_OMP_MASK_TASKLOOP = (1 << GFC_OMP_SPLIT_TASKLOOP),
  GFC_OMP_MASK_MASKED = (1 << GFC_OMP_SPLIT_MASKED)
};

/* If a var is in lastprivate/firstprivate/reduction but not in a
   data mapping/sharing clause, add it to 'map(tofrom:' if is_target
   and to 'shared' otherwise.  */
static void
gfc_add_clause_implicitly (gfc_omp_clauses *clauses_out,
			   gfc_omp_clauses *clauses_in,
			   bool is_target, bool is_parallel_do)
{
  int clauselist_to_add = is_target ? OMP_LIST_MAP : OMP_LIST_SHARED;
  gfc_omp_namelist *tail = NULL;
  for (int i = 0; i < 5; ++i)
    {
      gfc_omp_namelist *n;
      switch (i)
	{
	case 0: n = clauses_in->lists[OMP_LIST_FIRSTPRIVATE]; break;
	case 1: n = clauses_in->lists[OMP_LIST_LASTPRIVATE]; break;
	case 2: n = clauses_in->lists[OMP_LIST_REDUCTION]; break;
	case 3: n = clauses_in->lists[OMP_LIST_REDUCTION_INSCAN]; break;
	case 4: n = clauses_in->lists[OMP_LIST_REDUCTION_TASK]; break;
	default: gcc_unreachable ();
	}
      for (; n != NULL; n = n->next)
	{
	  gfc_omp_namelist *n2, **n_firstp = NULL, **n_lastp = NULL;
	  for (int j = 0; j < 6; ++j)
	    {
	      gfc_omp_namelist **n2ref = NULL, *prev2 = NULL;
	      switch (j)
		{
		case 0:
		  n2ref = &clauses_out->lists[clauselist_to_add];
		  break;
		case 1:
		  n2ref = &clauses_out->lists[OMP_LIST_FIRSTPRIVATE];
		  break;
		case 2:
		  if (is_target)
		    n2ref = &clauses_in->lists[OMP_LIST_LASTPRIVATE];
		  else
		    n2ref = &clauses_out->lists[OMP_LIST_LASTPRIVATE];
		  break;
		case 3: n2ref = &clauses_out->lists[OMP_LIST_REDUCTION]; break;
		case 4:
		  n2ref = &clauses_out->lists[OMP_LIST_REDUCTION_INSCAN];
		  break;
		case 5:
		  n2ref = &clauses_out->lists[OMP_LIST_REDUCTION_TASK];
		  break;
		default: gcc_unreachable ();
		}
	      for (n2 = *n2ref; n2 != NULL; prev2 = n2, n2 = n2->next)
		if (n2->sym == n->sym)
		  break;
	      if (n2)
		{
		  if (j == 0 /* clauselist_to_add */)
		    break;  /* Already present.  */
		  if (j == 1 /* OMP_LIST_FIRSTPRIVATE */)
		    {
		      n_firstp = prev2 ? &prev2->next : n2ref;
		      continue;
		    }
		  if (j == 2 /* OMP_LIST_LASTPRIVATE */)
		    {
		      n_lastp = prev2 ? &prev2->next : n2ref;
		      continue;
		    }
		  break;
		}
	    }
	  if (n_firstp && n_lastp)
	    {
	      /* For parallel do, GCC puts firstprivate/lastprivate
		 on the parallel.  */
	      if (is_parallel_do)
		continue;
	      *n_firstp = (*n_firstp)->next;
	      if (!is_target)
		*n_lastp = (*n_lastp)->next;
	    }
	  else if (is_target && n_lastp)
	    ;
	  else if (n2 || n_firstp || n_lastp)
	    continue;
	  if (clauses_out->lists[clauselist_to_add]
	      && (clauses_out->lists[clauselist_to_add]
		  == clauses_in->lists[clauselist_to_add]))
	    {
	      gfc_omp_namelist *p = NULL;
	      for (n2 = clauses_in->lists[clauselist_to_add]; n2; n2 = n2->next)
		{
		  if (p)
		    {
		      p->next = gfc_get_omp_namelist ();
		      p = p->next;
		    }
		  else
		    {
		      p = gfc_get_omp_namelist ();
		      clauses_out->lists[clauselist_to_add] = p;
		    }
		  *p = *n2;
		}
	    }
	  if (!tail)
	    {
	      tail = clauses_out->lists[clauselist_to_add];
	      for (; tail && tail->next; tail = tail->next)
		;
	    }
	  n2 = gfc_get_omp_namelist ();
	  n2->where = n->where;
	  n2->sym = n->sym;
	  if (is_target)
	    n2->u.map.op = OMP_MAP_TOFROM;
	  if (tail)
	    {
	      tail->next = n2;
	      tail = n2;
	    }
	  else
	    clauses_out->lists[clauselist_to_add] = n2;
	}
    }
}

/* Kind of opposite to above, add firstprivate to CLAUSES_OUT if it is mapped
   in CLAUSES_IN's FIRSTPRIVATE list but not its MAP list.  */

static void
gfc_add_firstprivate_if_unmapped (gfc_omp_clauses *clauses_out,
				  gfc_omp_clauses *clauses_in)
{
  gfc_omp_namelist *n = clauses_in->lists[OMP_LIST_FIRSTPRIVATE];
  gfc_omp_namelist **tail = NULL;

  for (; n != NULL; n = n->next)
    {
      gfc_omp_namelist *n2 = clauses_out->lists[OMP_LIST_MAP];
      for (; n2 != NULL; n2 = n2->next)
	if (n->sym == n2->sym)
	  break;
      if (n2 == NULL)
	{
	  gfc_omp_namelist *dup = gfc_get_omp_namelist ();
	  *dup = *n;
	  dup->next = NULL;
	  if (!tail)
	    {
	      tail = &clauses_out->lists[OMP_LIST_FIRSTPRIVATE];
	      while (*tail && (*tail)->next)
		tail = &(*tail)->next;
	    }
	  *tail = dup;
	  tail = &(*tail)->next;
	}
    }
}

static void
gfc_free_split_omp_clauses (gfc_code *code, gfc_omp_clauses *clausesa)
{
  for (int i = 0; i < GFC_OMP_SPLIT_NUM; ++i)
    for (int j = 0; j < OMP_LIST_NUM; ++j)
      if (clausesa[i].lists[j] && clausesa[i].lists[j] != code->ext.omp_clauses->lists[j])
	for (gfc_omp_namelist *n = clausesa[i].lists[j]; n;)
	  {
	    gfc_omp_namelist *p = n;
	    n = n->next;
	    free (p);
	  }
}

static void
gfc_split_omp_clauses (gfc_code *code,
		       gfc_omp_clauses clausesa[GFC_OMP_SPLIT_NUM])
{
  int mask = 0, innermost = 0;
  bool is_loop = false;
  memset (clausesa, 0, GFC_OMP_SPLIT_NUM * sizeof (gfc_omp_clauses));
  switch (code->op)
    {
    case EXEC_OMP_DISTRIBUTE:
      innermost = GFC_OMP_SPLIT_DISTRIBUTE;
      break;
    case EXEC_OMP_DISTRIBUTE_PARALLEL_DO:
      mask = GFC_OMP_MASK_DISTRIBUTE | GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO;
      innermost = GFC_OMP_SPLIT_DO;
      break;
    case EXEC_OMP_DISTRIBUTE_PARALLEL_DO_SIMD:
      mask = GFC_OMP_MASK_DISTRIBUTE | GFC_OMP_MASK_PARALLEL
	     | GFC_OMP_MASK_DO | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_DISTRIBUTE_SIMD:
      mask = GFC_OMP_MASK_DISTRIBUTE | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_DO:
    case EXEC_OMP_LOOP:
      innermost = GFC_OMP_SPLIT_DO;
      break;
    case EXEC_OMP_DO_SIMD:
      mask = GFC_OMP_MASK_DO | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_PARALLEL:
      innermost = GFC_OMP_SPLIT_PARALLEL;
      break;
    case EXEC_OMP_PARALLEL_DO:
    case EXEC_OMP_PARALLEL_LOOP:
      mask = GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO;
      innermost = GFC_OMP_SPLIT_DO;
      break;
    case EXEC_OMP_PARALLEL_DO_SIMD:
      mask = GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_PARALLEL_MASKED:
      mask = GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_MASKED;
      innermost = GFC_OMP_SPLIT_MASKED;
      break;
    case EXEC_OMP_PARALLEL_MASKED_TASKLOOP:
      mask = (GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_MASKED
	      | GFC_OMP_MASK_TASKLOOP | GFC_OMP_MASK_SIMD);
      innermost = GFC_OMP_SPLIT_TASKLOOP;
      break;
    case EXEC_OMP_PARALLEL_MASTER_TASKLOOP:
      mask = GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_TASKLOOP | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_TASKLOOP;
      break;
    case EXEC_OMP_PARALLEL_MASKED_TASKLOOP_SIMD:
      mask = (GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_MASKED
	      | GFC_OMP_MASK_TASKLOOP | GFC_OMP_MASK_SIMD);
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_PARALLEL_MASTER_TASKLOOP_SIMD:
      mask = GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_TASKLOOP | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_SIMD:
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_TARGET:
      innermost = GFC_OMP_SPLIT_TARGET;
      break;
    case EXEC_OMP_TARGET_PARALLEL:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_PARALLEL;
      innermost = GFC_OMP_SPLIT_PARALLEL;
      break;
    case EXEC_OMP_TARGET_PARALLEL_DO:
    case EXEC_OMP_TARGET_PARALLEL_LOOP:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO;
      innermost = GFC_OMP_SPLIT_DO;
      break;
    case EXEC_OMP_TARGET_PARALLEL_DO_SIMD:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO
	     | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_TARGET_SIMD:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_TARGET_TEAMS:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_TEAMS;
      innermost = GFC_OMP_SPLIT_TEAMS;
      break;
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_TEAMS
	     | GFC_OMP_MASK_DISTRIBUTE;
      innermost = GFC_OMP_SPLIT_DISTRIBUTE;
      break;
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_TEAMS | GFC_OMP_MASK_DISTRIBUTE
	     | GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO;
      innermost = GFC_OMP_SPLIT_DO;
      break;
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_TEAMS | GFC_OMP_MASK_DISTRIBUTE
	     | GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_SIMD:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_TEAMS
	     | GFC_OMP_MASK_DISTRIBUTE | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_TARGET_TEAMS_LOOP:
      mask = GFC_OMP_MASK_TARGET | GFC_OMP_MASK_TEAMS | GFC_OMP_MASK_DO;
      innermost = GFC_OMP_SPLIT_DO;
      break;
    case EXEC_OMP_MASKED_TASKLOOP:
      mask = GFC_OMP_MASK_MASKED | GFC_OMP_MASK_TASKLOOP;
      innermost = GFC_OMP_SPLIT_TASKLOOP;
      break;
    case EXEC_OMP_MASTER_TASKLOOP:
    case EXEC_OMP_TASKLOOP:
      innermost = GFC_OMP_SPLIT_TASKLOOP;
      break;
    case EXEC_OMP_MASKED_TASKLOOP_SIMD:
      mask = GFC_OMP_MASK_MASKED | GFC_OMP_MASK_TASKLOOP | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_MASTER_TASKLOOP_SIMD:
    case EXEC_OMP_TASKLOOP_SIMD:
      mask = GFC_OMP_MASK_TASKLOOP | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_TEAMS:
      innermost = GFC_OMP_SPLIT_TEAMS;
      break;
    case EXEC_OMP_TEAMS_DISTRIBUTE:
      mask = GFC_OMP_MASK_TEAMS | GFC_OMP_MASK_DISTRIBUTE;
      innermost = GFC_OMP_SPLIT_DISTRIBUTE;
      break;
    case EXEC_OMP_TEAMS_DISTRIBUTE_PARALLEL_DO:
      mask = GFC_OMP_MASK_TEAMS | GFC_OMP_MASK_DISTRIBUTE
	     | GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO;
      innermost = GFC_OMP_SPLIT_DO;
      break;
    case EXEC_OMP_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD:
      mask = GFC_OMP_MASK_TEAMS | GFC_OMP_MASK_DISTRIBUTE
	     | GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_TEAMS_DISTRIBUTE_SIMD:
      mask = GFC_OMP_MASK_TEAMS | GFC_OMP_MASK_DISTRIBUTE | GFC_OMP_MASK_SIMD;
      innermost = GFC_OMP_SPLIT_SIMD;
      break;
    case EXEC_OMP_TEAMS_LOOP:
      mask = GFC_OMP_MASK_TEAMS | GFC_OMP_MASK_DO;
      innermost = GFC_OMP_SPLIT_DO;
      break;
    default:
      gcc_unreachable ();
    }
  if (mask == 0)
    {
      clausesa[innermost] = *code->ext.omp_clauses;
      return;
    }
  /* Loops are similar to DO but still a bit different.  */
  switch (code->op)
    {
    case EXEC_OMP_LOOP:
    case EXEC_OMP_PARALLEL_LOOP:
    case EXEC_OMP_TEAMS_LOOP:
    case EXEC_OMP_TARGET_PARALLEL_LOOP:
    case EXEC_OMP_TARGET_TEAMS_LOOP:
      is_loop = true;
    default:
      break;
    }
  if (code->ext.omp_clauses != NULL)
    {
      if (mask & GFC_OMP_MASK_TARGET)
	{
	  /* First the clauses that are unique to some constructs.  */
	  clausesa[GFC_OMP_SPLIT_TARGET].lists[OMP_LIST_MAP]
	    = code->ext.omp_clauses->lists[OMP_LIST_MAP];
	  clausesa[GFC_OMP_SPLIT_TARGET].lists[OMP_LIST_IS_DEVICE_PTR]
	    = code->ext.omp_clauses->lists[OMP_LIST_IS_DEVICE_PTR];
	  clausesa[GFC_OMP_SPLIT_TARGET].lists[OMP_LIST_HAS_DEVICE_ADDR]
	    = code->ext.omp_clauses->lists[OMP_LIST_HAS_DEVICE_ADDR];
	  clausesa[GFC_OMP_SPLIT_TARGET].dyn_groupprivate
	    = code->ext.omp_clauses->dyn_groupprivate;
	  clausesa[GFC_OMP_SPLIT_TARGET].fallback
	    = code->ext.omp_clauses->fallback;
	  clausesa[GFC_OMP_SPLIT_TARGET].device
	    = code->ext.omp_clauses->device;
	  clausesa[GFC_OMP_SPLIT_TARGET].thread_limit_list
	    = code->ext.omp_clauses->thread_limit_list;
	  clausesa[GFC_OMP_SPLIT_TARGET].thread_limit_strict
	    = code->ext.omp_clauses->thread_limit_strict;
	  clausesa[GFC_OMP_SPLIT_TARGET].thread_limit_dims
	    = code->ext.omp_clauses->thread_limit_dims;
	  clausesa[GFC_OMP_SPLIT_TARGET].lists[OMP_LIST_USES_ALLOCATORS]
	    = code->ext.omp_clauses->lists[OMP_LIST_USES_ALLOCATORS];
	  for (int i = 0; i < OMP_DEFAULTMAP_CAT_NUM; i++)
	    clausesa[GFC_OMP_SPLIT_TARGET].defaultmap[i]
	      = code->ext.omp_clauses->defaultmap[i];
	  clausesa[GFC_OMP_SPLIT_TARGET].if_exprs[OMP_IF_TARGET]
	    = code->ext.omp_clauses->if_exprs[OMP_IF_TARGET];
	  /* And this is copied to all.  */
	  clausesa[GFC_OMP_SPLIT_TARGET].if_expr
	    = code->ext.omp_clauses->if_expr;
	  clausesa[GFC_OMP_SPLIT_TARGET].nowait
	    = code->ext.omp_clauses->nowait;
	  clausesa[GFC_OMP_SPLIT_TARGET].device_type
	    = code->ext.omp_clauses->device_type;
	  clausesa[GFC_OMP_SPLIT_TARGET].message
	    = code->ext.omp_clauses->message;
	}
      if (mask & GFC_OMP_MASK_TEAMS)
	{
	  /* First the clauses that are unique to some constructs.  */
	  clausesa[GFC_OMP_SPLIT_TEAMS].num_teams_list
	    = code->ext.omp_clauses->num_teams_list;
	  clausesa[GFC_OMP_SPLIT_TEAMS].num_teams_dims
	    = code->ext.omp_clauses->num_teams_dims;
	  clausesa[GFC_OMP_SPLIT_TEAMS].thread_limit_list
	    = code->ext.omp_clauses->thread_limit_list;
	  clausesa[GFC_OMP_SPLIT_TEAMS].thread_limit_strict
	    = code->ext.omp_clauses->thread_limit_strict;
	  clausesa[GFC_OMP_SPLIT_TEAMS].thread_limit_dims
	    = code->ext.omp_clauses->thread_limit_dims;
	  clausesa[GFC_OMP_SPLIT_TEAMS].dyn_groupprivate
	    = code->ext.omp_clauses->dyn_groupprivate;
	  clausesa[GFC_OMP_SPLIT_TEAMS].fallback
	    = code->ext.omp_clauses->fallback;
	  /* Shared and default clauses are allowed on parallel, teams
	     and taskloop.  */
	  clausesa[GFC_OMP_SPLIT_TEAMS].lists[OMP_LIST_SHARED]
	    = code->ext.omp_clauses->lists[OMP_LIST_SHARED];
	  clausesa[GFC_OMP_SPLIT_TEAMS].default_sharing
	    = code->ext.omp_clauses->default_sharing;
	  /* Message is used on target, teams, and parallel.  */
	  clausesa[GFC_OMP_SPLIT_TEAMS].message
	    = code->ext.omp_clauses->message;
	}
      if (mask & GFC_OMP_MASK_DISTRIBUTE)
	{
	  /* First the clauses that are unique to some constructs.  */
	  clausesa[GFC_OMP_SPLIT_DISTRIBUTE].dist_sched_kind
	    = code->ext.omp_clauses->dist_sched_kind;
	  clausesa[GFC_OMP_SPLIT_DISTRIBUTE].dist_chunk_size
	    = code->ext.omp_clauses->dist_chunk_size;
	  /* Duplicate collapse.  */
	  clausesa[GFC_OMP_SPLIT_DISTRIBUTE].collapse
	    = code->ext.omp_clauses->collapse;
	  clausesa[GFC_OMP_SPLIT_DISTRIBUTE].order_concurrent
	    = code->ext.omp_clauses->order_concurrent;
	  clausesa[GFC_OMP_SPLIT_DISTRIBUTE].order_unconstrained
	    = code->ext.omp_clauses->order_unconstrained;
	  clausesa[GFC_OMP_SPLIT_DISTRIBUTE].order_reproducible
	    = code->ext.omp_clauses->order_reproducible;
	}
      if (mask & GFC_OMP_MASK_PARALLEL)
	{
	  /* First the clauses that are unique to some constructs.  */
	  clausesa[GFC_OMP_SPLIT_PARALLEL].lists[OMP_LIST_COPYIN]
	    = code->ext.omp_clauses->lists[OMP_LIST_COPYIN];
	  clausesa[GFC_OMP_SPLIT_PARALLEL].num_threads_list
	    = code->ext.omp_clauses->num_threads_list;
	  clausesa[GFC_OMP_SPLIT_PARALLEL].num_threads_strict
	    = code->ext.omp_clauses->num_threads_strict;
	  clausesa[GFC_OMP_SPLIT_PARALLEL].num_threads_dims
	    = code->ext.omp_clauses->num_threads_dims;
	  clausesa[GFC_OMP_SPLIT_PARALLEL].proc_bind
	    = code->ext.omp_clauses->proc_bind;
	  /* Shared and default clauses are allowed on parallel, teams
	     and taskloop.  */
	  clausesa[GFC_OMP_SPLIT_PARALLEL].lists[OMP_LIST_SHARED]
	    = code->ext.omp_clauses->lists[OMP_LIST_SHARED];
	  clausesa[GFC_OMP_SPLIT_PARALLEL].default_sharing
	    = code->ext.omp_clauses->default_sharing;
	  clausesa[GFC_OMP_SPLIT_PARALLEL].if_exprs[OMP_IF_PARALLEL]
	    = code->ext.omp_clauses->if_exprs[OMP_IF_PARALLEL];
	  /* And this is copied to all.  */
	  clausesa[GFC_OMP_SPLIT_PARALLEL].if_expr
	    = code->ext.omp_clauses->if_expr;
	  clausesa[GFC_OMP_SPLIT_PARALLEL].message
	    = code->ext.omp_clauses->message;
	  clausesa[GFC_OMP_SPLIT_PARALLEL].severity
	    = code->ext.omp_clauses->severity;
	}
      if (mask & GFC_OMP_MASK_MASKED)
	clausesa[GFC_OMP_SPLIT_MASKED].filter = code->ext.omp_clauses->filter;
      if ((mask & GFC_OMP_MASK_DO) && !is_loop)
	{
	  /* First the clauses that are unique to some constructs.  */
	  clausesa[GFC_OMP_SPLIT_DO].ordered
	    = code->ext.omp_clauses->ordered;
	  clausesa[GFC_OMP_SPLIT_DO].orderedc
	    = code->ext.omp_clauses->orderedc;
	  clausesa[GFC_OMP_SPLIT_DO].sched_kind
	    = code->ext.omp_clauses->sched_kind;
	  if (innermost == GFC_OMP_SPLIT_SIMD)
	    clausesa[GFC_OMP_SPLIT_DO].sched_simd
	      = code->ext.omp_clauses->sched_simd;
	  clausesa[GFC_OMP_SPLIT_DO].sched_monotonic
	    = code->ext.omp_clauses->sched_monotonic;
	  clausesa[GFC_OMP_SPLIT_DO].sched_nonmonotonic
	    = code->ext.omp_clauses->sched_nonmonotonic;
	  clausesa[GFC_OMP_SPLIT_DO].chunk_size
	    = code->ext.omp_clauses->chunk_size;
	  clausesa[GFC_OMP_SPLIT_DO].nowait
	    = code->ext.omp_clauses->nowait;
	}
      if (mask & GFC_OMP_MASK_DO)
	{
	  clausesa[GFC_OMP_SPLIT_DO].bind
	    = code->ext.omp_clauses->bind;
	  /* Duplicate collapse.  */
	  clausesa[GFC_OMP_SPLIT_DO].collapse
	    = code->ext.omp_clauses->collapse;
	  clausesa[GFC_OMP_SPLIT_DO].order_concurrent
	    = code->ext.omp_clauses->order_concurrent;
	  clausesa[GFC_OMP_SPLIT_DO].order_unconstrained
	    = code->ext.omp_clauses->order_unconstrained;
	  clausesa[GFC_OMP_SPLIT_DO].order_reproducible
	    = code->ext.omp_clauses->order_reproducible;
	}
      if (mask & GFC_OMP_MASK_SIMD)
	{
	  clausesa[GFC_OMP_SPLIT_SIMD].safelen_expr
	    = code->ext.omp_clauses->safelen_expr;
	  clausesa[GFC_OMP_SPLIT_SIMD].simdlen_expr
	    = code->ext.omp_clauses->simdlen_expr;
	  clausesa[GFC_OMP_SPLIT_SIMD].simdlen_type
	    = code->ext.omp_clauses->simdlen_type;
	  clausesa[GFC_OMP_SPLIT_SIMD].simdlen_divisor
	    = code->ext.omp_clauses->simdlen_divisor;
	  clausesa[GFC_OMP_SPLIT_SIMD].lists[OMP_LIST_ALIGNED]
	    = code->ext.omp_clauses->lists[OMP_LIST_ALIGNED];
	  /* Duplicate collapse.  */
	  clausesa[GFC_OMP_SPLIT_SIMD].collapse
	    = code->ext.omp_clauses->collapse;
	  clausesa[GFC_OMP_SPLIT_SIMD].if_exprs[OMP_IF_SIMD]
	    = code->ext.omp_clauses->if_exprs[OMP_IF_SIMD];
	  clausesa[GFC_OMP_SPLIT_SIMD].order_concurrent
	    = code->ext.omp_clauses->order_concurrent;
	  clausesa[GFC_OMP_SPLIT_SIMD].order_unconstrained
	    = code->ext.omp_clauses->order_unconstrained;
	  clausesa[GFC_OMP_SPLIT_SIMD].order_reproducible
	    = code->ext.omp_clauses->order_reproducible;
	  /* And this is copied to all.  */
	  clausesa[GFC_OMP_SPLIT_SIMD].if_expr
	    = code->ext.omp_clauses->if_expr;
	}
      if (mask & GFC_OMP_MASK_TASKLOOP)
	{
	  /* First the clauses that are unique to some constructs.  */
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].nogroup
	    = code->ext.omp_clauses->nogroup;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].grainsize
	    = code->ext.omp_clauses->grainsize;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].grainsize_strict
	    = code->ext.omp_clauses->grainsize_strict;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].num_tasks
	    = code->ext.omp_clauses->num_tasks;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].num_tasks_strict
	    = code->ext.omp_clauses->num_tasks_strict;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].priority
	    = code->ext.omp_clauses->priority;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].final_expr
	    = code->ext.omp_clauses->final_expr;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].untied
	    = code->ext.omp_clauses->untied;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].mergeable
	    = code->ext.omp_clauses->mergeable;
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].if_exprs[OMP_IF_TASKLOOP]
	    = code->ext.omp_clauses->if_exprs[OMP_IF_TASKLOOP];
	  /* And this is copied to all.  */
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].if_expr
	    = code->ext.omp_clauses->if_expr;
	  /* Shared and default clauses are allowed on parallel, teams
	     and taskloop.  */
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].lists[OMP_LIST_SHARED]
	    = code->ext.omp_clauses->lists[OMP_LIST_SHARED];
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].default_sharing
	    = code->ext.omp_clauses->default_sharing;
	  /* Duplicate collapse.  */
	  clausesa[GFC_OMP_SPLIT_TASKLOOP].collapse
	    = code->ext.omp_clauses->collapse;
	}
      /* Private clause is supported on all constructs but master/masked,
	 it is enough to put it on the innermost one except for master/masked.  For
	 !$ omp parallel do put it on parallel though,
	 as that's what we did for OpenMP 3.1.  */
      clausesa[((innermost == GFC_OMP_SPLIT_DO && !is_loop)
		|| code->op == EXEC_OMP_PARALLEL_MASTER
		|| code->op == EXEC_OMP_PARALLEL_MASKED)
	       ? (int) GFC_OMP_SPLIT_PARALLEL
	       : innermost].lists[OMP_LIST_PRIVATE]
	= code->ext.omp_clauses->lists[OMP_LIST_PRIVATE];
      /* Firstprivate clause is supported on all constructs but
	 simd and masked/master.  Put it on the outermost of those and duplicate
	 on parallel and teams.  */
      if (mask & GFC_OMP_MASK_TARGET)
	gfc_add_firstprivate_if_unmapped (&clausesa[GFC_OMP_SPLIT_TARGET],
					  code->ext.omp_clauses);
      if (mask & GFC_OMP_MASK_TEAMS)
	clausesa[GFC_OMP_SPLIT_TEAMS].lists[OMP_LIST_FIRSTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_FIRSTPRIVATE];
      else if (mask & GFC_OMP_MASK_DISTRIBUTE)
	clausesa[GFC_OMP_SPLIT_DISTRIBUTE].lists[OMP_LIST_FIRSTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_FIRSTPRIVATE];
      if (mask & GFC_OMP_MASK_TASKLOOP)
	clausesa[GFC_OMP_SPLIT_TASKLOOP].lists[OMP_LIST_FIRSTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_FIRSTPRIVATE];
      if ((mask & GFC_OMP_MASK_PARALLEL)
	  && !(mask & GFC_OMP_MASK_TASKLOOP))
	clausesa[GFC_OMP_SPLIT_PARALLEL].lists[OMP_LIST_FIRSTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_FIRSTPRIVATE];
      else if ((mask & GFC_OMP_MASK_DO) && !is_loop)
	clausesa[GFC_OMP_SPLIT_DO].lists[OMP_LIST_FIRSTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_FIRSTPRIVATE];
      /* Lastprivate is allowed on distribute, do, simd, taskloop and loop.
         In parallel do{, simd} we actually want to put it on
	 parallel rather than do.  */
      if (mask & GFC_OMP_MASK_DISTRIBUTE)
	clausesa[GFC_OMP_SPLIT_DISTRIBUTE].lists[OMP_LIST_LASTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_LASTPRIVATE];
      if (mask & GFC_OMP_MASK_TASKLOOP)
	clausesa[GFC_OMP_SPLIT_TASKLOOP].lists[OMP_LIST_LASTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_LASTPRIVATE];
      if ((mask & GFC_OMP_MASK_PARALLEL) && !is_loop
	  && !(mask & GFC_OMP_MASK_TASKLOOP))
	clausesa[GFC_OMP_SPLIT_PARALLEL].lists[OMP_LIST_LASTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_LASTPRIVATE];
      else if (mask & GFC_OMP_MASK_DO)
	clausesa[GFC_OMP_SPLIT_DO].lists[OMP_LIST_LASTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_LASTPRIVATE];
      if (mask & GFC_OMP_MASK_SIMD)
	clausesa[GFC_OMP_SPLIT_SIMD].lists[OMP_LIST_LASTPRIVATE]
	  = code->ext.omp_clauses->lists[OMP_LIST_LASTPRIVATE];
      /* Reduction is allowed on simd, do, parallel, teams, taskloop, and loop.
	 Duplicate it on all of them, but
	 - omit on do if parallel is present;
	 - omit on task and parallel if loop is present;
	 additionally, inscan applies to do/simd only.  */
      for (int i = OMP_LIST_REDUCTION; i <= OMP_LIST_REDUCTION_TASK; i++)
	{
	  if (mask & GFC_OMP_MASK_TASKLOOP
	      && i != OMP_LIST_REDUCTION_INSCAN)
	    clausesa[GFC_OMP_SPLIT_TASKLOOP].lists[i]
	      = code->ext.omp_clauses->lists[i];
	  if (mask & GFC_OMP_MASK_TEAMS
	      && i != OMP_LIST_REDUCTION_INSCAN
	      && !is_loop)
	    clausesa[GFC_OMP_SPLIT_TEAMS].lists[i]
	      = code->ext.omp_clauses->lists[i];
	  if (mask & GFC_OMP_MASK_PARALLEL
	      && i != OMP_LIST_REDUCTION_INSCAN
	      && !(mask & GFC_OMP_MASK_TASKLOOP)
	      && !is_loop)
	    clausesa[GFC_OMP_SPLIT_PARALLEL].lists[i]
	      = code->ext.omp_clauses->lists[i];
	  else if (mask & GFC_OMP_MASK_DO)
	    clausesa[GFC_OMP_SPLIT_DO].lists[i]
	      = code->ext.omp_clauses->lists[i];
	  if (mask & GFC_OMP_MASK_SIMD)
	    clausesa[GFC_OMP_SPLIT_SIMD].lists[i]
	      = code->ext.omp_clauses->lists[i];
	}
      if (mask & GFC_OMP_MASK_TARGET)
	clausesa[GFC_OMP_SPLIT_TARGET].lists[OMP_LIST_IN_REDUCTION]
	  = code->ext.omp_clauses->lists[OMP_LIST_IN_REDUCTION];
      if (mask & GFC_OMP_MASK_TASKLOOP)
	clausesa[GFC_OMP_SPLIT_TASKLOOP].lists[OMP_LIST_IN_REDUCTION]
	  = code->ext.omp_clauses->lists[OMP_LIST_IN_REDUCTION];
      /* Linear clause is supported on do and simd,
	 put it on the innermost one.  */
      clausesa[innermost].lists[OMP_LIST_LINEAR]
	= code->ext.omp_clauses->lists[OMP_LIST_LINEAR];
    }
   /* Propagate firstprivate/lastprivate/reduction vars to
      shared (parallel, teams) and map-tofrom (target).  */
   if (mask & GFC_OMP_MASK_TARGET)
     gfc_add_clause_implicitly (&clausesa[GFC_OMP_SPLIT_TARGET],
				code->ext.omp_clauses, true, false);
   if ((mask & GFC_OMP_MASK_PARALLEL) && innermost != GFC_OMP_MASK_PARALLEL)
     gfc_add_clause_implicitly (&clausesa[GFC_OMP_SPLIT_PARALLEL],
				code->ext.omp_clauses, false,
				mask & GFC_OMP_MASK_DO);
   if (mask & GFC_OMP_MASK_TEAMS && innermost != GFC_OMP_MASK_TEAMS)
     gfc_add_clause_implicitly (&clausesa[GFC_OMP_SPLIT_TEAMS],
				code->ext.omp_clauses, false, false);
   if (((mask & (GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO))
	== (GFC_OMP_MASK_PARALLEL | GFC_OMP_MASK_DO))
       && !is_loop)
    clausesa[GFC_OMP_SPLIT_DO].nowait = true;

   /* Distribute allocate clause to do, parallel, distribute, teams, target
      and taskloop.  The code below iterates over variables in the
      allocate list and checks if that available is also in any
      privatization clause on those construct.  If yes, then we add it
      to the list of 'allocate'ed variables for that construct.  If a
      variable is found in none of them then we issue an error.  */

   if (code->ext.omp_clauses->lists[OMP_LIST_ALLOCATE])
     {
       gfc_omp_namelist *alloc_nl, *priv_nl;
       gfc_omp_namelist *tails[GFC_OMP_SPLIT_NUM];
       for (alloc_nl = code->ext.omp_clauses->lists[OMP_LIST_ALLOCATE];
	   alloc_nl; alloc_nl = alloc_nl->next)
	 {
	   bool found = false;
	   for (int i = GFC_OMP_SPLIT_DO; i <= GFC_OMP_SPLIT_TASKLOOP; i++)
	     {
	       gfc_omp_namelist *p;
	       int list;
	       for (list = 0; list < OMP_LIST_NUM; list++)
		 {
		   switch (list)
		   {
		     case OMP_LIST_PRIVATE:
		     case OMP_LIST_FIRSTPRIVATE:
		     case OMP_LIST_LASTPRIVATE:
		     case OMP_LIST_REDUCTION:
		     case OMP_LIST_REDUCTION_INSCAN:
		     case OMP_LIST_REDUCTION_TASK:
		     case OMP_LIST_IN_REDUCTION:
		     case OMP_LIST_TASK_REDUCTION:
		     case OMP_LIST_LINEAR:
		       for (priv_nl = clausesa[i].lists[list]; priv_nl;
			    priv_nl = priv_nl->next)
			 if (alloc_nl->sym == priv_nl->sym)
			   {
			     found = true;
			     p = gfc_get_omp_namelist ();
			     p->sym = alloc_nl->sym;
			     p->expr = alloc_nl->expr;
			     p->u.align = alloc_nl->u.align;
			     p->u2.allocator = alloc_nl->u2.allocator;
			     p->where = alloc_nl->where;
			     if (clausesa[i].lists[OMP_LIST_ALLOCATE] == NULL)
			       {
				 clausesa[i].lists[OMP_LIST_ALLOCATE] = p;
				 tails[i] = p;
			       }
			     else
			       {
				 tails[i]->next = p;
				 tails[i] = tails[i]->next;
			       }
			   }
		       break;
		     default:
		       break;
		   }
		 }
	     }
	   if (!found)
	     gfc_error ("%qs specified in %<allocate%> clause at %L but not "
			"in an explicit privatization clause",
			alloc_nl->sym->name, &alloc_nl->where);
	 }
     }
}

static tree
gfc_trans_omp_do_simd (gfc_code *code, stmtblock_t *pblock,
		       gfc_omp_clauses *clausesa, tree omp_clauses)
{
  stmtblock_t block;
  gfc_omp_clauses clausesa_buf[GFC_OMP_SPLIT_NUM];
  tree stmt, body, omp_do_clauses = NULL_TREE;
  bool free_clausesa = false;

  if (pblock == NULL)
    gfc_start_block (&block);
  else
    gfc_init_block (&block);

  if (clausesa == NULL)
    {
      clausesa = clausesa_buf;
      gfc_split_omp_clauses (code, clausesa);
      free_clausesa = true;
    }
  if (flag_openmp)
    omp_do_clauses
      = gfc_trans_omp_clauses (&block, &clausesa[GFC_OMP_SPLIT_DO], code->loc);
  body = gfc_trans_omp_do (code, EXEC_OMP_SIMD, pblock ? pblock : &block,
			   &clausesa[GFC_OMP_SPLIT_SIMD], omp_clauses);
  if (pblock == NULL)
    {
      if (TREE_CODE (body) != BIND_EXPR)
	body = build3_v (BIND_EXPR, NULL, body, poplevel (1, 0));
      else
	poplevel (0, 0);
    }
  else if (TREE_CODE (body) != BIND_EXPR)
    body = build3_v (BIND_EXPR, NULL, body, NULL_TREE);
  if (flag_openmp)
    {
      stmt = make_node (OMP_FOR);
      SET_EXPR_LOCATION (stmt, gfc_get_location (&code->loc));
      TREE_TYPE (stmt) = void_type_node;
      OMP_FOR_BODY (stmt) = body;
      OMP_FOR_CLAUSES (stmt) = omp_do_clauses;
    }
  else
    stmt = body;
  gfc_add_expr_to_block (&block, stmt);
  if (free_clausesa)
    gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_parallel_do (gfc_code *code, bool is_loop, stmtblock_t *pblock,
			   gfc_omp_clauses *clausesa)
{
  stmtblock_t block, *new_pblock = pblock;
  gfc_omp_clauses clausesa_buf[GFC_OMP_SPLIT_NUM];
  tree stmt, omp_clauses = NULL_TREE;
  bool free_clausesa = false;

  if (pblock == NULL)
    gfc_start_block (&block);
  else
    gfc_init_block (&block);

  if (clausesa == NULL)
    {
      clausesa = clausesa_buf;
      gfc_split_omp_clauses (code, clausesa);
      free_clausesa = true;
    }
  omp_clauses
    = gfc_trans_omp_clauses (&block, &clausesa[GFC_OMP_SPLIT_PARALLEL],
			     code->loc);
  if (pblock == NULL)
    {
      if (!clausesa[GFC_OMP_SPLIT_DO].ordered
	  && clausesa[GFC_OMP_SPLIT_DO].sched_kind != OMP_SCHED_STATIC)
	new_pblock = &block;
      else
	pushlevel ();
    }
  stmt = gfc_trans_omp_do (code, is_loop ? EXEC_OMP_LOOP : EXEC_OMP_DO,
			   new_pblock, &clausesa[GFC_OMP_SPLIT_DO],
			   omp_clauses);
  if (pblock == NULL)
    {
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
    }
  else if (TREE_CODE (stmt) != BIND_EXPR)
    stmt = build3_v (BIND_EXPR, NULL, stmt, NULL_TREE);
  stmt = build2_loc (gfc_get_location (&code->loc), OMP_PARALLEL,
		     void_type_node, stmt, omp_clauses);
  OMP_PARALLEL_COMBINED (stmt) = 1;
  gfc_add_expr_to_block (&block, stmt);
  if (free_clausesa)
    gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_parallel_do_simd (gfc_code *code, stmtblock_t *pblock,
				gfc_omp_clauses *clausesa)
{
  stmtblock_t block;
  gfc_omp_clauses clausesa_buf[GFC_OMP_SPLIT_NUM];
  tree stmt, omp_clauses = NULL_TREE;
  bool free_clausesa = false;

  if (pblock == NULL)
    gfc_start_block (&block);
  else
    gfc_init_block (&block);

  if (clausesa == NULL)
    {
      clausesa = clausesa_buf;
      gfc_split_omp_clauses (code, clausesa);
      free_clausesa = true;
    }
  if (flag_openmp)
    omp_clauses
      = gfc_trans_omp_clauses (&block, &clausesa[GFC_OMP_SPLIT_PARALLEL],
			       code->loc);
  if (pblock == NULL)
    pushlevel ();
  stmt = gfc_trans_omp_do_simd (code, pblock, clausesa, omp_clauses);
  if (pblock == NULL)
    {
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
    }
  else if (TREE_CODE (stmt) != BIND_EXPR)
    stmt = build3_v (BIND_EXPR, NULL, stmt, NULL_TREE);
  if (flag_openmp)
    {
      stmt = build2_loc (gfc_get_location (&code->loc), OMP_PARALLEL,
			 void_type_node, stmt, omp_clauses);
      OMP_PARALLEL_COMBINED (stmt) = 1;
    }
  gfc_add_expr_to_block (&block, stmt);
  if (free_clausesa)
    gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_parallel_sections (gfc_code *code)
{
  stmtblock_t block;
  gfc_omp_clauses section_clauses;
  tree stmt, omp_clauses;

  memset (&section_clauses, 0, sizeof (section_clauses));
  section_clauses.nowait = true;

  gfc_start_block (&block);
  omp_clauses = gfc_trans_omp_clauses (&block, code->ext.omp_clauses,
				       code->loc);
  pushlevel ();
  stmt = gfc_trans_omp_sections (code, &section_clauses);
  if (TREE_CODE (stmt) != BIND_EXPR)
    stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  else
    poplevel (0, 0);
  stmt = build2_loc (gfc_get_location (&code->loc), OMP_PARALLEL,
		     void_type_node, stmt, omp_clauses);
  OMP_PARALLEL_COMBINED (stmt) = 1;
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_parallel_workshare (gfc_code *code)
{
  stmtblock_t block;
  gfc_omp_clauses workshare_clauses;
  tree stmt, omp_clauses;

  memset (&workshare_clauses, 0, sizeof (workshare_clauses));
  workshare_clauses.nowait = true;

  gfc_start_block (&block);
  omp_clauses = gfc_trans_omp_clauses (&block, code->ext.omp_clauses,
				       code->loc);
  pushlevel ();
  stmt = gfc_trans_omp_workshare (code, &workshare_clauses);
  stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  stmt = build2_loc (gfc_get_location (&code->loc), OMP_PARALLEL,
		     void_type_node, stmt, omp_clauses);
  OMP_PARALLEL_COMBINED (stmt) = 1;
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_scope (gfc_code *code)
{
  stmtblock_t block;
  tree body = gfc_trans_code (code->block->next);
  if (IS_EMPTY_STMT (body))
    return body;
  gfc_start_block (&block);
  tree omp_clauses = gfc_trans_omp_clauses (&block, code->ext.omp_clauses,
					    code->loc);
  tree stmt = make_node (OMP_SCOPE);
  SET_EXPR_LOCATION (stmt, gfc_get_location (&code->loc));
  TREE_TYPE (stmt) = void_type_node;
  OMP_SCOPE_BODY (stmt) = body;
  OMP_SCOPE_CLAUSES (stmt) = omp_clauses;
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_sections (gfc_code *code, gfc_omp_clauses *clauses)
{
  stmtblock_t block, body;
  tree omp_clauses, stmt;
  bool has_lastprivate = clauses->lists[OMP_LIST_LASTPRIVATE] != NULL;
  location_t loc = gfc_get_location (&code->loc);

  gfc_start_block (&block);

  omp_clauses = gfc_trans_omp_clauses (&block, clauses, code->loc);

  gfc_init_block (&body);
  for (code = code->block; code; code = code->block)
    {
      /* Last section is special because of lastprivate, so even if it
	 is empty, chain it in.  */
      stmt = gfc_trans_omp_code (code->next,
				 has_lastprivate && code->block == NULL);
      if (! IS_EMPTY_STMT (stmt))
	{
	  stmt = build1_v (OMP_SECTION, stmt);
	  gfc_add_expr_to_block (&body, stmt);
	}
    }
  stmt = gfc_finish_block (&body);

  stmt = build2_loc (loc, OMP_SECTIONS, void_type_node, stmt, omp_clauses);
  gfc_add_expr_to_block (&block, stmt);

  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_single (gfc_code *code, gfc_omp_clauses *clauses)
{
  stmtblock_t block;
  gfc_start_block (&block);
  tree omp_clauses = gfc_trans_omp_clauses (&block, clauses, code->loc);
  tree stmt = gfc_trans_omp_code (code->block->next, true);
  stmt = build2_loc (gfc_get_location (&code->loc), OMP_SINGLE, void_type_node,
		     stmt, omp_clauses);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_task (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, omp_clauses;

  gfc_start_block (&block);
  omp_clauses = gfc_trans_omp_clauses (&block, code->ext.omp_clauses,
				       code->loc);
  pushlevel ();
  stmt = gfc_trans_omp_code (code->block->next, true);
  stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  stmt = build2_loc (gfc_get_location (&code->loc), OMP_TASK, void_type_node,
		     stmt, omp_clauses);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_taskgroup (gfc_code *code)
{
  stmtblock_t block;
  gfc_start_block (&block);
  tree body = gfc_trans_code (code->block->next);
  tree stmt = make_node (OMP_TASKGROUP);
  SET_EXPR_LOCATION (stmt, gfc_get_location (&code->loc));
  TREE_TYPE (stmt) = void_type_node;
  OMP_TASKGROUP_BODY (stmt) = body;
  OMP_TASKGROUP_CLAUSES (stmt) = gfc_trans_omp_clauses (&block,
							code->ext.omp_clauses,
							code->loc);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_taskwait (gfc_code *code)
{
  if (!code->ext.omp_clauses)
    {
      tree decl = builtin_decl_explicit (BUILT_IN_GOMP_TASKWAIT);
      return build_call_expr_loc (input_location, decl, 0);
    }
  stmtblock_t block;
  gfc_start_block (&block);
  tree stmt = make_node (OMP_TASK);
  SET_EXPR_LOCATION (stmt, gfc_get_location (&code->loc));
  TREE_TYPE (stmt) = void_type_node;
  OMP_TASK_BODY (stmt) = NULL_TREE;
  OMP_TASK_CLAUSES (stmt) = gfc_trans_omp_clauses (&block,
						   code->ext.omp_clauses,
						   code->loc);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_taskyield (void)
{
  tree decl = builtin_decl_explicit (BUILT_IN_GOMP_TASKYIELD);
  return build_call_expr_loc (input_location, decl, 0);
}

static tree
gfc_trans_omp_distribute (gfc_code *code, gfc_omp_clauses *clausesa)
{
  stmtblock_t block;
  gfc_omp_clauses clausesa_buf[GFC_OMP_SPLIT_NUM];
  tree stmt, omp_clauses = NULL_TREE;
  bool free_clausesa = false;

  gfc_start_block (&block);
  if (clausesa == NULL)
    {
      clausesa = clausesa_buf;
      gfc_split_omp_clauses (code, clausesa);
      free_clausesa = true;
    }
  if (flag_openmp)
    omp_clauses
      = gfc_trans_omp_clauses (&block, &clausesa[GFC_OMP_SPLIT_DISTRIBUTE],
			       code->loc);
  switch (code->op)
    {
    case EXEC_OMP_DISTRIBUTE:
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE:
    case EXEC_OMP_TEAMS_DISTRIBUTE:
      /* This is handled in gfc_trans_omp_do.  */
      gcc_unreachable ();
      break;
    case EXEC_OMP_DISTRIBUTE_PARALLEL_DO:
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO:
    case EXEC_OMP_TEAMS_DISTRIBUTE_PARALLEL_DO:
      stmt = gfc_trans_omp_parallel_do (code, false, &block, clausesa);
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
      break;
    case EXEC_OMP_DISTRIBUTE_PARALLEL_DO_SIMD:
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD:
    case EXEC_OMP_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD:
      stmt = gfc_trans_omp_parallel_do_simd (code, &block, clausesa);
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
      break;
    case EXEC_OMP_DISTRIBUTE_SIMD:
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_SIMD:
    case EXEC_OMP_TEAMS_DISTRIBUTE_SIMD:
      stmt = gfc_trans_omp_do (code, EXEC_OMP_SIMD, &block,
			       &clausesa[GFC_OMP_SPLIT_SIMD], NULL_TREE);
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
      break;
    default:
      gcc_unreachable ();
    }
  if (flag_openmp)
    {
      tree distribute = make_node (OMP_DISTRIBUTE);
      SET_EXPR_LOCATION (distribute, gfc_get_location (&code->loc));
      TREE_TYPE (distribute) = void_type_node;
      OMP_FOR_BODY (distribute) = stmt;
      OMP_FOR_CLAUSES (distribute) = omp_clauses;
      stmt = distribute;
    }
  gfc_add_expr_to_block (&block, stmt);
  if (free_clausesa)
    gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_teams (gfc_code *code, gfc_omp_clauses *clausesa,
		     tree omp_clauses)
{
  stmtblock_t block;
  gfc_omp_clauses clausesa_buf[GFC_OMP_SPLIT_NUM];
  tree stmt;
  bool combined = true, free_clausesa = false;

  gfc_start_block (&block);
  if (clausesa == NULL)
    {
      clausesa = clausesa_buf;
      gfc_split_omp_clauses (code, clausesa);
      free_clausesa = true;
    }
  if (flag_openmp)
    {
      omp_clauses
	= chainon (omp_clauses,
		   gfc_trans_omp_clauses (&block,
					  &clausesa[GFC_OMP_SPLIT_TEAMS],
					  code->loc));
      pushlevel ();
    }
  switch (code->op)
    {
    case EXEC_OMP_TARGET_TEAMS:
    case EXEC_OMP_TEAMS:
      stmt = gfc_trans_omp_code (code->block->next, true);
      combined = false;
      break;
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE:
    case EXEC_OMP_TEAMS_DISTRIBUTE:
      stmt = gfc_trans_omp_do (code, EXEC_OMP_DISTRIBUTE, NULL,
			       &clausesa[GFC_OMP_SPLIT_DISTRIBUTE],
			       NULL);
      break;
    case EXEC_OMP_TARGET_TEAMS_LOOP:
    case EXEC_OMP_TEAMS_LOOP:
      stmt = gfc_trans_omp_do (code, EXEC_OMP_LOOP, NULL,
			       &clausesa[GFC_OMP_SPLIT_DO],
			       NULL);
      break;
    default:
      stmt = gfc_trans_omp_distribute (code, clausesa);
      break;
    }
  if (flag_openmp)
    {
      stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      stmt = build2_loc (gfc_get_location (&code->loc), OMP_TEAMS,
			 void_type_node, stmt, omp_clauses);
      if (combined)
	OMP_TEAMS_COMBINED (stmt) = 1;
    }
  gfc_add_expr_to_block (&block, stmt);
  if (free_clausesa)
    gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_target (gfc_code *code)
{
  stmtblock_t block;
  gfc_omp_clauses clausesa[GFC_OMP_SPLIT_NUM];
  tree stmt, omp_clauses = NULL_TREE;

  gfc_start_block (&block);

  /* For target + teams, evaluate some clauses on the host; as for those their
     expressions must be target consistent, this is also permitted when
     nested and not only for combined directives.  */
  bool combined_teams_dir = false;
  if (flag_openmp)
    switch (code->op)
      {
      case EXEC_OMP_TARGET_TEAMS:
      case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE:
      case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO:
      case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD:
      case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_SIMD:
      case EXEC_OMP_TARGET_TEAMS_LOOP:
	combined_teams_dir = true;
	break;
      default:
	combined_teams_dir = false;
	break;
      }
  tree tree_tgt_clauses = NULL_TREE, tree_teams_clauses = NULL_TREE;
  gfc_omp_clauses *teams_clauses = NULL;
  if (flag_openmp && code->op == EXEC_OMP_TARGET && code->block->next)
    {
      gfc_code *code2 = (code->block->next->op == EXEC_BLOCK
			 ? code->block->next->ext.block.ns->code
			 : code->block->next);
      if (code2)
	switch (code2->op)
	  {
	  case EXEC_OMP_TEAMS:
	  case EXEC_OMP_TEAMS_DISTRIBUTE:
	  case EXEC_OMP_TEAMS_DISTRIBUTE_PARALLEL_DO:
	  case EXEC_OMP_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD:
	  case EXEC_OMP_TEAMS_DISTRIBUTE_SIMD:
	  case EXEC_OMP_TEAMS_LOOP:
	    teams_clauses = code2->ext.omp_clauses;
	    break;
	  default:
	    break;
	  }
     }
  if ((teams_clauses && teams_clauses->num_teams_list)
       || (combined_teams_dir && code->ext.omp_clauses->num_teams_list))
    {
      gfc_omp_clauses *num_teams_clauses
	= teams_clauses ? teams_clauses : code->ext.omp_clauses;
      tree c, t, num_teams = NULL_TREE;
      for (gfc_expr_list *el = num_teams_clauses->num_teams_list;
	   el; el = el->next)
	{
	  t = gfc_convert_expr_to_tree (&block, el->expr);
	  if (DECL_P (t))
	    {
	      c = build_omp_clause (gfc_get_location (&el->expr->where),
				    OMP_CLAUSE_FIRSTPRIVATE);
	      OMP_CLAUSE_DECL (c) = t;
	      tree_tgt_clauses = gfc_trans_add_clause (c, tree_tgt_clauses);
	    }
	  num_teams = tree_cons (NULL_TREE, t, num_teams);
	}
      locus *loc = &num_teams_clauses->num_teams_list->expr->where;
      c = build_omp_clause (gfc_get_location (loc), OMP_CLAUSE_NUM_TEAMS);
      if (num_teams_clauses->num_teams_dims)
	{
	  OMP_CLAUSE_NUM_TEAMS_LOWER_EXPR (c) = NULL_TREE;
	  OMP_CLAUSE_NUM_TEAMS_UPPER_EXPR (c) = nreverse (num_teams);
	  OMP_CLAUSE_NUM_TEAMS_DIMS (c) = num_teams_clauses->num_teams_dims;
	}
      else
	{
	  OMP_CLAUSE_NUM_TEAMS_UPPER_EXPR (c) = TREE_VALUE (num_teams);
	  if (TREE_CHAIN (num_teams))
	    OMP_CLAUSE_NUM_TEAMS_LOWER_EXPR (c)
	      = TREE_VALUE (TREE_CHAIN (num_teams));
	}
      tree_tgt_clauses = gfc_trans_add_clause (c, tree_tgt_clauses);
      tree_teams_clauses = gfc_trans_add_clause (unshare_expr (c),
						 tree_teams_clauses);
      gfc_free_expr_list (num_teams_clauses->num_teams_list);
      num_teams_clauses->num_teams_list = NULL;
    }
  if ((teams_clauses && teams_clauses->thread_limit_list)
      || (combined_teams_dir && code->ext.omp_clauses->thread_limit_list))
    {
      /* thread_limit can be put on target and on teams, use the team one as
	 having higher precedence.  */
      gfc_omp_clauses *thread_limit_clauses
	= (teams_clauses && teams_clauses->thread_limit_list
	   ? teams_clauses : code->ext.omp_clauses);
      tree c, t, thread_limit = NULL_TREE;
      for (gfc_expr_list *el = thread_limit_clauses->thread_limit_list;
	   el; el = el->next)
	{
	  t = gfc_convert_expr_to_tree (&block, el->expr);
	  if (DECL_P (t))
	    {
	      c = build_omp_clause (gfc_get_location (&el->expr->where),
				    OMP_CLAUSE_FIRSTPRIVATE);
	      OMP_CLAUSE_DECL (c) = t;
	      tree_tgt_clauses = gfc_trans_add_clause (c, tree_tgt_clauses);
	    }
	  thread_limit = tree_cons (NULL_TREE, t, thread_limit);
	}
      locus *loc = &thread_limit_clauses->thread_limit_list->expr->where;
      c = build_omp_clause (gfc_get_location (loc), OMP_CLAUSE_THREAD_LIMIT);
      OMP_CLAUSE_THREAD_LIMIT_EXPR (c) = nreverse (thread_limit);
      OMP_CLAUSE_THREAD_LIMIT_STRICT (c)
	= thread_limit_clauses->thread_limit_strict;
      OMP_CLAUSE_THREAD_LIMIT_DIMS (c)
	= thread_limit_clauses->thread_limit_dims;
      tree_tgt_clauses = gfc_trans_add_clause (c, tree_tgt_clauses);
      tree_teams_clauses = gfc_trans_add_clause (unshare_expr (c),
						 tree_teams_clauses);
      gfc_free_expr_list (thread_limit_clauses->thread_limit_list);
      thread_limit_clauses->thread_limit_list = NULL;
      gfc_free_expr_list (code->ext.omp_clauses->thread_limit_list);
      code->ext.omp_clauses->thread_limit_list = NULL;
    }
  if ((teams_clauses && teams_clauses->dyn_groupprivate)
      || (combined_teams_dir && code->ext.omp_clauses->dyn_groupprivate))
    {
      /* dyn_groupprivate can be put on target and on teams, use the team one as
	 having higher precedence.  */
      gfc_omp_clauses *dyn_gp_clauses
	= (teams_clauses && teams_clauses->dyn_groupprivate
	   ? teams_clauses : code->ext.omp_clauses);
      gfc_omp_clauses tmp = {};
      tmp.dyn_groupprivate = dyn_gp_clauses->dyn_groupprivate;
      tmp.fallback = dyn_gp_clauses->fallback;
      tree c = gfc_trans_omp_clauses (&block, &tmp, code->loc);
      if (DECL_P (OMP_CLAUSE_DYN_GROUPPRIVATE_EXPR (c)))
	{
	  tree c2;
	  OMP_CLAUSE_DYN_GROUPPRIVATE_EXPR (c)
	    = gfc_evaluate_now (OMP_CLAUSE_DYN_GROUPPRIVATE_EXPR (c), &block);
	  c2 = build_omp_clause (OMP_CLAUSE_LOCATION (c),
				 OMP_CLAUSE_FIRSTPRIVATE);
	  OMP_CLAUSE_DECL (c2) = OMP_CLAUSE_DYN_GROUPPRIVATE_EXPR (c);
	  tree_tgt_clauses = gfc_trans_add_clause (c2, tree_tgt_clauses);
	}
      /* There is no need to put the clause also on teams.  */
      tree_tgt_clauses = gfc_trans_add_clause (c, tree_tgt_clauses);
      gfc_free_expr (dyn_gp_clauses->dyn_groupprivate);
      dyn_gp_clauses->dyn_groupprivate = NULL;
      gfc_free_expr (code->ext.omp_clauses->dyn_groupprivate);
      code->ext.omp_clauses->dyn_groupprivate = NULL;
    }
  /* FIXME: also 'if' and 'allocate' are target consistent.  */

  if (flag_openmp
      && !gfc_omp_instantiate_mappers (code, code->ext.omp_clauses,
				       OMP_LIST_MAP))
    {
      gfc_add_expr_to_block (&block, error_mark_node);
      return gfc_finish_block (&block);
    }
  gfc_split_omp_clauses (code, clausesa);
  if (flag_openmp)
    omp_clauses
      = chainon (gfc_trans_omp_clauses (&block, &clausesa[GFC_OMP_SPLIT_TARGET],
					code->loc), tree_tgt_clauses);
  switch (code->op)
    {
    case EXEC_OMP_TARGET:
      pushlevel ();
      if (tree_teams_clauses)
	{
	  gfc_code *code2 = code->block->next;
	  if (code2->op == EXEC_BLOCK)
	    {
	      gcc_checking_assert (!code2->ext.block.ns->sym_root->left
				   && !code2->ext.block.ns->sym_root->right);
	      code2 = code2->ext.block.ns->code;
	    }
	  gcc_checking_assert (code2->next == NULL);
	  stmt = gfc_trans_omp_teams (code2,
				      combined_teams_dir ? clausesa : NULL,
				      tree_teams_clauses);
	}
      else
	stmt = gfc_trans_omp_code (code->block->next, true);
      stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      break;
    case EXEC_OMP_TARGET_PARALLEL:
      {
	stmtblock_t iblock;

	pushlevel ();
	gfc_start_block (&iblock);
	tree inner_clauses
	  = gfc_trans_omp_clauses (&iblock, &clausesa[GFC_OMP_SPLIT_PARALLEL],
				   code->loc);
	stmt = gfc_trans_omp_code (code->block->next, true);
	stmt = build2_loc (input_location, OMP_PARALLEL, void_type_node, stmt,
			   inner_clauses);
	gfc_add_expr_to_block (&iblock, stmt);
	stmt = gfc_finish_block (&iblock);
	if (TREE_CODE (stmt) != BIND_EXPR)
	  stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
	else
	  poplevel (0, 0);
      }
      break;
    case EXEC_OMP_TARGET_PARALLEL_DO:
    case EXEC_OMP_TARGET_PARALLEL_LOOP:
      stmt = gfc_trans_omp_parallel_do (code,
					(code->op
					 == EXEC_OMP_TARGET_PARALLEL_LOOP),
					&block, clausesa);
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
      break;
    case EXEC_OMP_TARGET_PARALLEL_DO_SIMD:
      stmt = gfc_trans_omp_parallel_do_simd (code, &block, clausesa);
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
      break;
    case EXEC_OMP_TARGET_SIMD:
      stmt = gfc_trans_omp_do (code, EXEC_OMP_SIMD, &block,
			       &clausesa[GFC_OMP_SPLIT_SIMD], NULL_TREE);
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
      break;
    default:
      pushlevel ();
      stmt = gfc_trans_omp_teams (code, clausesa, tree_teams_clauses);
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
      break;
    }
  if (flag_openmp)
    {
      stmt = build2_loc (gfc_get_location (&code->loc), OMP_TARGET,
			 void_type_node, stmt, omp_clauses);
      if (code->op != EXEC_OMP_TARGET)
	OMP_TARGET_COMBINED (stmt) = 1;
      cfun->has_omp_target = true;
    }
  gfc_add_expr_to_block (&block, stmt);
  gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_taskloop (gfc_code *code, gfc_exec_op op)
{
  stmtblock_t block;
  gfc_omp_clauses clausesa[GFC_OMP_SPLIT_NUM];
  tree stmt, omp_clauses = NULL_TREE;

  gfc_start_block (&block);
  gfc_split_omp_clauses (code, clausesa);
  if (flag_openmp)
    omp_clauses
      = gfc_trans_omp_clauses (&block, &clausesa[GFC_OMP_SPLIT_TASKLOOP],
			       code->loc);
  switch (op)
    {
    case EXEC_OMP_TASKLOOP:
      /* This is handled in gfc_trans_omp_do.  */
      gcc_unreachable ();
      break;
    case EXEC_OMP_TASKLOOP_SIMD:
      stmt = gfc_trans_omp_do (code, EXEC_OMP_SIMD, &block,
			       &clausesa[GFC_OMP_SPLIT_SIMD], NULL_TREE);
      if (TREE_CODE (stmt) != BIND_EXPR)
	stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
      else
	poplevel (0, 0);
      break;
    default:
      gcc_unreachable ();
    }
  if (flag_openmp)
    {
      tree taskloop = make_node (OMP_TASKLOOP);
      SET_EXPR_LOCATION (taskloop, gfc_get_location (&code->loc));
      TREE_TYPE (taskloop) = void_type_node;
      OMP_FOR_BODY (taskloop) = stmt;
      OMP_FOR_CLAUSES (taskloop) = omp_clauses;
      stmt = taskloop;
    }
  gfc_add_expr_to_block (&block, stmt);
  gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_master_masked_taskloop (gfc_code *code, gfc_exec_op op)
{
  gfc_omp_clauses clausesa[GFC_OMP_SPLIT_NUM];
  stmtblock_t block;
  tree stmt;

  if (op != EXEC_OMP_MASTER_TASKLOOP_SIMD
      && code->op != EXEC_OMP_MASTER_TASKLOOP)
    gfc_split_omp_clauses (code, clausesa);

  pushlevel ();
  if (op == EXEC_OMP_MASKED_TASKLOOP_SIMD
      || op == EXEC_OMP_MASTER_TASKLOOP_SIMD)
    stmt = gfc_trans_omp_taskloop (code, EXEC_OMP_TASKLOOP_SIMD);
  else
    {
      gcc_assert (op == EXEC_OMP_MASKED_TASKLOOP
		  || op == EXEC_OMP_MASTER_TASKLOOP);
      stmt = gfc_trans_omp_do (code, EXEC_OMP_TASKLOOP, NULL,
			       code->op != EXEC_OMP_MASTER_TASKLOOP
			       ? &clausesa[GFC_OMP_SPLIT_TASKLOOP]
			       : code->ext.omp_clauses, NULL);
    }
  if (TREE_CODE (stmt) != BIND_EXPR)
    stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  else
    poplevel (0, 0);
  gfc_start_block (&block);
  if (op == EXEC_OMP_MASKED_TASKLOOP || op == EXEC_OMP_MASKED_TASKLOOP_SIMD)
    {
      tree clauses = gfc_trans_omp_clauses (&block,
					    &clausesa[GFC_OMP_SPLIT_MASKED],
					    code->loc);
      tree msk = make_node (OMP_MASKED);
      SET_EXPR_LOCATION (msk, gfc_get_location (&code->loc));
      TREE_TYPE (msk) = void_type_node;
      OMP_MASKED_BODY (msk) = stmt;
      OMP_MASKED_CLAUSES (msk) = clauses;
      OMP_MASKED_COMBINED (msk) = 1;
      gfc_add_expr_to_block (&block, msk);
    }
  else
    {
      gcc_assert (op == EXEC_OMP_MASTER_TASKLOOP
		  || op == EXEC_OMP_MASTER_TASKLOOP_SIMD);
      stmt = build1_v (OMP_MASTER, stmt);
      gfc_add_expr_to_block (&block, stmt);
    }
  if (op != EXEC_OMP_MASTER_TASKLOOP_SIMD
      && code->op != EXEC_OMP_MASTER_TASKLOOP)
    gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_parallel_master_masked (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, omp_clauses;
  gfc_omp_clauses clausesa[GFC_OMP_SPLIT_NUM];
  bool parallel_combined = false;

  if (code->op != EXEC_OMP_PARALLEL_MASTER)
    gfc_split_omp_clauses (code, clausesa);

  gfc_start_block (&block);
  omp_clauses = gfc_trans_omp_clauses (&block,
				       code->op == EXEC_OMP_PARALLEL_MASTER
				       ? code->ext.omp_clauses
				       : &clausesa[GFC_OMP_SPLIT_PARALLEL],
				       code->loc);
  pushlevel ();
  if (code->op == EXEC_OMP_PARALLEL_MASTER)
    stmt = gfc_trans_omp_master (code);
  else if (code->op == EXEC_OMP_PARALLEL_MASKED)
    stmt = gfc_trans_omp_masked (code, &clausesa[GFC_OMP_SPLIT_MASKED]);
  else
    {
      gfc_exec_op op;
      switch (code->op)
	{
	case EXEC_OMP_PARALLEL_MASKED_TASKLOOP:
	  op = EXEC_OMP_MASKED_TASKLOOP;
	  break;
	case EXEC_OMP_PARALLEL_MASKED_TASKLOOP_SIMD:
	  op = EXEC_OMP_MASKED_TASKLOOP_SIMD;
	  break;
	case EXEC_OMP_PARALLEL_MASTER_TASKLOOP:
	  op = EXEC_OMP_MASTER_TASKLOOP;
	  break;
	case EXEC_OMP_PARALLEL_MASTER_TASKLOOP_SIMD:
	  op = EXEC_OMP_MASTER_TASKLOOP_SIMD;
	  break;
	default:
	  gcc_unreachable ();
	}
      stmt = gfc_trans_omp_master_masked_taskloop (code, op);
      parallel_combined = true;
    }
  if (TREE_CODE (stmt) != BIND_EXPR)
    stmt = build3_v (BIND_EXPR, NULL, stmt, poplevel (1, 0));
  else
    poplevel (0, 0);
  stmt = build2_loc (gfc_get_location (&code->loc), OMP_PARALLEL,
		     void_type_node, stmt, omp_clauses);
  /* masked does have just filter clause, but during gimplification
     isn't represented by a gimplification omp context, so for
       !$omp parallel masked don't set OMP_PARALLEL_COMBINED,
     so that
       !$omp parallel masked
       !$omp taskloop simd lastprivate (x)
     isn't confused with
       !$omp parallel masked taskloop simd lastprivate (x)  */
  if (parallel_combined)
    OMP_PARALLEL_COMBINED (stmt) = 1;
  gfc_add_expr_to_block (&block, stmt);
  if (code->op != EXEC_OMP_PARALLEL_MASTER)
    gfc_free_split_omp_clauses (code, clausesa);
  return gfc_finish_block (&block);
}

/* The TARGET DATA construct whose body is being translated and, through
   OUTER, those around it.  Written by gfc_trans_omp_target_data.  */

struct omp_target_data
{
  gfc_code *code;
  omp_target_data *outer;
};

static omp_target_data *current_target_data;

static tree
gfc_trans_omp_target_data (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, omp_clauses;

  gfc_start_block (&block);
  gfc_omp_clauses *target_data_clauses = code->ext.omp_clauses;
  if (gfc_omp_instantiate_mappers (code, target_data_clauses, OMP_LIST_MAP))
    {
      omp_clauses = gfc_trans_omp_clauses (&block, target_data_clauses,
					   code->loc);
      omp_target_data data = { code, current_target_data };
      current_target_data = &data;
      stmt = gfc_trans_omp_code (code->block->next, true);
      current_target_data = data.outer;
      stmt = build2_loc (gfc_get_location (&code->loc), OMP_TARGET_DATA,
			 void_type_node, stmt, omp_clauses);
    }
  else
    stmt = error_mark_node;
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_target_enter_data (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, omp_clauses;

  gfc_start_block (&block);
  gfc_omp_clauses *target_enter_data_clauses = code->ext.omp_clauses;
  if (gfc_omp_instantiate_mappers (code, target_enter_data_clauses,
				   OMP_LIST_MAP))
    {
      omp_clauses = gfc_trans_omp_clauses (&block, target_enter_data_clauses,
					   code->loc);
      stmt = build1_loc (input_location, OMP_TARGET_ENTER_DATA, void_type_node,
			 omp_clauses);
    }
  else
    stmt = error_mark_node;
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_target_exit_data (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, omp_clauses;

  gfc_start_block (&block);
  gfc_omp_clauses *target_exit_data_clauses = code->ext.omp_clauses;
  if (gfc_omp_instantiate_mappers (code, target_exit_data_clauses,
				   OMP_LIST_MAP))
    {
      omp_clauses = gfc_trans_omp_clauses (&block, target_exit_data_clauses,
					   code->loc, GFC_ORT_OMP_EXIT_DATA);
      stmt = build1_loc (input_location, OMP_TARGET_EXIT_DATA, void_type_node,
			 omp_clauses);
    }
  else
    stmt = error_mark_node;
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_target_update (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, omp_clauses;

  gfc_start_block (&block);
  omp_clauses = gfc_trans_omp_clauses (&block, code->ext.omp_clauses,
				       code->loc);
  stmt = build1_loc (input_location, OMP_TARGET_UPDATE, void_type_node,
		     omp_clauses);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_openmp_interop (gfc_code *code, gfc_omp_clauses *clauses)
{
  stmtblock_t block;
  gfc_start_block (&block);
  tree omp_clauses = gfc_trans_omp_clauses (&block, clauses, code->loc);
  tree stmt = build1_loc (input_location, OMP_INTEROP, void_type_node,
			  omp_clauses);
  gfc_add_expr_to_block (&block, stmt);
  return gfc_finish_block (&block);
}

static tree
gfc_trans_omp_workshare (gfc_code *code, gfc_omp_clauses *clauses)
{
  tree res, tmp, stmt;
  stmtblock_t block, *pblock = NULL;
  stmtblock_t singleblock;
  int saved_ompws_flags;
  bool singleblock_in_progress = false;
  /* True if previous gfc_code in workshare construct is not workshared.  */
  bool prev_singleunit;
  location_t loc = gfc_get_location (&code->loc);

  code = code->block->next;

  pushlevel ();

  gfc_start_block (&block);
  pblock = &block;

  ompws_flags = OMPWS_WORKSHARE_FLAG;
  prev_singleunit = false;

  /* Translate statements one by one to trees until we reach
     the end of the workshare construct.  Adjacent gfc_codes that
     are a single unit of work are clustered and encapsulated in a
     single OMP_SINGLE construct.  */
  for (; code; code = code->next)
    {
      if (code->here != 0)
	{
	  res = gfc_trans_label_here (code);
	  gfc_add_expr_to_block (pblock, res);
	}

      /* No dependence analysis, use for clauses with wait.
	 If this is the last gfc_code, use default omp_clauses.  */
      if (code->next == NULL && clauses->nowait)
	ompws_flags |= OMPWS_NOWAIT;

      /* By default, every gfc_code is a single unit of work.  */
      ompws_flags |= OMPWS_CURR_SINGLEUNIT;
      ompws_flags &= ~(OMPWS_SCALARIZER_WS | OMPWS_SCALARIZER_BODY);

      switch (code->op)
	{
	case EXEC_NOP:
	  res = NULL_TREE;
	  break;

	case EXEC_ASSIGN:
	  res = gfc_trans_assign (code);
	  break;

	case EXEC_POINTER_ASSIGN:
	  res = gfc_trans_pointer_assign (code);
	  break;

	case EXEC_INIT_ASSIGN:
	  res = gfc_trans_init_assign (code);
	  break;

	case EXEC_FORALL:
	  res = gfc_trans_forall (code);
	  break;

	case EXEC_WHERE:
	  res = gfc_trans_where (code);
	  break;

	case EXEC_OMP_ATOMIC:
	  res = gfc_trans_omp_directive (code);
	  break;

	case EXEC_OMP_PARALLEL:
	case EXEC_OMP_PARALLEL_DO:
	case EXEC_OMP_PARALLEL_MASTER:
	case EXEC_OMP_PARALLEL_SECTIONS:
	case EXEC_OMP_PARALLEL_WORKSHARE:
	case EXEC_OMP_CRITICAL:
	  saved_ompws_flags = ompws_flags;
	  ompws_flags = 0;
	  res = gfc_trans_omp_directive (code);
	  ompws_flags = saved_ompws_flags;
	  break;

	case EXEC_BLOCK:
	  res = gfc_trans_block_construct (code);
	  break;

	default:
	  gfc_internal_error ("gfc_trans_omp_workshare(): Bad statement code");
	}

      input_location = gfc_get_location (&code->loc);

      if (res != NULL_TREE && ! IS_EMPTY_STMT (res))
	{
	  if (prev_singleunit)
	    {
	      if (ompws_flags & OMPWS_CURR_SINGLEUNIT)
		/* Add current gfc_code to single block.  */
		gfc_add_expr_to_block (&singleblock, res);
	      else
		{
		  /* Finish single block and add it to pblock.  */
		  tmp = gfc_finish_block (&singleblock);
		  tmp = build2_loc (loc, OMP_SINGLE,
				    void_type_node, tmp, NULL_TREE);
		  gfc_add_expr_to_block (pblock, tmp);
		  /* Add current gfc_code to pblock.  */
		  gfc_add_expr_to_block (pblock, res);
		  singleblock_in_progress = false;
		}
	    }
	  else
	    {
	      if (ompws_flags & OMPWS_CURR_SINGLEUNIT)
		{
		  /* Start single block.  */
		  gfc_init_block (&singleblock);
		  gfc_add_expr_to_block (&singleblock, res);
		  singleblock_in_progress = true;
		  loc = gfc_get_location (&code->loc);
		}
	      else
		/* Add the new statement to the block.  */
		gfc_add_expr_to_block (pblock, res);
	    }
	  prev_singleunit = (ompws_flags & OMPWS_CURR_SINGLEUNIT) != 0;
	}
    }

  /* Finish remaining SINGLE block, if we were in the middle of one.  */
  if (singleblock_in_progress)
    {
      /* Finish single block and add it to pblock.  */
      tmp = gfc_finish_block (&singleblock);
      tmp = build2_loc (loc, OMP_SINGLE, void_type_node, tmp,
			clauses->nowait
			? build_omp_clause (input_location, OMP_CLAUSE_NOWAIT)
			: NULL_TREE);
      gfc_add_expr_to_block (pblock, tmp);
    }

  stmt = gfc_finish_block (pblock);
  if (TREE_CODE (stmt) != BIND_EXPR)
    {
      if (!IS_EMPTY_STMT (stmt))
	{
	  tree bindblock = poplevel (1, 0);
	  stmt = build3_v (BIND_EXPR, NULL, stmt, bindblock);
	}
      else
	poplevel (0, 0);
    }
  else
    poplevel (0, 0);

  if (IS_EMPTY_STMT (stmt) && !clauses->nowait)
    stmt = gfc_trans_omp_barrier ();

  ompws_flags = 0;
  return stmt;
}

tree
gfc_trans_oacc_declare (gfc_code *code)
{
  stmtblock_t block;
  tree stmt, oacc_clauses;
  enum tree_code construct_code;

  construct_code = OACC_DATA;

  gfc_start_block (&block);

  oacc_clauses = gfc_trans_omp_clauses (&block, code->ext.oacc_declare->clauses,
					code->loc, GFC_ORT_ACC_DECLARE);
  stmt = gfc_trans_omp_code (code->block->next, true);
  stmt = build2_loc (input_location, construct_code, void_type_node, stmt,
		     oacc_clauses);
  gfc_add_expr_to_block (&block, stmt);

  return gfc_finish_block (&block);
}

tree
gfc_trans_oacc_directive (gfc_code *code)
{
  switch (code->op)
    {
    case EXEC_OACC_PARALLEL_LOOP:
    case EXEC_OACC_KERNELS_LOOP:
    case EXEC_OACC_SERIAL_LOOP:
      return gfc_trans_oacc_combined_directive (code);
    case EXEC_OACC_PARALLEL:
    case EXEC_OACC_KERNELS:
    case EXEC_OACC_SERIAL:
    case EXEC_OACC_DATA:
    case EXEC_OACC_HOST_DATA:
      return gfc_trans_oacc_construct (code);
    case EXEC_OACC_LOOP:
      return gfc_trans_omp_do (code, code->op, NULL, code->ext.omp_clauses,
			       NULL);
    case EXEC_OACC_UPDATE:
    case EXEC_OACC_CACHE:
    case EXEC_OACC_ENTER_DATA:
    case EXEC_OACC_EXIT_DATA:
    case EXEC_OACC_INIT:
    case EXEC_OACC_SHUTDOWN:
    case EXEC_OACC_SET:
      return gfc_trans_oacc_executable_directive (code);
    case EXEC_OACC_WAIT:
      return gfc_trans_oacc_wait_directive (code);
    case EXEC_OACC_ATOMIC:
      return gfc_trans_omp_atomic (code);
    case EXEC_OACC_DECLARE:
      return gfc_trans_oacc_declare (code);
    default:
      gcc_unreachable ();
    }
}

tree
gfc_trans_omp_directive (gfc_code *code)
{
  switch (code->op)
    {
    case EXEC_OMP_ALLOCATE:
    case EXEC_OMP_ALLOCATORS:
      return gfc_trans_omp_allocators (code);
    case EXEC_OMP_ASSUME:
      return gfc_trans_omp_assume (code);
    case EXEC_OMP_ATOMIC:
      return gfc_trans_omp_atomic (code);
    case EXEC_OMP_BARRIER:
      return gfc_trans_omp_barrier ();
    case EXEC_OMP_CANCEL:
      return gfc_trans_omp_cancel (code);
    case EXEC_OMP_CANCELLATION_POINT:
      return gfc_trans_omp_cancellation_point (code);
    case EXEC_OMP_CRITICAL:
      return gfc_trans_omp_critical (code);
    case EXEC_OMP_DEPOBJ:
      return gfc_trans_omp_depobj (code);
    case EXEC_OMP_DISTRIBUTE:
    case EXEC_OMP_DO:
    case EXEC_OMP_LOOP:
    case EXEC_OMP_SIMD:
    case EXEC_OMP_TASKLOOP:
    case EXEC_OMP_TILE:
    case EXEC_OMP_UNROLL:
      return gfc_trans_omp_do (code, code->op, NULL, code->ext.omp_clauses,
			       NULL);
    case EXEC_OMP_DISPATCH:
      return gfc_trans_omp_dispatch (code);
    case EXEC_OMP_DISTRIBUTE_PARALLEL_DO:
    case EXEC_OMP_DISTRIBUTE_PARALLEL_DO_SIMD:
    case EXEC_OMP_DISTRIBUTE_SIMD:
      return gfc_trans_omp_distribute (code, NULL);
    case EXEC_OMP_DO_SIMD:
      return gfc_trans_omp_do_simd (code, NULL, NULL, NULL_TREE);
    case EXEC_OMP_ERROR:
      return gfc_trans_omp_error (code);
    case EXEC_OMP_FLUSH:
      return gfc_trans_omp_flush (code);
    case EXEC_OMP_MASKED:
      return gfc_trans_omp_masked (code, NULL);
    case EXEC_OMP_MASTER:
      return gfc_trans_omp_master (code);
    case EXEC_OMP_MASKED_TASKLOOP:
    case EXEC_OMP_MASKED_TASKLOOP_SIMD:
    case EXEC_OMP_MASTER_TASKLOOP:
    case EXEC_OMP_MASTER_TASKLOOP_SIMD:
      return gfc_trans_omp_master_masked_taskloop (code, code->op);
    case EXEC_OMP_METADIRECTIVE:
      return gfc_trans_omp_metadirective (code);
    case EXEC_OMP_ORDERED:
      return gfc_trans_omp_ordered (code);
    case EXEC_OMP_PARALLEL:
      return gfc_trans_omp_parallel (code);
    case EXEC_OMP_PARALLEL_DO:
      return gfc_trans_omp_parallel_do (code, false, NULL, NULL);
    case EXEC_OMP_PARALLEL_LOOP:
      return gfc_trans_omp_parallel_do (code, true, NULL, NULL);
    case EXEC_OMP_PARALLEL_DO_SIMD:
      return gfc_trans_omp_parallel_do_simd (code, NULL, NULL);
    case EXEC_OMP_PARALLEL_MASKED:
    case EXEC_OMP_PARALLEL_MASKED_TASKLOOP:
    case EXEC_OMP_PARALLEL_MASKED_TASKLOOP_SIMD:
    case EXEC_OMP_PARALLEL_MASTER:
    case EXEC_OMP_PARALLEL_MASTER_TASKLOOP:
    case EXEC_OMP_PARALLEL_MASTER_TASKLOOP_SIMD:
      return gfc_trans_omp_parallel_master_masked (code);
    case EXEC_OMP_PARALLEL_SECTIONS:
      return gfc_trans_omp_parallel_sections (code);
    case EXEC_OMP_PARALLEL_WORKSHARE:
      return gfc_trans_omp_parallel_workshare (code);
    case EXEC_OMP_SCOPE:
      return gfc_trans_omp_scope (code);
    case EXEC_OMP_SECTIONS:
      return gfc_trans_omp_sections (code, code->ext.omp_clauses);
    case EXEC_OMP_SINGLE:
      return gfc_trans_omp_single (code, code->ext.omp_clauses);
    case EXEC_OMP_TARGET:
    case EXEC_OMP_TARGET_PARALLEL:
    case EXEC_OMP_TARGET_PARALLEL_DO:
    case EXEC_OMP_TARGET_PARALLEL_DO_SIMD:
    case EXEC_OMP_TARGET_PARALLEL_LOOP:
    case EXEC_OMP_TARGET_SIMD:
    case EXEC_OMP_TARGET_TEAMS:
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE:
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO:
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD:
    case EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_SIMD:
    case EXEC_OMP_TARGET_TEAMS_LOOP:
      return gfc_trans_omp_target (code);
    case EXEC_OMP_TARGET_DATA:
      return gfc_trans_omp_target_data (code);
    case EXEC_OMP_TARGET_ENTER_DATA:
      return gfc_trans_omp_target_enter_data (code);
    case EXEC_OMP_TARGET_EXIT_DATA:
      return gfc_trans_omp_target_exit_data (code);
    case EXEC_OMP_TARGET_UPDATE:
      return gfc_trans_omp_target_update (code);
    case EXEC_OMP_TASK:
      return gfc_trans_omp_task (code);
    case EXEC_OMP_TASKGROUP:
      return gfc_trans_omp_taskgroup (code);
    case EXEC_OMP_TASKLOOP_SIMD:
      return gfc_trans_omp_taskloop (code, code->op);
    case EXEC_OMP_TASKWAIT:
      return gfc_trans_omp_taskwait (code);
    case EXEC_OMP_TASKYIELD:
      return gfc_trans_omp_taskyield ();
    case EXEC_OMP_TEAMS:
    case EXEC_OMP_TEAMS_DISTRIBUTE:
    case EXEC_OMP_TEAMS_DISTRIBUTE_PARALLEL_DO:
    case EXEC_OMP_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD:
    case EXEC_OMP_TEAMS_DISTRIBUTE_SIMD:
    case EXEC_OMP_TEAMS_LOOP:
      return gfc_trans_omp_teams (code, NULL, NULL_TREE);
    case EXEC_OMP_WORKSHARE:
      return gfc_trans_omp_workshare (code, code->ext.omp_clauses);
    case EXEC_OMP_INTEROP:
      return gfc_trans_openmp_interop (code, code->ext.omp_clauses);
    default:
      gcc_unreachable ();
    }
}

void
gfc_trans_omp_declare_simd (gfc_namespace *ns)
{
  if (ns->entries)
    return;

  gfc_omp_declare_simd *ods;
  for (ods = ns->omp_declare_simd; ods; ods = ods->next)
    {
      tree c = gfc_trans_omp_clauses (NULL, ods->clauses, ods->where,
				      GFC_ORT_OMP_DECLARE_SIMD);
      tree fndecl = ns->proc_name->backend_decl;
      if (c != NULL_TREE)
	c = tree_cons (NULL_TREE, c, NULL_TREE);
      c = build_tree_list (get_identifier ("omp declare simd"), c);
      TREE_CHAIN (c) = DECL_ATTRIBUTES (fndecl);
      DECL_ATTRIBUTES (fndecl) = c;
    }
}

/* Translate the context selector list GFC_SELECTORS, using WHERE as the
   locus for error messages.  */

static tree
gfc_trans_omp_set_selector (gfc_omp_set_selector *gfc_selectors, locus where)
{
  tree set_selectors = NULL_TREE;
  gfc_omp_set_selector *oss;

  for (oss = gfc_selectors; oss; oss = oss->next)
    {
      tree selectors = NULL_TREE;
      gfc_omp_selector *os;
      enum omp_tss_code set = oss->code;
      gcc_assert (set != OMP_TRAIT_SET_INVALID);

      for (os = oss->trait_selectors; os; os = os->next)
	{
	  tree scoreval = NULL_TREE;
	  tree properties = NULL_TREE;
	  gfc_omp_trait_property *otp;
	  enum omp_ts_code sel = os->code;

	  /* Per the spec, "Implementations can ignore specified
	     selectors that are not those described in this section";
	     however, we  must record such selectors because they
	     cause match failures.  */
	  if (sel == OMP_TRAIT_INVALID)
	    {
	      selectors = make_trait_selector (sel, NULL_TREE, NULL_TREE,
					       selectors);
	      continue;
	    }

	  for (otp = os->properties; otp; otp = otp->next)
	    {
	      switch (otp->property_kind)
		{
		case OMP_TRAIT_PROPERTY_DEV_NUM_EXPR:
		case OMP_TRAIT_PROPERTY_BOOL_EXPR:
		  {
		    tree expr = NULL_TREE;
		    gfc_se se;
		    gfc_init_se (&se, NULL);
		    gfc_conv_expr (&se, otp->expr);
		    expr = se.expr;
		    properties = make_trait_property (NULL_TREE, expr,
						      properties);
		  }
		  break;
		case OMP_TRAIT_PROPERTY_ID:
		  properties
		    = make_trait_property (get_identifier (otp->name),
					   NULL_TREE, properties);
		  break;
		case OMP_TRAIT_PROPERTY_NAME_LIST:
		  {
		    tree prop = OMP_TP_NAMELIST_NODE;
		    tree value = NULL_TREE;
		    if (otp->is_name)
		      value = get_identifier (otp->name);
		    else
		      value = gfc_conv_constant_to_tree (otp->expr);

		    properties = make_trait_property (prop, value,
						      properties);
		  }
		  break;
		case OMP_TRAIT_PROPERTY_CLAUSE_LIST:
		  properties = gfc_trans_omp_clauses (NULL, otp->clauses,
						      where,
						      GFC_ORT_OMP_DECLARE_SIMD);
		  break;
		default:
		  gcc_unreachable ();
		}
	    }

	  if (os->score)
	    {
	      gfc_se se;
	      gfc_init_se (&se, NULL);
	      gfc_conv_expr (&se, os->score);
	      scoreval = se.expr;
	    }

	  selectors = make_trait_selector (sel, scoreval,
					   properties, selectors);
	}
      set_selectors = make_trait_set_selector (set, selectors, set_selectors);
    }
  return set_selectors;
}

/* If 'ns' points to a formal namespace in an interface, ns->parent == NULL;
   hence, parent_ns is used instead.  */

void
gfc_trans_omp_declare_variant (gfc_namespace *ns, gfc_namespace *parent_ns)
{
  tree base_fn_decl = ns->proc_name->backend_decl;
  gfc_namespace *search_ns = ns;
  gfc_omp_declare_variant *next;

  for (gfc_omp_declare_variant *odv = search_ns->omp_declare_variant;
       search_ns; odv = next)
    {
      /* Look in the parent namespace if there are no more directives in the
	 current namespace.  */
      if (!odv)
	{
	  if (!search_ns->parent && search_ns == ns)
	    search_ns = parent_ns;
	  else
	    search_ns = search_ns->parent;
	  if (search_ns)
	    next = search_ns->omp_declare_variant;
	  continue;
	}

      next = odv->next;

      if (odv->error_p)
	continue;

      /* Check directive the first time it is encountered.  */
      bool error_found = true;

      if (odv->checked_p)
	error_found = false;
      if (odv->base_proc_symtree == NULL)
	{
	  if (!search_ns->proc_name->attr.function
	      && !search_ns->proc_name->attr.subroutine)
	    gfc_error ("The base name for %<declare variant%> must be "
		       "specified at %L", &odv->where);
	  else
	    error_found = false;
	}
      else
	{
	  if (!search_ns->contained
	      && !odv->base_proc_symtree->n.sym->attr.use_assoc
	      && strcmp (odv->base_proc_symtree->name,
			 ns->proc_name->name))
	    gfc_error ("The base name at %L does not match the name of the "
		       "current procedure", &odv->where);
	  else if (odv->base_proc_symtree->n.sym->attr.entry)
	    gfc_error ("The base name at %L must not be an entry name",
			&odv->where);
	  else if (odv->base_proc_symtree->n.sym->attr.generic)
	    gfc_error ("The base name at %L must not be a generic name",
			&odv->where);
	  else if (odv->base_proc_symtree->n.sym->attr.proc_pointer)
	    gfc_error ("The base name at %L must not be a procedure pointer",
			&odv->where);
	  else if (odv->base_proc_symtree->n.sym->attr.implicit_type)
	    gfc_error ("The base procedure at %L must have an explicit "
			"interface", &odv->where);
	  else
	    error_found = false;
	}

      odv->checked_p = true;
      if (error_found)
	{
	  odv->error_p = true;
	  continue;
	}

      /* Ignore directives that do not apply to the current procedure.  */
      if ((odv->base_proc_symtree == NULL && search_ns != ns)
	  || (odv->base_proc_symtree != NULL
	      && !ns->proc_name->attr.use_assoc
	      && strcmp (odv->base_proc_symtree->name, ns->proc_name->name))
	  || (odv->base_proc_symtree != NULL
	      && ns->proc_name->attr.use_assoc
	      && strcmp (odv->base_proc_symtree->n.sym->name,
			 ns->proc_name->name)))
	continue;

      tree set_selectors = gfc_trans_omp_set_selector (odv->set_selectors,
						       odv->where);
      const char *variant_proc_name = odv->variant_proc_symtree->name;
      gfc_symbol *variant_proc_sym = odv->variant_proc_symtree->n.sym;
      if (variant_proc_sym == NULL || variant_proc_sym->attr.implicit_type)
	{
	  gfc_symtree *proc_st;
	  gfc_find_sym_tree (variant_proc_name, gfc_current_ns, 1, &proc_st);
	  variant_proc_sym = proc_st ? proc_st->n.sym : NULL;
	}
      if (variant_proc_sym == NULL)
	{
	  gfc_error ("Cannot find symbol %qs at %L", variant_proc_name,
						     &odv->where);
	  continue;
	}
      set_selectors = omp_check_context_selector
	(gfc_get_location (&odv->where), set_selectors,
	 OMP_CTX_DECLARE_VARIANT);
      if (set_selectors != error_mark_node)
	{
	  if (!variant_proc_sym->attr.implicit_type
	      && !variant_proc_sym->attr.subroutine
	      && !variant_proc_sym->attr.function)
	    {
	      gfc_error ("variant %qs at %L is not a function or subroutine",
			 variant_proc_name, &odv->where);
	      variant_proc_sym = NULL;
	    }
	  else if (variant_proc_sym == ns->proc_name)
	    {
	      gfc_error ("variant %qs at %L is the same as base function",
			 variant_proc_name, &odv->where);
	      variant_proc_sym = NULL;
	    }
	  else if (omp_get_context_selector (set_selectors,
					     OMP_TRAIT_SET_CONSTRUCT,
					     OMP_TRAIT_CONSTRUCT_SIMD)
		   == NULL_TREE)
	    {
	      char err[256];
	      gfc_formal_arglist *last_arg = NULL, *extra_arg = NULL;
	      int nappend_args = 0;
	      if (odv->append_args_list)
		{
		  gfc_formal_arglist *arg;
		  int nargs = 0;
		  for (arg = gfc_sym_get_dummy_args (ns->proc_name);
		       arg; arg = arg->next)
		    nargs++;

		  last_arg = gfc_sym_get_dummy_args (variant_proc_sym);
		  for (int i = 1 ; i < nargs && last_arg; i++)
		    last_arg = last_arg->next;
		  if (nargs == 0)
		    {
		      extra_arg = last_arg;
		      last_arg = NULL;
		      variant_proc_sym->formal = NULL;
		    }
		  else if (last_arg)
		    {
		      extra_arg = last_arg->next;
		      last_arg->next = NULL;
		    }
		  for (gfc_omp_namelist *n = odv->append_args_list; n != NULL;
		       n = n->next)
		    nappend_args++;
		}
	      if (!gfc_compare_interfaces (ns->proc_name, variant_proc_sym,
					   variant_proc_sym->name, 0, 1,
					   err, sizeof (err), NULL, NULL))
		{
		  gfc_error ("variant %qs and base %qs at %L have "
			     "incompatible types: %s",
			     variant_proc_name, ns->proc_name->name,
			     &odv->where, err);
		  if (nappend_args)
		    inform (gfc_get_location (&odv->append_args_list->where),
			    "%<append_args%> clause implies that %qs has %d "
			    "dummy arguments of integer type with "
			    "%<omp_interop_kind%> kind", variant_proc_name,
			    nappend_args);
		  variant_proc_sym = NULL;
		}
	      if (last_arg)
		last_arg->next = extra_arg;
	      else if (extra_arg)
		variant_proc_sym->formal = extra_arg;
	      locus *loc = (odv->append_args_list
			    ? &odv->append_args_list->where :  &odv->where);
	      int nextra_arg = 0;
	      for (; extra_arg; extra_arg = extra_arg->next)
		{
		  nextra_arg++;
		  if (!variant_proc_sym)
		    continue;
		  if (extra_arg->sym->ts.type != BT_INTEGER
		      || extra_arg->sym->ts.kind != gfc_index_integer_kind
		      || extra_arg->sym->attr.dimension
		      || extra_arg->sym->attr.codimension
		      || extra_arg->sym->attr.pointer
		      || extra_arg->sym->attr.allocatable
		      || extra_arg->sym->attr.proc_pointer)
		    {
		      gfc_error ("%qs at %L must be a nonpointer, "
				 "nonallocatable scalar integer dummy argument "
				 "of %<omp_interop_kind%> kind as it utilized "
				 "with the %<append_args%> clause at %L",
				 extra_arg->sym->name,
				 &extra_arg->sym->declared_at, loc);
		      variant_proc_sym = NULL;
		    }
		  if (extra_arg->sym->attr.optional)
		    {
		      gfc_error ("%qs at %L with OPTIONAL attribute "
				 "not support when utilized with the "
				 "%<append_args%> clause at %L",
				 extra_arg->sym->name,
				 &extra_arg->sym->declared_at, loc);
		      variant_proc_sym = NULL;
		    }
		}
	      if (variant_proc_sym && nappend_args != nextra_arg)
		{
		  gfc_error ("%qs at %L has %d but requires %d "
			     "%<omp_interop_kind%> kind dummy arguments as it "
			     "is utilized with the %<append_args%> clause at "
			     "%L", variant_proc_sym->name,
			     &variant_proc_sym->declared_at, nextra_arg,
			     nappend_args, loc);
		  variant_proc_sym = NULL;
		}
	    }
	  if ((odv->adjust_args_list != NULL || odv->append_args_list != NULL)
	      && omp_get_context_selector (set_selectors,
					   OMP_TRAIT_SET_CONSTRUCT,
					   OMP_TRAIT_CONSTRUCT_DISPATCH)
		   == NULL_TREE)
	    {
	      gfc_error ("the %qs clause can only be specified if "
			 "the %<dispatch%> selector of the construct "
			 "selector set appears in the %<match%> clause at %L",
			 odv->adjust_args_list ? "adjust_args" : "append_args",
			 &odv->where);
	      variant_proc_sym = NULL;
	    }
	  if (variant_proc_sym != NULL)
	    {
	      gfc_set_sym_referenced (variant_proc_sym);
	      tree construct
		= omp_get_context_selector_list (set_selectors,
						 OMP_TRAIT_SET_CONSTRUCT);
	      omp_mark_declare_variant (gfc_get_location (&odv->where),
					gfc_get_symbol_decl (variant_proc_sym),
					construct);
	      if (omp_context_selector_matches (set_selectors,
						NULL_TREE, false))
		{
		  tree need_device_ptr_list = NULL_TREE;
		  tree need_device_addr_list = NULL_TREE;
		  tree append_args_tree = NULL_TREE;
		  tree id = get_identifier ("omp declare variant base");
		  tree variant = gfc_get_symbol_decl (variant_proc_sym);
		  DECL_ATTRIBUTES (base_fn_decl)
		    = tree_cons (id, build_tree_list (variant, set_selectors),
				 DECL_ATTRIBUTES (base_fn_decl));
		  int arg_idx_offset = 0;
		  if (gfc_return_by_reference (ns->proc_name))
		    {
		      arg_idx_offset++;
		      if (ns->proc_name->ts.type == BT_CHARACTER)
			arg_idx_offset++;
		    }
		  int nargs = 0;
		  for (gfc_formal_arglist *arg
			= gfc_sym_get_dummy_args (ns->proc_name);
		       arg; arg = arg->next)
		    nargs++;
		  if (odv->append_args_list)
		    {
		      int append_arg_no = arg_idx_offset + nargs;
		      tree last_arg = NULL_TREE;
		      for (gfc_omp_namelist *n = odv->append_args_list;
			   n != NULL; n = n->next)
			{
			  tree pref = NULL_TREE;
			  if (n->u.init.len)
			    {
			      pref = build_string (n->u.init.len,
						   n->u2.init_interop);
			      TREE_TYPE (pref) = build_array_type_nelts (
						   unsigned_char_type_node,
						   n->u.init.len);
			    }
			  /* Save location, (target + target sync) and
			     prefer_type list in a tree list.  */
			  tree t = build_tree_list (n->u.init.target
						    ? boolean_true_node
						    : boolean_false_node,
						    n->u.init.targetsync
						    ? boolean_true_node
						    : boolean_false_node);
			  t = build1_loc (gfc_get_location (&n->where),
					  NOP_EXPR, void_type_node, t);
			  t = build_tree_list (t, pref);
			  if (append_args_tree)
			    {
			      TREE_CHAIN (last_arg) = t;
			      last_arg = t;
			    }
			  else
			    append_args_tree = last_arg = t;
			}
		      /* Store as 'purpose' = arg number to be used for inserting
			 and 'value' = list of interop items.  */
		      append_args_tree = build_tree_list (
					   build_int_cst (integer_type_node,
							  append_arg_no),
					   append_args_tree);
		    }
		  vec<gfc_symbol *> adjust_args_list = vNULL;
		  for (gfc_omp_namelist *arg_list = odv->adjust_args_list;
		       arg_list != NULL; arg_list = arg_list->next)
		    {
		      int from, to;
		      if (arg_list->expr == NULL || arg_list->sym)
			from = ((arg_list->u.adj_args.omp_num_args_minus
				 || arg_list->u.adj_args.omp_num_args_plus)
				? nargs : 1);
		      else
			{
			  if (arg_list->u.adj_args.omp_num_args_plus)
			    mpz_add_ui (arg_list->expr->value.integer,
					arg_list->expr->value.integer, nargs);
			  if (arg_list->u.adj_args.omp_num_args_minus)
			    mpz_ui_sub (arg_list->expr->value.integer, nargs,
					arg_list->expr->value.integer);
			  if (mpz_sgn (arg_list->expr->value.integer) <= 0)
			    {
			      gfc_warning (OPT_Wopenmp,
					   "Expected positive argument index "
					   "at %L", &arg_list->where);
			      from = 1;
			    }
			  else
			    from
			      = (mpz_fits_sint_p (arg_list->expr->value.integer)
				 ? mpz_get_si (arg_list->expr->value.integer)
				 : INT_MAX);
			  if (from > nargs)
			    gfc_warning (OPT_Wopenmp,
					 "Argument index at %L exceeds number "
					 "of arguments %d", &arg_list->where,
					 nargs);
			}
		      locus loc = arg_list->where;
		      if (!arg_list->u.adj_args.range_start)
			to = from;
		      else
			{
			  loc = gfc_get_location_range (&arg_list->where, 0,
							&arg_list->where, 0,
							&arg_list->next->where);
			  if (arg_list->next->expr == NULL)
			    to = nargs;
			  else
			    {
			      if (arg_list->next->u.adj_args.omp_num_args_plus)
				mpz_add_ui (arg_list->next->expr->value.integer,
					    arg_list->next->expr->value.integer,
					    nargs);
			      if (arg_list->next->u.adj_args.omp_num_args_minus)
				mpz_ui_sub (arg_list->next->expr->value.integer,
					    nargs,
					    arg_list->next->expr->value.integer);
			      if (mpz_sgn (arg_list->next->expr->value.integer)
				  <= 0)
				{
				  gfc_warning (OPT_Wopenmp,
					       "Expected positive argument "
					       "index at %L", &loc);
				  to = 0;
				}
			      else
				to = mpz_get_si (
				       arg_list->next->expr->value.integer);
			    }
			  if (from > to && to != 0)
			    gfc_warning (OPT_Wopenmp,
					 "Upper argument index smaller than "
					 "lower one at %L", &loc);
			  if (to > nargs)
			    to = nargs;
			  arg_list = arg_list->next;
			}
		      if (from > nargs)
			continue;
		      /* Change to zero based index.  */
		      from--; to--;
		      gfc_formal_arglist *arg = ns->proc_name->formal;
		      if (!arg_list->sym && to >= from)
			for (int idx = 0; idx < from; idx++)
			  arg = arg->next;
		      for (int idx = from; idx <= to; idx++)
			{
			  if (idx > from)
			    arg = arg->next;
			  if (arg_list->sym)
			    {
			      for (arg = ns->proc_name->formal, idx = 0;
				   arg != NULL; arg = arg->next, idx++)
				if (arg->sym == arg_list->sym)
				  break;
			      if (!arg || !arg_list->sym->attr.dummy)
				{
				  gfc_error ("List item %qs at %L, declared at "
					     "%L, is not a dummy argument",
					     arg_list->sym->name, &loc,
					     &arg_list->sym->declared_at);
				  continue;
				}
			    }
			  if (arg_list->u.adj_args.need_ptr
			      && (arg->sym->ts.f90_type != BT_VOID
				  || !arg->sym->ts.u.derived->ts.is_iso_c
				  || (arg->sym->ts.u.derived->intmod_sym_id
				      != ISOCBINDING_PTR)
				  || arg->sym->attr.dimension))
			    {
			      gfc_error ("Argument %qs at %L to list item in "
					 "%<need_device_ptr%> at %L must be a "
					 "scalar of TYPE(C_PTR)",
					 arg->sym->name,
					 &arg->sym->declared_at, &loc);
			      if (!arg->sym->attr.value)
				inform (gfc_get_location (&loc),
					"Consider using %<need_device_addr%> "
					"instead");
			      continue;
			    }
			  if (arg_list->u.adj_args.need_addr
			      && arg->sym->attr.value)
			    {
			      gfc_error ("Argument %qs at %L to list item in "
					 "%<need_device_addr%> at %L must not "
					 "have the VALUE attribute",
					 arg->sym->name,
					 &arg->sym->declared_at, &loc);
			      continue;
			    }
			  if (adjust_args_list.contains (arg->sym))
			    {
			      gfc_error ("%qs at %L is specified more than "
					 "once", arg->sym->name, &loc);
			      continue;
			    }
			  adjust_args_list.safe_push (arg->sym);

			  if (arg_list->u.adj_args.need_addr)
			    {
			      /* TODO: Has to to support OPTIONAL and array
				 descriptors; should check for CLASS, coarrays?
				 Reject "abc" and 123 as actual arguments (in
				 gimplify.cc or in the FE? Reject noncontiguous
				 actuals?  Cf. also PR C++/118859.
				 Also check array-valued type(c_ptr).  */
			      static bool warned = false;
			      if (!warned)
				sorry_at (gfc_get_location (&loc),
					  "%<need_device_addr%> not yet "
					  "supported");
			      warned = true;
			      continue;
			    }
			  if (arg_list->u.adj_args.need_ptr
			      || arg_list->u.adj_args.need_addr)
			    {
			      // Store 0-based argument index,
			      // as in gimplify_call_expr
			      tree t
				= build_tree_list (
				    NULL_TREE,
				    build_int_cst (integer_type_node,
						   idx + arg_idx_offset));
			      if (arg_list->u.adj_args.need_ptr)
				need_device_ptr_list
				  = chainon (need_device_ptr_list, t);
			      else
				need_device_addr_list
				  = chainon (need_device_addr_list, t);
			    }
			}
		    }
		  tree t = NULL_TREE;
		  if (need_device_ptr_list
		      || need_device_addr_list
		      || append_args_tree)
		    {
		      t = build_tree_list (need_device_ptr_list,
					   need_device_addr_list),
		      TREE_CHAIN (t) = append_args_tree;
		      DECL_ATTRIBUTES (variant) = tree_cons (
			get_identifier ("omp declare variant variant args"), t,
			DECL_ATTRIBUTES (variant));
		    }
		}
	    }
	}
    }
}

/* Add ptr for tracking as being allocated by GOMP_alloc. */

tree
gfc_omp_call_add_alloc (tree ptr)
{
  static tree fn = NULL_TREE;
  if (fn == NULL_TREE)
    {
      fn = build_function_type_list (void_type_node, ptr_type_node, NULL_TREE);
      tree att = build_tree_list (NULL_TREE, build_string (4, ". R "));
      att = tree_cons (get_identifier ("fn spec"), att, TYPE_ATTRIBUTES (fn));
      fn = build_type_attribute_variant (fn, att);
      fn = build_fn_decl ("GOMP_add_alloc", fn);
    }
  return build_call_expr_loc (input_location, fn, 1, ptr);
}

/* Generated function returns true when it was tracked via GOMP_add_alloc and
   removes it from the tracking.  As called just before GOMP_free or omp_realloc
   the pointer is or might become invalid, thus, it is always removed. */

tree
gfc_omp_call_is_alloc (tree ptr)
{
  static tree fn = NULL_TREE;
  if (fn == NULL_TREE)
    {
      fn = build_function_type_list (boolean_type_node, ptr_type_node,
				     NULL_TREE);
      tree att = build_tree_list (NULL_TREE, build_string (4, ". R "));
      att = tree_cons (get_identifier ("fn spec"), att, TYPE_ATTRIBUTES (fn));
      fn = build_type_attribute_variant (fn, att);
      fn = build_fn_decl ("GOMP_is_alloc", fn);
    }
  return build_call_expr_loc (input_location, fn, 1, ptr);
}

tree
gfc_trans_omp_metadirective (gfc_code *code)
{
  gfc_omp_variant *variant = code->ext.omp_variants;

  tree metadirective_tree = make_node (OMP_METADIRECTIVE);
  SET_EXPR_LOCATION (metadirective_tree, gfc_get_location (&code->loc));
  TREE_TYPE (metadirective_tree) = void_type_node;
  OMP_METADIRECTIVE_VARIANTS (metadirective_tree) = NULL_TREE;

  tree tree_body = NULL_TREE;

  while (variant)
    {
      tree ctx = gfc_trans_omp_set_selector (variant->selectors,
					     variant->where);
      ctx = omp_check_context_selector (gfc_get_location (&variant->where),
					ctx, OMP_CTX_METADIRECTIVE);
      if (ctx == error_mark_node)
	return error_mark_node;

      /* If the selector doesn't match, drop the whole variant.  */
      if (!omp_context_selector_matches (ctx, NULL_TREE, false))
	{
	  variant = variant->next;
	  continue;
	}

      gfc_code *next_code = variant->code->next;
      if (next_code && tree_body == NULL_TREE)
	tree_body = gfc_trans_code (next_code);

      if (next_code)
	variant->code->next = NULL;
      tree directive = gfc_trans_code (variant->code);
      if (next_code)
	variant->code->next = next_code;

      tree body = next_code ? tree_body : NULL_TREE;
      tree omp_variant = make_omp_metadirective_variant (ctx, directive, body);
      OMP_METADIRECTIVE_VARIANTS (metadirective_tree)
	= chainon (OMP_METADIRECTIVE_VARIANTS (metadirective_tree),
		   omp_variant);
      variant = variant->next;
    }

  /* TODO: Resolve the metadirective here if possible.   */

  return metadirective_tree;
}


/* Lowering of DO CONCURRENT to OpenMP loops (-fdo-concurrent-to-openmp).
   The front end synthesizes the gfc_code of an equivalent OpenMP construct
   and hands it to the translation of that construct.  */

/* Number of OpenMP and OpenACC constructs, other than TARGET DATA, around
   the code being translated, counting DO CONCURRENT constructs lowered to
   OpenMP.  Written by gfc_trans_code and gfc_trans_omp_do_concurrent.  */

int gfc_omp_construct_depth;


/* How the body of a DO CONCURRENT construct uses a variable of unspecified
   locality: whether it defines the whole variable, whether every
   iteration executes such a definition, and whether some reference is not
   preceded by one on every path from the start of the iteration.  */

struct dc_use
{
  bool defined;
  bool udef;
  bool ref_first;
};


/* Why a DO CONCURRENT construct keeps the serial lowering, or is not
   offloaded, for -Wdo-concurrent-to-openmp.  */

enum dc_why
{
  DC_WHY_NONE,
  DC_WHY_IO,
  DC_WHY_DIRECTIVE,
  DC_WHY_STATIC_LOCAL,
  DC_WHY_LABEL_ASSIGN,
  DC_WHY_UNTRACKED_DEF,
  DC_WHY_ELEMENTAL_DEF,
  DC_WHY_DYNAMIC_CALL,
  DC_WHY_SHARED_PART,
  DC_WHY_MASK,
  DC_WHY_REF_BEFORE_DEF,
  DC_WHY_NOT_PRIVATIZABLE,
  DC_WHY_DEVICE_CALL,
  DC_WHY_DEVICE_FINAL,
  DC_WHY_DEVICE_VAR,
  DC_WHY_DEVICE_TYPE,
  DC_WHY_DEVICE_REDUCE,
  DC_WHY_DEVICE_CONDITIONAL
};

struct dc_reason
{
  enum dc_why why;
  gfc_symbol *sym;
  gfc_typespec *ts;
  locus where;
};


/* Record WHY, about SYM at WHERE, in R unless R holds a reason already.  */

static void
dc_note (dc_reason *r, enum dc_why why, gfc_symbol *sym, locus *where)
{
  if (r->why != DC_WHY_NONE)
    return;
  r->why = why;
  r->sym = sym;
  r->ts = NULL;
  r->where = *where;
}


/* A definition of a part of variable SYM: designator E, of whose
   references those before END select the part.  */

struct dc_part
{
  gfc_symbol *sym;
  gfc_expr *e;
  gfc_ref *end;
};


/* Variable VAR, which a subscript of the part definition DEF
   references.  */

struct dc_part_var
{
  gfc_symbol *var;
  gfc_expr *def;
};


/* How the body uses a variable of which it defines parts.  SHARED_DEF
   defines a part that another iteration may also define.  PLAIN: such a
   definition is not an assignment whose value references the part.
   DEFINED: a definition precedes the code being walked.  REF_AFTER_DEF:
   a reference follows a definition.  UNSAFE_DEF: a definition is not an
   assignment statement outside loops.  FIXED: such a part does not
   depend on an index-name.  */

struct dc_part_use
{
  gfc_expr *shared_def;
  bool plain, defined, ref_after_def, unsafe_def, fixed;
};


/* A subscript EXPR of dimension DIM of reference REF of a designator,
   counted from the start of its references, that has a different value
   for each value of index-name ORIGIN.  */

struct dc_pin
{
  int ref, dim;
  gfc_expr *expr;
  gfc_symbol *origin;
};


/* State of the walk over the body of a DO CONCURRENT construct.  */

struct dc_scan
{
  gfc_code *dc;
  /* Index-names of DC, and scalar integer variables that every
     definition in the body sets to the same expression, which has a
     different value for each value of one index-name.  INDEX_ORIGIN
     maps each member to that index-name.  */
  hash_set<gfc_symbol *> index_syms;
  hash_map<gfc_symbol *, gfc_symbol *> index_origin;
  /* Candidates for INDEX_SYMS found by this walk with the expression
     that defines each, and variables that a definition sets otherwise.  */
  auto_vec<gfc_symbol *> index_defs;
  hash_map<gfc_symbol *, gfc_expr *> index_value;
  hash_set<gfc_symbol *> nonindex_defs;
  /* Scopes of BLOCK constructs inside DC.  */
  hash_set<gfc_namespace *> inner;
  /* Designators that the body defines without referencing them.  */
  hash_set<gfc_expr *> defs;
  /* Variables of which the body defines a part or the whole, and whether
     another name may reach what one definition defines.  */
  hash_set<gfc_symbol *> defined;
  bool alias_def;
  /* Uses of variables of unspecified locality, and the variables in the
     order of their first use.  */
  hash_map<gfc_symbol *, dc_use> uses;
  auto_vec<gfc_symbol *> order;
  /* Variables whose whole definition precedes the code being walked on
     every path from the start of the iteration, in the order added.  */
  hash_set<gfc_symbol *> dom;
  auto_vec<gfc_symbol *> dom_order;
  /* The length of DOM_ORDER at the start of the innermost block around
     the code being walked.  */
  unsigned body_mark;
  /* Whole variables that the statement being walked defines.  */
  auto_vec<gfc_symbol *> pending;
  /* Number of constructs around the code being walked whose body an
     iteration may skip or repeat.  */
  int cond_depth;
  /* A CYCLE of DC, a GOTO, an arithmetic IF or an EXIT from a construct
     other than a loop appears in the statement being walked, or before
     it; the statements after it may be skipped.  */
  bool branch_here, branched;
  /* Number of EXIT statements from constructs other than loops.  */
  int exits;
  /* The body defines a part of a variable that another iteration may
     also define.  */
  bool unindexed_def;
  /* The definitions of parts that each iteration selects for itself, the
     variable that may share storage with another of which the body
     defines such parts, and the variables that the subscripts selecting
     them reference, which the body must not define.  */
  auto_vec<dc_part> part_owns;
  gfc_symbol *alias_part;
  auto_vec<dc_part_var> part_vars;
  /* Uses of the variables of which the body defines parts, in the order
     of their first definition, and those that the statement being walked
     defines.  */
  hash_map<gfc_symbol *, dc_part_use> part_uses;
  auto_vec<gfc_symbol *> part_order;
  auto_vec<gfc_symbol *> part_pending;
  /* Number of loops around the code being walked, and whether a label
     precedes it.  */
  int loop_depth;
  bool label_seen;
  /* The value of the assignment statement being walked.  */
  gfc_expr *assign_value;
  /* Scalars of which the body defines parts.  */
  hash_set<gfc_symbol *> part_def_seen;
  auto_vec<gfc_symbol *> part_defs;
  /* The variables that associate names in the body stand for, and
     whether the body references a Cray pointee, which may share storage
     with any variable.  */
  hash_set<gfc_symbol *> assoc_bases;
  bool cray_ref;
  /* The body references a variable that offloading does not support.  */
  bool device_bad;
  /* The first reason found to keep the construct serial, and to keep it
     on the host.  */
  dc_reason host_why, device_why;
  /* The body references a procedure other than an intrinsic one, one
     that can see the variables of the procedure containing DC, and one
     other than an intrinsic or declare target procedure.  Finalization
     sets CALLS and HOST_CALLS.  */
  bool calls, internal_calls, host_calls;
  bool ok;
};


static int
dc_ignore_expr (gfc_expr **, int *, void *)
{
  return 0;
}


/* State of a walk that collects the variables of an expression.  */

struct dc_invariant_walk
{
  dc_scan *scan;
  auto_vec<gfc_symbol *, 4> vars;
};


static int
dc_variant_ref (gfc_expr **ep, int *, void *data)
{
  dc_invariant_walk *w = (dc_invariant_walk *) data;
  gfc_expr *e = *ep;

  if ((e->expr_type == EXPR_FUNCTION && !e->value.function.isym)
      || e->expr_type == EXPR_COMPCALL || e->expr_type == EXPR_PPC)
    return 1;
  if (e->expr_type == EXPR_VARIABLE)
    {
      if (w->scan->index_syms.contains (e->symtree->n.sym))
	return 1;
      w->vars.safe_push (e->symtree->n.sym);
    }
  return 0;
}


/* True if E has the same value in every iteration, provided that the
   body does not define the variables it references, which are then
   appended to VARS if that is not NULL.  */

static bool
dc_invariant_expr (dc_scan *scan, gfc_expr *e, vec<gfc_symbol *> *vars)
{
  dc_invariant_walk w;
  w.scan = scan;
  if (gfc_expr_walker (&e, dc_variant_ref, &w) != 0)
    return false;
  if (vars)
    vars->safe_splice (w.vars);
  return true;
}


static bool
dc_nonzero_constant (gfc_expr *e)
{
  e = gfc_discard_nops (e);
  return (e->expr_type == EXPR_CONSTANT && e->ts.type == BT_INTEGER
	  && mpz_sgn (e->value.integer) != 0);
}


/* The index-name for each value of which integer expression E has a
   different value, or NULL: E is a member of INDEX_SYMS, possibly
   negated, plus or minus an expression that is the same in every
   iteration, or times a nonzero constant.  Append the variables of those
   other operands to VARS if it is not NULL.  */

static gfc_symbol *
dc_distinct_index (dc_scan *scan, gfc_expr *e, vec<gfc_symbol *> *vars)
{
  e = gfc_discard_nops (e);
  if (e == NULL || e->ts.type != BT_INTEGER)
    return NULL;

  if (e->expr_type == EXPR_VARIABLE)
    {
      gfc_symbol **origin
	= e->ref ? NULL : scan->index_origin.get (e->symtree->n.sym);
      return origin ? *origin : NULL;
    }

  if (e->expr_type != EXPR_OP)
    return NULL;

  gfc_expr *op1 = e->value.op.op1, *op2 = e->value.op.op2;
  gfc_symbol *origin;
  switch (e->value.op.op)
    {
    case INTRINSIC_UMINUS:
      return dc_distinct_index (scan, op1, vars);

    case INTRINSIC_PLUS:
    case INTRINSIC_MINUS:
      for (int k = 0; k < 2; k++)
	{
	  auto_vec<gfc_symbol *, 4> v;
	  if ((origin = dc_distinct_index (scan, k ? op2 : op1, &v))
	      && dc_invariant_expr (scan, k ? op1 : op2, &v))
	    {
	      if (vars)
		vars->safe_splice (v);
	      return origin;
	    }
	}
      return NULL;

    case INTRINSIC_TIMES:
      if (dc_nonzero_constant (op2))
	return dc_distinct_index (scan, op1, vars);
      if (dc_nonzero_constant (op1))
	return dc_distinct_index (scan, op2, vars);
      return NULL;

    default:
      return NULL;
    }
}


/* Append to PINS the subscripts of designator E, in references before
   END, that select a single element with a different index for each
   value of an index-name, and to VARS the variables they reference.  */

static void
dc_designator_pins (dc_scan *scan, gfc_expr *e, gfc_ref *end,
		    vec<dc_pin> *pins, vec<gfc_symbol *> *vars)
{
  int n = 0;
  for (gfc_ref *r = e->ref; r != end; r = r->next, n++)
    if (r->type == REF_ARRAY
	&& (r->u.ar.type == AR_ELEMENT || r->u.ar.type == AR_SECTION))
      for (int d = 0; d < r->u.ar.dimen; d++)
	{
	  gfc_expr *s = r->u.ar.start[d];
	  if (r->u.ar.type == AR_SECTION
	      && r->u.ar.dimen_type[d] != DIMEN_ELEMENT
	      && (r->u.ar.dimen_type[d] != DIMEN_RANGE
		  || !s || !r->u.ar.end[d]
		  || gfc_dep_compare_expr (s, r->u.ar.end[d]) != 0))
	    continue;
	  if (gfc_symbol *origin = dc_distinct_index (scan, s, vars))
	    pins->safe_push ({n, d, s, origin});
	}
    else if (r->type == REF_SUBSTRING && r->u.ss.start && r->u.ss.end
	     && gfc_dep_compare_expr (r->u.ss.start, r->u.ss.end) == 0)
      {
	if (gfc_symbol *origin = dc_distinct_index (scan, r->u.ss.start,
						    vars))
	  pins->safe_push ({n, 0, r->u.ss.start, origin});
      }
}


static int
dc_index_ref (gfc_expr **e, int *, void *data)
{
  dc_scan *scan = (dc_scan *) data;

  return ((*e)->expr_type == EXPR_VARIABLE
	  && scan->index_syms.contains ((*e)->symtree->n.sym));
}


/* True if a subscript or substring bound of designator E references a
   member of INDEX_SYMS.  */

static bool
dc_index_dependent (dc_scan *scan, gfc_expr *e)
{
  for (gfc_ref *r = e->ref; r; r = r->next)
    if (r->type == REF_ARRAY)
      {
	for (int i = 0; i < r->u.ar.dimen; i++)
	  for (gfc_expr *x : { r->u.ar.start[i], r->u.ar.end[i],
			       r->u.ar.stride[i] })
	    if (x && gfc_expr_walker (&x, dc_index_ref, scan))
	      return true;
      }
    else if (r->type == REF_SUBSTRING)
      for (gfc_expr *x : { r->u.ss.start, r->u.ss.end })
	if (x && gfc_expr_walker (&x, dc_index_ref, scan))
	  return true;

  return false;
}


/* True if evaluating E references the value of designator TARGET: E is
   TARGET, or an operand of E or an argument of an elemental intrinsic
   function in E references it.  */

static bool
dc_value_refs (gfc_expr *e, gfc_expr *target)
{
  if (e == NULL)
    return false;
  switch (e->expr_type)
    {
    case EXPR_VARIABLE:
      return gfc_dep_compare_expr (e, target) == 0;
    case EXPR_OP:
      return (dc_value_refs (e->value.op.op1, target)
	      || dc_value_refs (e->value.op.op2, target));
    case EXPR_FUNCTION:
      if (e->value.function.isym && e->value.function.isym->elemental)
	for (gfc_actual_arglist *a = e->value.function.actual; a; a = a->next)
	  if (dc_value_refs (a->expr, target))
	    return true;
      return false;
    default:
      return false;
    }
}


/* True if designator E denotes a whole variable.  */

static bool
dc_whole_designator (gfc_expr *e)
{
  return (e->ref == NULL
	  || (e->ref->next == NULL && e->ref->type == REF_ARRAY
	      && e->ref->u.ar.type == AR_FULL));
}


/* The variable that SYM stands for if it is an associate name of one,
   or SYM.  */

static gfc_symbol *
dc_assoc_base (gfc_symbol *sym)
{
  while (sym->assoc && sym->assoc->target
	 && sym->assoc->target->expr_type == EXPR_VARIABLE)
    sym = sym->assoc->target->symtree->n.sym;
  return sym;
}


/* True if SYM is not an associate name, or is one of the whole variable
   that dc_assoc_base gives, whose bounds it then has.  */

static bool
dc_whole_assoc (gfc_symbol *sym)
{
  while (sym->assoc && sym->assoc->target
	 && sym->assoc->target->expr_type == EXPR_VARIABLE)
    {
      if (!dc_whole_designator (sym->assoc->target))
	return false;
      sym = sym->assoc->target->symtree->n.sym;
    }
  return true;
}


/* True if another name in the body may reach the storage of variable SYM
   that designator E selects.  */

static bool
dc_may_alias (gfc_symbol *sym, gfc_expr *e)
{
  symbol_attribute attr = gfc_expr_attr (e);
  return (sym->attr.pointer || sym->attr.target || attr.pointer
	  || attr.target || sym->attr.in_equivalence
	  || sym->attr.cray_pointee);
}


/* True if no name other than SYM, of which designator E defines a part,
   reaches the storage that E selects, also in a procedure that the body
   calls.  */

static bool
dc_unaliased_local (gfc_symbol *sym, gfc_expr *e)
{
  return !(dc_may_alias (sym, e) || sym->attr.in_common
	   || sym->attr.use_assoc || sym->attr.used_in_submodule
	   || sym->module);
}


/* True if, for each index-name, PINS and OTHER, the subscripts of two
   designators of a variable, have one at the same position that is the
   same expression.  Then the parts that they select in different
   iterations differ.  */

static bool
dc_common_pins (dc_scan *scan, vec<dc_pin> &pins, vec<dc_pin> &other)
{
  for (gfc_forall_iterator *fa = scan->dc->ext.concur.forall_iterator;
       fa; fa = fa->next)
    {
      bool common = false;
      for (dc_pin &p : pins)
	for (dc_pin &q : other)
	  common |= (p.origin == fa->var->symtree->n.sym
		     && q.origin == p.origin && p.ref == q.ref
		     && p.dim == q.dim
		     && gfc_dep_compare_expr (p.expr, q.expr) == 0);
      if (!common)
	return false;
    }
  return true;
}


/* True if designator E, in its references before END, selects a part of
   its variable that no other iteration defines: an element for each
   index-name, which the other definitions of parts of the variable
   select at the same positions.  Only one variable that may share
   storage with another may have such parts defined.  */

static bool
dc_own_part (dc_scan *scan, gfc_expr *e, gfc_ref *end)
{
  auto_vec<dc_pin, 4> pins;
  auto_vec<gfc_symbol *, 4> vars;
  dc_designator_pins (scan, e, end, &pins, &vars);
  if (!dc_common_pins (scan, pins, pins))
    return false;

  gfc_symbol *sym = e->symtree->n.sym;
  gfc_symbol *base = dc_assoc_base (sym);
  for (dc_part &p : scan->part_owns)
    if (dc_assoc_base (p.sym) == base)
      {
	/* Subscripts through two names select the same parts only if both
	   have the bounds of the variable.  */
	if (p.sym != sym && (!dc_whole_assoc (p.sym) || !dc_whole_assoc (sym)))
	  return false;
	auto_vec<dc_pin, 4> other;
	dc_designator_pins (scan, p.e, p.end, &other, NULL);
	if (!dc_common_pins (scan, pins, other))
	  return false;
      }

  if (dc_may_alias (base, e))
    {
      if (scan->alias_part && scan->alias_part != base)
	return false;
      scan->alias_part = base;
    }

  for (gfc_symbol *var : vars)
    scan->part_vars.safe_push ({var, e});
  scan->part_owns.safe_push ({sym, e, end});
  return true;
}


/* True if SYM appears in the locality spec of type TYPE of the
   construct.  */

static bool
dc_in_locality (dc_scan *scan, gfc_symbol *sym, int type)
{
  for (gfc_expr_list *el = scan->dc->ext.concur.locality[type];
       el; el = el->next)
    if (el->expr->expr_type == EXPR_VARIABLE
	&& el->expr->symtree->n.sym == sym)
      return true;

  return false;
}


/* True if the scoping or a locality spec of the construct decides the
   locality of SYM.  */

static bool
dc_locality_known (dc_scan *scan, gfc_symbol *sym)
{
  for (gfc_forall_iterator *fa = scan->dc->ext.concur.forall_iterator;
       fa; fa = fa->next)
    if (fa->var->symtree->n.sym == sym)
      return true;

  if (scan->inner.contains (sym->ns) && sym->attr.save == SAVE_NONE)
    return true;

  for (int i = 0; i < LOCALITY_NUM; i++)
    if (dc_in_locality (scan, sym, i))
      return true;

  return false;
}


/* True if a variable declared in the scope NS of a BLOCK construct, whose
   symtree ST is, has static storage: one with the SAVE attribute, given
   explicitly or by a DATA statement, or one that gfc_finish_var_decl
   keeps off the stack under -fmax-stack-var-size or -fno-automatic.  */

static bool
dc_static_local (gfc_namespace *ns, gfc_symtree *st)
{
  if (!st)
    return false;

  gfc_symbol *sym = st->n.sym;
  if (sym->ns == ns
      && sym->attr.flavor == FL_VARIABLE
      && (sym->attr.save != SAVE_NONE || sym->attr.data
	  || (flag_max_stack_var_size >= 0 && !sym->attr.automatic
	      && !gfc_locals_stay_automatic (ns))))
    return true;

  return dc_static_local (ns, st->left) || dc_static_local (ns, st->right);
}


/* True if SYM, referenced as a variable, is the result variable of a
   function that contains the construct.  */

static bool
dc_result_var (gfc_symbol *sym)
{
  if (!sym->attr.function || sym->result != sym)
    return false;

  for (gfc_namespace *ns = gfc_current_ns; ns; ns = ns->parent)
    {
      if (ns->proc_name == sym)
	return true;
      for (gfc_entry_list *el = ns->entries; el; el = el->next)
	if (el->sym == sym)
	  return true;
    }

  return false;
}


/* The use record of SYM.  */

static dc_use &
dc_use_of (dc_scan *scan, gfc_symbol *sym)
{
  bool existed;
  dc_use &use = scan->uses.get_or_insert (sym, &existed);

  if (!existed)
    {
      use.defined = use.udef = use.ref_first = false;
      scan->order.safe_push (sym);
    }

  return use;
}


/* How a definition of a designator relates to its old value.  */

enum dc_def_kind
{
  /* An assignment statement.  */
  DC_DEF_ASSIGN,
  /* Another definition, such as an INTENT(OUT) actual argument.  */
  DC_DEF,
  /* An INTENT(INOUT) actual argument, which also references the value.  */
  DC_DEF_REF,
  /* An allocation, a pointer assignment or an associate-name, whose
     effect on a whole variable is not tracked.  */
  DC_DEF_UNTRACKED
};


/* Record that the body defines designator E.  */

static void
dc_scan_def (dc_scan *scan, gfc_expr *e, enum dc_def_kind kind)
{
  if (e == NULL || e->expr_type != EXPR_VARIABLE)
    return;

  gfc_symbol *sym = e->symtree->n.sym;

  /* A procedure actual argument; it is defined only if it is a procedure
     pointer.  */
  if (sym->attr.flavor == FL_PROCEDURE && !dc_result_var (sym))
    {
      if (sym->attr.proc_pointer)
	{
	  scan->ok = false;
	  dc_note (&scan->host_why, DC_WHY_UNTRACKED_DEF, sym, &e->where);
	}
      return;
    }

  gfc_symbol *base = dc_assoc_base (sym);
  scan->defined.add (sym);
  scan->defined.add (base);
  if (dc_may_alias (base, e))
    scan->alias_def = true;
  if (kind != DC_DEF_REF)
    scan->defs.add (e);

  if (dc_locality_known (scan, sym))
    return;

  /* The array spec of an allocation and the bounds of a pointer
     assignment do not select a part: only the references before the
     allocated or associated component do.  */
  bool whole = dc_whole_designator (e);
  gfc_ref *spec = NULL;
  if (kind == DC_DEF_UNTRACKED && !whole)
    {
      whole = true;
      for (gfc_ref *r = e->ref; r; r = r->next)
	if (r->type == REF_COMPONENT)
	  {
	    whole = false;
	    spec = r;
	  }
    }

  if (!whole)
    {
      bool existed;
      dc_part_use &pu = scan->part_uses.get_or_insert (base, &existed);
      if (!existed)
	scan->part_order.safe_push (base);
      scan->part_pending.safe_push (base);
      if (kind != DC_DEF_ASSIGN || scan->loop_depth)
	pu.unsafe_def = true;
      /* A part that each iteration selects for itself is defined by that
	 iteration only; any other part may be shared between
	 iterations.  */
      if (!dc_own_part (scan, e, spec))
	{
	  if (!pu.shared_def)
	    pu.shared_def = e;
	  /* A part that no index-name selects is most often an accumulator
	     that lacks a REDUCE locality spec.  */
	  if (!dc_index_dependent (scan, e))
	    pu.fixed = true;
	  else if (kind != DC_DEF_ASSIGN
		   || !dc_value_refs (scan->assign_value, e))
	    pu.plain = true;
	}
      else if (e->rank == 0 && !base->attr.dimension
	       && !scan->part_def_seen.add (base))
	scan->part_defs.safe_push (base);
      return;
    }

  if (kind == DC_DEF_UNTRACKED)
    {
      scan->ok = false;
      dc_note (&scan->host_why, DC_WHY_UNTRACKED_DEF, sym, &e->where);
      return;
    }

  dc_use &use = dc_use_of (scan, sym);
  use.defined = true;
  if (kind == DC_DEF_REF && !scan->dom.contains (sym))
    use.ref_first = true;
  scan->pending.safe_push (sym);
}


/* Record that the body sets scalar integer variable E from VALUE, or from
   an unknown value if VALUE is NULL.  */

static void
dc_scan_index_def (dc_scan *scan, gfc_expr *e, gfc_expr *value)
{
  if (e->expr_type != EXPR_VARIABLE || !dc_whole_designator (e))
    return;

  gfc_symbol *sym = e->symtree->n.sym;

  /* A reference to a LOCAL_INIT variable may see its value from before
     the construct.  */
  if (sym->ts.type != BT_INTEGER || e->rank != 0 || !value
      || !dc_distinct_index (scan, value, NULL)
      || dc_in_locality (scan, sym, LOCALITY_LOCAL_INIT))
    {
      scan->nonindex_defs.add (sym);
      return;
    }

  bool existed;
  gfc_expr *&first = scan->index_value.get_or_insert (sym, &existed);
  if (!existed)
    {
      first = value;
      scan->index_defs.safe_push (sym);
    }
  else if (gfc_dep_compare_expr (first, value) != 0)
    scan->nonindex_defs.add (sym);
}


/* Record a reference at WHERE to procedure SYM, or to an unknown one if
   SYM is NULL.  */

static void
dc_scan_call (dc_scan *scan, gfc_symbol *sym, locus *where)
{
  if (sym == NULL
      || sym->attr.proc == PROC_INTERNAL
      || sym->attr.proc == PROC_ST_FUNCTION
      || sym->attr.dummy
      || sym->attr.proc_pointer)
    {
      scan->internal_calls = true;
      dc_note (&scan->device_why, DC_WHY_DEVICE_CALL, sym, where);
      /* It may reference the variables of the host.  */
      for (gfc_symbol *s : scan->part_order)
	{
	  dc_part_use *pu = scan->part_uses.get (s);
	  pu->ref_after_def |= pu->defined;
	}
    }
  else if (!sym->attr.intrinsic)
    {
      scan->calls = true;
      if (!sym->attr.omp_declare_target
	  || sym->attr.omp_device_type == OMP_DEVICE_TYPE_HOST)
	{
	  scan->host_calls = true;
	  dc_note (&scan->device_why, DC_WHY_DEVICE_CALL, sym, where);
	}
    }
}


/* Record the definitions made by the actual arguments of a call to the
   subroutine CODE.  */

static void
dc_scan_call_args (dc_scan *scan, gfc_code *code)
{
  gfc_actual_arglist *a = code->ext.actual;

  if (code->resolved_isym)
    {
      for (gfc_intrinsic_arg *f = code->resolved_isym->formal;
	   a && f; a = a->next, f = f->next)
	if (f->intent != INTENT_IN && a->expr)
	{
	  dc_scan_def (scan, a->expr,
		       f->intent == INTENT_OUT ? DC_DEF : DC_DEF_REF);
	  dc_scan_index_def (scan, a->expr, NULL);
	}
      return;
    }

  gfc_symbol *proc = code->resolved_sym ? code->resolved_sym
					: code->symtree->n.sym;
  dc_scan_call (scan, proc, &code->loc);

  gfc_formal_arglist *f = gfc_sym_get_dummy_args (proc);
  for (; a; a = a->next, f = f ? f->next : NULL)
    {
      enum sym_intent intent = f && f->sym ? f->sym->attr.intent
					   : INTENT_UNKNOWN;
      if (f && f->sym && f->sym->attr.value)
	intent = INTENT_IN;
      if (intent != INTENT_IN && a->expr)
	{
	  dc_scan_def (scan, a->expr,
		       intent == INTENT_OUT ? DC_DEF : DC_DEF_REF);
	  dc_scan_index_def (scan, a->expr, NULL);
	}
      /* lastprivate(conditional:) sees the clobber that
	 gfc_conv_procedure_call stores to an INTENT(OUT) actual argument,
	 but an elemental call gets none.  */
      if (intent == INTENT_OUT && proc->attr.elemental
	  && a->expr->expr_type == EXPR_VARIABLE && a->expr->rank == 0
	  && dc_whole_designator (a->expr)
	  && !dc_locality_known (scan, a->expr->symtree->n.sym))
	{
	  scan->ok = false;
	  dc_note (&scan->host_why, DC_WHY_ELEMENTAL_DEF,
		   a->expr->symtree->n.sym, &a->expr->where);
	}
    }
}


/* Walk the type parameter values LIST, which gfc_expr_walker does not
   visit, with FN.  */

static int
dc_walk_type_params (gfc_actual_arglist *list, walk_expr_fn_t fn, void *data)
{
  for (; list; list = list->next)
    if (gfc_expr_walker (&list->expr, fn, data))
      return 1;
  return 0;
}


/* Walk the array bounds, character lengths and type parameter values of
   the variables declared in the scope NS of a BLOCK construct, whose
   symtree ST is, with FN.  */

static int
dc_walk_block_specs (gfc_namespace *ns, gfc_symtree *st, walk_expr_fn_t fn,
		     void *data)
{
  if (!st)
    return 0;

  gfc_symbol *sym = st->n.sym;
  /* The selector of an associate name is part of the BLOCK statement.  */
  if (sym->ns == ns && sym->attr.flavor == FL_VARIABLE
      && !sym->attr.associate_var)
    {
      if (sym->as)
	for (int i = 0; i < sym->as->rank + sym->as->corank; i++)
	  if (gfc_expr_walker (&sym->as->lower[i], fn, data)
	      || gfc_expr_walker (&sym->as->upper[i], fn, data))
	    return 1;
      if (sym->ts.type == BT_CHARACTER && sym->ts.u.cl
	  && gfc_expr_walker (&sym->ts.u.cl->length, fn, data))
	return 1;
      if (dc_walk_type_params (sym->param_list, fn, data))
	return 1;
    }

  return (dc_walk_block_specs (ns, st->left, fn, data)
	  || dc_walk_block_specs (ns, st->right, fn, data));
}


/* True if finalizing or deallocating an object of type TS may call a
   final subroutine.  Unlike gfc_may_be_finalized, this includes the final
   subroutines of allocatable components.  SEEN holds the types already
   checked.  */

static bool
dc_may_finalize (gfc_typespec *ts, hash_set<gfc_symbol *> *seen)
{
  if (ts->type == BT_CLASS)
    return true;
  if (ts->type != BT_DERIVED || !ts->u.derived)
    return false;
  if (ts->u.derived->f2k_derived && ts->u.derived->f2k_derived->finalizers)
    return true;
  if (seen->add (ts->u.derived))
    return false;

  for (gfc_component *c = ts->u.derived->components; c; c = c->next)
    if (!c->attr.pointer && !c->attr.proc_pointer
	&& !(c->ts.type == BT_CLASS && CLASS_DATA (c)->attr.class_pointer)
	&& dc_may_finalize (&c->ts, seen))
      return true;
  return false;
}


/* The first variable declared in the scope NS of a BLOCK construct, whose
   symtree ST is, that may be finalized at the end of the construct, or
   NULL.  */

static gfc_symbol *
dc_finalized_local (gfc_namespace *ns, gfc_symtree *st)
{
  if (!st)
    return NULL;

  gfc_symbol *sym = st->n.sym;
  hash_set<gfc_symbol *> seen;
  if (sym->ns == ns && sym->attr.flavor == FL_VARIABLE
      && !sym->attr.associate_var && !sym->attr.pointer
      && !(sym->ts.type == BT_CLASS && CLASS_DATA (sym)->attr.class_pointer)
      && dc_may_finalize (&sym->ts, &seen))
    return sym;

  sym = dc_finalized_local (ns, st->left);
  return sym ? sym : dc_finalized_local (ns, st->right);
}


/* Record that the body may finalize an object at WHERE.  The compiler
   generates the procedure that calls the final subroutines, which has no
   declare target directive.  */

static void
dc_scan_final (dc_scan *scan, locus *where)
{
  scan->calls = scan->host_calls = true;
  dc_note (&scan->device_why, DC_WHY_DEVICE_FINAL, NULL, where);
}


static int dc_scan_expr (gfc_expr **, int *, void *);

static int
dc_scan_code (gfc_code **cp, int *, void *data)
{
  dc_scan *scan = (dc_scan *) data;
  gfc_code *c = *cp;

  /* Parallel execution would reorder I/O, and an OpenMP or OpenACC
     directive in the body could not nest in the synthesized construct.  */
  if (c->op >= EXEC_FIRST_IO_EXEC && c->op <= EXEC_LAST_IO_EXEC)
    {
      scan->ok = false;
      dc_note (&scan->host_why, DC_WHY_IO, NULL, &c->loc);
    }
  else if ((c->op >= EXEC_OACC_FIRST_OPENACC_EXEC
	    && c->op <= EXEC_OACC_LAST_OPENACC_EXEC)
	   || (c->op >= EXEC_OMP_FIRST_OPENMP_EXEC
	       && c->op <= EXEC_OMP_LAST_OPENMP_EXEC))
    {
      scan->ok = false;
      dc_note (&scan->host_why, DC_WHY_DIRECTIVE, NULL, &c->loc);
    }

  switch (c->op)
    {
    case EXEC_BLOCK:
      scan->inner.add (c->ext.block.ns);
      /* All iterations would share a static variable of the block.  */
      if (dc_static_local (c->ext.block.ns, c->ext.block.ns->sym_root))
	{
	  scan->ok = false;
	  dc_note (&scan->host_why, DC_WHY_STATIC_LOCAL, NULL, &c->loc);
	}
      dc_walk_block_specs (c->ext.block.ns, c->ext.block.ns->sym_root,
			   dc_scan_expr, scan);
      if (gfc_symbol *sym = dc_finalized_local (c->ext.block.ns,
						c->ext.block.ns->sym_root))
	dc_scan_final (scan, &sym->declared_at);
      for (gfc_association_list *a = c->ext.block.assoc; a; a = a->next)
	dc_scan_def (scan, a->target, DC_DEF_UNTRACKED);
      break;

    case EXEC_DO_CONCURRENT:
    case EXEC_FORALL:
      /* An index-name without a type-spec shares the symbol of a variable
	 outside the construct, but not its value.  */
      for (gfc_forall_iterator *fa = c->ext.concur.forall_iterator;
	   fa; fa = fa->next)
	dc_scan_index_def (scan, fa->var, NULL);
      break;

    case EXEC_ASSIGN:
      scan->assign_value = c->expr2;
      dc_scan_def (scan, c->expr1, DC_DEF_ASSIGN);
      scan->assign_value = NULL;
      dc_scan_index_def (scan, c->expr1, c->expr2);
      break;

    case EXEC_DO:
      /* The DO variable takes several values in one iteration.  */
      dc_scan_def (scan, c->ext.iterator->var, DC_DEF);
      dc_scan_index_def (scan, c->ext.iterator->var, NULL);
      break;

    case EXEC_CALL:
    case EXEC_ASSIGN_CALL:
      dc_scan_call_args (scan, c);
      break;

    case EXEC_POINTER_ASSIGN:
      dc_scan_def (scan, c->expr1, DC_DEF_UNTRACKED);
      break;

    case EXEC_ALLOCATE:
    case EXEC_DEALLOCATE:
      for (gfc_alloc *a = c->ext.alloc.list; a; a = a->next)
	dc_scan_def (scan, a->expr, DC_DEF_UNTRACKED);
      /* STAT= is always defined, ERRMSG= only on an error.  */
      if (c->expr1)
	{
	  dc_scan_def (scan, c->expr1, DC_DEF);
	  dc_scan_index_def (scan, c->expr1, NULL);
	}
      dc_scan_def (scan, c->expr2, DC_DEF_REF);
      break;

    case EXEC_COMPCALL:
    case EXEC_CALL_PPC:
      scan->ok = false;
      dc_note (&scan->host_why, DC_WHY_DYNAMIC_CALL, NULL, &c->loc);
      break;

    case EXEC_LABEL_ASSIGN:
      scan->ok = false;
      dc_note (&scan->host_why, DC_WHY_LABEL_ASSIGN, NULL, &c->loc);
      break;

    case EXEC_CYCLE:
      if (c->ext.which_construct == scan->dc)
	scan->branch_here = true;
      break;

    case EXEC_EXIT:
      if (c->ext.which_construct->op != EXEC_DO
	  && c->ext.which_construct->op != EXEC_DO_WHILE
	  && c->ext.which_construct->op != EXEC_DO_CONCURRENT)
	{
	  scan->branch_here = true;
	  scan->exits++;
	}
      break;

    case EXEC_GOTO:
    case EXEC_ARITHMETIC_IF:
      scan->branch_here = true;
      break;

    default:
      break;
    }

  return !scan->ok;
}


/* True if the implicit or explicit mapping of SYM to a device is known to
   work.  An assumed-size array cannot be mapped implicitly, nor can an
   assumed-rank one that may be associated with one, a variable that
   shares storage would get a copy of its own, a declare target one other
   than a link one, and a groupprivate one, has a copy on the device that
   a map does not reach, and the others would need a deep or
   pointer-attaching map.  */

static bool
dc_device_var_ok (gfc_symbol *sym)
{
  if ((sym->as && (sym->as->type == AS_ASSUMED_SIZE
		   || sym->as->type == AS_ASSUMED_RANK))
      || sym->attr.pointer || sym->attr.proc_pointer
      || sym->attr.cray_pointer || sym->attr.cray_pointee
      || sym->attr.codimension || sym->attr.threadprivate
      || sym->attr.in_common || sym->attr.in_equivalence
      || (sym->attr.omp_declare_target && sym->attr.flavor == FL_VARIABLE)
      || sym->attr.omp_declare_target_local || sym->attr.omp_groupprivate
      || sym->ts.type == BT_CLASS || sym->ts.type == BT_ASSUMED
      || (sym->ts.type == BT_CHARACTER && sym->ts.deferred))
    return false;

  if (sym->ts.type == BT_DERIVED
      && (sym->ts.u.derived->attr.alloc_comp
	  || sym->ts.u.derived->attr.pointer_comp
	  || sym->ts.u.derived->attr.proc_pointer_comp
	  || sym->ts.u.derived->attr.pdt_type))
    return false;

  return true;
}


/* The REAL or COMPLEX type wider than double precision that TS or one of
   its components has, or NULL.  amdgcn and nvptx support no wider
   floating-point mode.  */

static gfc_typespec *
dc_wide_float (gfc_typespec *ts)
{
  if (ts->type == BT_REAL || ts->type == BT_COMPLEX)
    return ts->kind > 8 ? ts : NULL;

  if (ts->type == BT_DERIVED || ts->type == BT_UNION)
    for (gfc_component *c = ts->u.derived->components; c; c = c->next)
      if (!c->attr.pointer && !c->attr.allocatable && !c->attr.proc_pointer)
	if (gfc_typespec *wide = dc_wide_float (&c->ts))
	  return wide;

  return NULL;
}


/* Record in R that type TS at WHERE is not supported on the device.  */

static void
dc_note_type (dc_reason *r, gfc_typespec *ts, locus *where)
{
  if (r->why != DC_WHY_NONE)
    return;
  dc_note (r, DC_WHY_DEVICE_TYPE, NULL, where);
  r->ts = ts;
}


static int
dc_scan_expr (gfc_expr **ep, int *, void *data)
{
  dc_scan *scan = (dc_scan *) data;
  gfc_expr *e = *ep;

  gfc_typespec *wide = dc_wide_float (&e->ts);
  if (!wide && e->expr_type == EXPR_VARIABLE)
    wide = dc_wide_float (&e->symtree->n.sym->ts);
  if (wide)
    {
      scan->device_bad = true;
      dc_note_type (&scan->device_why, wide, &e->where);
    }

  switch (e->expr_type)
    {
    case EXPR_FUNCTION:
      if (!e->value.function.isym)
	dc_scan_call (scan, e->value.function.esym
			    ? e->value.function.esym : e->symtree->n.sym,
		      &e->where);
      break;

    case EXPR_COMPCALL:
    case EXPR_PPC:
      dc_scan_call (scan, NULL, &e->where);
      break;

    case EXPR_VARIABLE:
      {
	gfc_symbol *sym = e->symtree->n.sym;
	/* A procedure actual argument may be called.  */
	if (sym->attr.flavor == FL_PROCEDURE && !dc_result_var (sym))
	  {
	    dc_scan_call (scan, sym, &e->where);
	    break;
	  }
	bool var = sym->attr.flavor == FL_VARIABLE || dc_result_var (sym);
	if (var && dc_assoc_base (sym) != sym)
	  scan->assoc_bases.add (dc_assoc_base (sym));
	scan->cray_ref |= var && sym->attr.cray_pointee;
	if (var && !scan->defs.contains (e))
	  if (dc_part_use *pu = scan->part_uses.get (dc_assoc_base (sym)))
	    pu->ref_after_def |= pu->defined;
	if (var && !dc_device_var_ok (sym))
	  {
	    scan->device_bad = true;
	    dc_note (&scan->device_why, DC_WHY_DEVICE_VAR, sym, &e->where);
	  }
	if (var && !scan->defs.contains (e) && !dc_locality_known (scan, sym))
	  {
	    dc_use &use = dc_use_of (scan, sym);
	    if (!scan->dom.contains (sym))
	      use.ref_first = true;
	  }
      }
      break;

    default:
      break;
    }

  /* Those of the type-spec of an ALLOCATE statement.  */
  dc_walk_type_params (e->param_list, dc_scan_expr, scan);

  /* Assignment to a whole object, its deallocation, MOVE_ALLOC and a
     function reference may all finalize it.  */
  hash_set<gfc_symbol *> seen;
  if (dc_may_finalize (&e->ts, &seen))
    dc_scan_final (scan, &e->where);

  return 0;
}


/* True if SYM can be given a private copy of its own in each thread, with
   firstprivate and lastprivate(conditional:) semantics.  Without calls to
   procedures that can see it, a local variable is accessed only through
   the body.  A copy would not share the storage of a COMMON or
   EQUIVALENCE member, or of the selector of an associate name.  Nor
   would another name of the variable in the body see the copy: a pointer
   to a TARGET, an associate name established outside the construct, or
   a Cray pointee.  */

static bool
dc_privatizable (dc_scan *scan, gfc_symbol *sym)
{
  if (sym->attr.dimension || sym->attr.codimension
      || sym->attr.allocatable || sym->attr.pointer || sym->attr.target
      || sym->attr.optional || sym->attr.threadprivate
      || sym->attr.cray_pointee || sym->attr.function
      || sym->attr.in_common || sym->attr.in_equivalence
      || sym->attr.associate_var
      || (sym->ts.type != BT_INTEGER && sym->ts.type != BT_REAL
	  && sym->ts.type != BT_COMPLEX && sym->ts.type != BT_LOGICAL))
    return false;

  if (scan->internal_calls || scan->cray_ref
      || scan->assoc_bases.contains (sym))
    return false;

  return (!scan->calls
	  || DECL_CONTEXT (gfc_get_symbol_decl (sym)) == current_function_decl);
}


/* Forget the variables added to SCAN->dom since its length was MARK.  */

static void
dc_dom_restore (dc_scan *scan, unsigned mark)
{
  for (unsigned i = mark; i < scan->dom_order.length (); i++)
    scan->dom.remove (scan->dom_order[i]);
  scan->dom_order.truncate (mark);
}


/* True if exactly one of the blocks of statement C runs: C is an IF
   construct with an ELSE block, or a SELECT construct with a default
   block.  */

static bool
dc_one_block_runs (gfc_code *c)
{
  switch (c->op)
    {
    case EXEC_IF:
      for (gfc_code *b = c->block; b; b = b->block)
	if (!b->expr1)
	  return true;
      return false;

    case EXEC_SELECT:
    case EXEC_SELECT_TYPE:
    case EXEC_SELECT_RANK:
      for (gfc_code *b = c->block; b; b = b->block)
	{
	  gfc_case *cp = b->ext.block.case_list;
	  if (cp && !cp->low && !cp->high && cp->ts.type == BT_UNKNOWN)
	    return true;
	}
      return false;

    default:
      return false;
    }
}


/* Record that a whole definition of SYM precedes the code walked next.  */

static void
dc_dom_add (dc_scan *scan, gfc_symbol *sym)
{
  if (scan->cond_depth == 0 && !scan->branched)
    scan->uses.get (sym)->udef = true;
  if (!scan->dom.add (sym))
    scan->dom_order.safe_push (sym);
}


static bool dc_scan_list (dc_scan *, gfc_code *);

/* Walk statement C of the body: first C without the statements it
   contains, whose definitions then precede what follows, and then the
   contained statements.  Only the body of a BLOCK or ASSOCIATE construct
   runs exactly once.  A variable that each block of an IF or SELECT
   construct defines is defined after it if one of them always runs.  */

static bool
dc_scan_stmt (dc_scan *scan, gfc_code *c)
{
  gfc_code *next = c->next, *stmt = c, *ns_code = NULL;
  bool block = c->op == EXEC_BLOCK || c->op == EXEC_CHANGE_TEAM;
  auto_vec<gfc_code *, 4> bodies;

  /* A label may be reached by a branch that skips definitions, or that
     repeats references after them, but only from inside its block
     (F2018 11.1.1).  */
  if (c->here)
    {
      dc_dom_restore (scan, scan->body_mark);
      scan->label_seen = true;
    }

  if (block)
    {
      ns_code = c->ext.block.ns->code;
      c->ext.block.ns->code = NULL;
    }
  for (gfc_code *b = c->block; b; b = b->block)
    {
      bodies.safe_push (b->next);
      b->next = NULL;
    }
  c->next = NULL;

  scan->branch_here = false;
  scan->pending.truncate (0);
  gfc_code_walker (&stmt, dc_scan_code, dc_scan_expr, scan);

  c->next = next;
  if (block)
    c->ext.block.ns->code = ns_code;
  unsigned i = 0;
  for (gfc_code *b = c->block; b; b = b->block)
    b->next = bodies[i++];

  if (!scan->ok)
    return false;

  for (gfc_symbol *sym : scan->pending)
    dc_dom_add (scan, sym);
  for (gfc_symbol *sym : scan->part_pending)
    scan->part_uses.get (sym)->defined = true;
  scan->part_pending.truncate (0);
  scan->branched |= scan->branch_here;

  if (block)
    {
      /* An EXIT from the block skips the definitions after it.  */
      unsigned mark = scan->dom_order.length ();
      unsigned outer_mark = scan->body_mark;
      int exits = scan->exits;
      scan->body_mark = mark;
      bool ok = dc_scan_list (scan, ns_code);
      scan->body_mark = outer_mark;
      if (!ok)
	return false;
      if (scan->exits != exits)
	dc_dom_restore (scan, mark);
      return true;
    }

  bool loop = (c->op == EXEC_DO || c->op == EXEC_DO_WHILE
	       || c->op == EXEC_DO_CONCURRENT || c->op == EXEC_FORALL);
  bool one_runs = dc_one_block_runs (c);
  int exits = scan->exits;
  /* The variables that all blocks walked so far define.  */
  auto_vec<gfc_symbol *> common;
  for (unsigned n = 0; n < bodies.length (); n++)
    {
      unsigned mark = scan->dom_order.length ();
      unsigned outer_mark = scan->body_mark;
      scan->body_mark = mark;
      scan->cond_depth++;
      scan->loop_depth += loop;
      bool ok = dc_scan_list (scan, bodies[n]);
      scan->loop_depth -= loop;
      scan->cond_depth--;
      scan->body_mark = outer_mark;
      if (one_runs && n == 0)
	for (unsigned j = mark; j < scan->dom_order.length (); j++)
	  common.safe_push (scan->dom_order[j]);
      else
	for (unsigned j = common.length (); j-- > 0; )
	  if (!scan->dom.contains (common[j]))
	    common.unordered_remove (j);
      dc_dom_restore (scan, mark);
      if (!ok)
	return false;
    }

  /* An EXIT from the construct skips the definitions after it.  */
  if (scan->exits == exits)
    for (gfc_symbol *sym : common)
      dc_dom_add (scan, sym);

  return true;
}


/* Walk the statements LIST of the body.  */

static bool
dc_scan_list (dc_scan *scan, gfc_code *list)
{
  for (gfc_code *c = list; c; c = c->next)
    if (!dc_scan_stmt (scan, c))
      return false;

  return true;
}


static int
dc_mask_conflict (gfc_expr **ep, int *, void *data)
{
  dc_scan *scan = (dc_scan *) data;
  gfc_expr *e = *ep;

  if (e->expr_type == EXPR_FUNCTION && !e->value.function.isym)
    return 1;
  if (e->expr_type == EXPR_COMPCALL || e->expr_type == EXPR_PPC)
    return 1;
  if (e->expr_type != EXPR_VARIABLE)
    return 0;

  gfc_symbol *sym = e->symtree->n.sym;
  /* A procedure actual argument may be called.  */
  if (sym->attr.flavor == FL_PROCEDURE && !dc_result_var (sym))
    return 1;

  /* The body may define the variable through another name, and a Cray
     pointee may share storage with any variable.  */
  gfc_symbol *base = dc_assoc_base (sym);
  if (scan->alias_def && dc_may_alias (base, e))
    return 1;
  for (gfc_symbol *d : scan->defined)
    {
      gfc_symbol *dbase = dc_assoc_base (d);
      if (dbase == base || base->attr.cray_pointee
	  || dbase->attr.cray_pointee)
	return 1;
    }

  /* In the body, the name denotes the construct entity.  */
  static const int specs[] = { LOCALITY_LOCAL, LOCALITY_LOCAL_INIT,
			       LOCALITY_REDUCE };
  for (int i : specs)
    for (gfc_expr_list *el = scan->dc->ext.concur.locality[i];
	 el; el = el->next)
      if (el->expr->expr_type == EXPR_VARIABLE
	  && el->expr->symtree->n.sym == sym)
	return 1;

  return 0;
}


/* True if the mask of the DO CONCURRENT construct whose body SCAN
   describes may be evaluated at the start of each iteration.  The mask
   is evaluated for all index values before the body executes (F2018
   11.1.7.4.2), so the body must not define what the mask references.  */

static bool
dc_mask_inline_ok (dc_scan *scan)
{
  return gfc_expr_walker (&scan->dc->expr1, dc_mask_conflict, scan) == 0;
}


/* Walk the body of the DO CONCURRENT construct CODE into SCAN, and return
   whether its variables of unspecified locality and its mask can be
   handled.  */

static bool
dc_scan_body (gfc_code *code, dc_scan *scan)
{
  scan->dc = code;
  for (gfc_forall_iterator *fa = code->ext.concur.forall_iterator;
       fa; fa = fa->next)
    {
      gfc_symbol *sym = fa->var->symtree->n.sym;
      scan->index_syms.add (sym);
      scan->index_origin.put (sym, sym);
    }

  /* Each walk adds the variables that the previous one found to be set
     from INDEX_SYMS only, until none are added.  */
  for (;;)
    {
      scan->index_defs.truncate (0);
      scan->nonindex_defs.empty ();
      scan->inner.empty ();
      scan->defs.empty ();
      scan->defined.empty ();
      scan->alias_def = false;
      scan->uses.empty ();
      scan->order.truncate (0);
      scan->dom.empty ();
      scan->dom_order.truncate (0);
      scan->body_mark = 0;
      scan->cond_depth = 0;
      scan->branched = scan->calls = scan->internal_calls = false;
      scan->exits = 0;
      scan->host_calls = false;
      scan->unindexed_def = scan->device_bad = false;
      scan->assoc_bases.empty ();
      scan->cray_ref = false;
      scan->host_why.why = scan->device_why.why = DC_WHY_NONE;
      scan->part_def_seen.empty ();
      scan->part_defs.truncate (0);
      scan->index_value.empty ();
      scan->part_owns.truncate (0);
      scan->alias_part = NULL;
      scan->part_vars.truncate (0);
      scan->part_uses.empty ();
      scan->part_order.truncate (0);
      scan->part_pending.truncate (0);
      scan->loop_depth = 0;
      scan->label_seen = false;
      scan->assign_value = NULL;
      scan->ok = true;

      /* The mask is evaluated before the body, which only some
	 iterations then execute.  */
      if (code->expr1)
	{
	  gfc_expr_walker (&code->expr1, dc_scan_expr, scan);
	  scan->cond_depth = 1;
	}

      if (!dc_scan_list (scan, code->block->next))
	return false;

      bool grew = false;
      for (gfc_symbol *sym : scan->index_defs)
	{
	  if (scan->nonindex_defs.contains (sym)
	      || scan->index_syms.contains (sym))
	    continue;
	  /* An operand that the body defines may repeat a value.  */
	  auto_vec<gfc_symbol *, 4> vars;
	  gfc_symbol *origin
	    = dc_distinct_index (scan, *scan->index_value.get (sym), &vars);
	  bool varies = false;
	  for (gfc_symbol *var : vars)
	    varies |= scan->defined.contains (var);
	  if (!origin || varies)
	    continue;
	  scan->index_syms.add (sym);
	  scan->index_origin.put (sym, origin);
	  grew = true;
	}
      if (!grew)
	break;
    }

  /* A subscript operand that the body defines may select the same
     element in two iterations.  */
  for (dc_part_var &pv : scan->part_vars)
    if (scan->defined.contains (pv.var))
      {
	dc_part_use *pu
	  = scan->part_uses.get (dc_assoc_base (pv.def->symtree->n.sym));
	if (!pu->shared_def)
	  pu->shared_def = pv.def;
	pu->plain = true;
      }

  /* Another iteration may define a part that this one defines, which is
     visible only if this iteration then references it (F2018 11.1.7.5).
     An assignment whose value references the part references it first,
     so then no other iteration defines it.  After any other definition
     of such a part, the walk must see every reference, which a Cray
     pointee may hide, and see each definition run at most once and before
     every reference.  */
  for (gfc_symbol *sym : scan->part_order)
    {
      dc_part_use *pu = scan->part_uses.get (sym);
      if (pu->shared_def
	  && (pu->fixed || !dc_unaliased_local (sym, pu->shared_def)
	      || scan->cray_ref
	      || (pu->plain && (pu->ref_after_def || pu->unsafe_def
				|| scan->label_seen))))
	{
	  scan->unindexed_def = true;
	  dc_note (&scan->host_why, DC_WHY_SHARED_PART,
		   pu->shared_def->symtree->n.sym, &pu->shared_def->where);
	  break;
	}
    }

  /* A Cray pointee may share storage with any variable, so if it has parts
     that each iteration selects for itself, no other variable may.  */
  dc_part *pointee = NULL;
  for (dc_part &p : scan->part_owns)
    if (dc_assoc_base (p.sym)->attr.cray_pointee)
      pointee = &p;
  if (pointee)
    for (dc_part &p : scan->part_owns)
      if (dc_assoc_base (p.sym) != dc_assoc_base (pointee->sym))
	{
	  scan->unindexed_def = true;
	  dc_note (&scan->host_why, DC_WHY_SHARED_PART, pointee->sym,
		   &pointee->e->where);
	  break;
	}

  if (scan->unindexed_def)
    return false;

  /* A reference in the mask precedes every definition in the body, so
     check the mask first.  */
  if (code->expr1 && !dc_mask_inline_ok (scan))
    {
      dc_note (&scan->host_why, DC_WHY_MASK, NULL, &code->loc);
      return false;
    }

  /* An iteration that references a variable before defining it may only
     do so if no other iteration defines it (F2018 11.1.7.5).  A reference
     that a path through the iteration reaches before any definition is
     most often an accumulation that lacks a REDUCE locality spec, which
     runs correctly only serially.  */
  for (gfc_symbol *sym : scan->order)
    {
      dc_use *use = scan->uses.get (sym);
      if (use->defined && use->ref_first)
	{
	  dc_note (&scan->host_why, DC_WHY_REF_BEFORE_DEF, sym, &code->loc);
	  return false;
	}
      if (use->defined && !dc_privatizable (scan, sym))
	{
	  dc_note (&scan->host_why, DC_WHY_NOT_PRIVATIZABLE, sym, &code->loc);
	  return false;
	}
    }

  return true;
}


/* True if a procedure in the list of sibling namespaces NS, or one that
   it contains, is a declare target procedure.  */

static bool
dc_declare_target_proc (gfc_namespace *ns)
{
  for (; ns; ns = ns->sibling)
    if ((ns->proc_name && ns->proc_name->attr.flavor == FL_PROCEDURE
	 && ns->proc_name->attr.omp_declare_target)
	|| dc_declare_target_proc (ns->contained))
      return true;
  return false;
}


/* True if code in the file may make any of its procedures run on the
   device: the middle end makes a procedure that a target region or a
   declare target procedure calls declare target implicitly, and an
   OpenACC compute construct or routine can do the same.  */

static bool
dc_file_offloads (void)
{
  if (flag_openacc)
    return true;
  for (gfc_namespace *ns = gfc_global_ns_list; ns; ns = ns->sibling)
    if (ns->omp_offload_seen)
      return true;
  return dc_declare_target_proc (gfc_global_ns_list);
}


/* The procedure containing the current construct if it may itself run on
   the device, or NULL: a PURE, ELEMENTAL or declare target procedure, or
   any procedure if dc_file_offloads.  */

static gfc_symbol *
dc_maybe_device_proc (void)
{
  gfc_symbol *proc = NULL;
  for (gfc_namespace *ns = gfc_current_ns; ns && !proc; ns = ns->parent)
    if (ns->proc_name && ns->proc_name->attr.flavor == FL_PROCEDURE)
      proc = ns->proc_name;

  if (proc
      && (proc->attr.pure || proc->attr.implicit_pure
	  || proc->attr.elemental || proc->attr.omp_declare_target
	  || dc_file_offloads ()))
    return proc;
  return NULL;
}


/* The first variable of the REDUCE locality specs LIST that is an
   INTEGER or UNSIGNED scalar of fewer than four bytes with operation +,
   IAND, IOR or IEOR, or NULL.  Such a reduction is combined with an
   atomic fetch-and-operation, which amdgcn lacks for those sizes.  */

static gfc_expr *
dc_narrow_atomic_reduce (gfc_expr_list *list)
{
  gfc_expr *op = NULL;

  for (; list; list = list->next)
    {
      gfc_expr *e = list->expr;
      if (e->expr_type != EXPR_VARIABLE)
	{
	  op = e;
	  continue;
	}

      gfc_symbol *sym = e->symtree->n.sym;
      if ((sym->ts.type == BT_INTEGER || sym->ts.type == BT_UNSIGNED)
	  && sym->ts.kind < 4 && !sym->attr.dimension
	  && (op->expr_type == EXPR_OP
	      ? op->value.op.op == INTRINSIC_PLUS
	      : (op->value.function.isym->id == GFC_ISYM_IAND
		 || op->value.function.isym->id == GFC_ISYM_IOR
		 || op->value.function.isym->id == GFC_ISYM_IEOR)))
	return e;
    }

  return NULL;
}


/* True if the DO CONCURRENT construct whose body SCAN describes can be
   offloaded.  A procedure that the body calls must be a declare target
   procedure, to be available on the device.  Conditional lastprivate is
   not allowed on DISTRIBUTE.  */

static bool
dc_device_ok (dc_scan *scan)
{
  if (scan->device_bad || scan->host_calls || scan->internal_calls)
    return false;

  for (int i = 0; i < LOCALITY_NUM; i++)
    for (gfc_expr_list *el = scan->dc->ext.concur.locality[i];
	 el; el = el->next)
      if (el->expr->expr_type == EXPR_VARIABLE
	  && !dc_device_var_ok (el->expr->symtree->n.sym))
	{
	  dc_note (&scan->device_why, DC_WHY_DEVICE_VAR,
		   el->expr->symtree->n.sym, &el->expr->where);
	  return false;
	}

  gfc_expr_list *reduce = scan->dc->ext.concur.locality[LOCALITY_REDUCE];
  if (gfc_expr *e = dc_narrow_atomic_reduce (reduce))
    {
      dc_note (&scan->device_why, DC_WHY_DEVICE_REDUCE, e->symtree->n.sym,
	       &e->where);
      return false;
    }

  for (gfc_symbol *sym : scan->order)
    {
      dc_use *use = scan->uses.get (sym);
      if (use->defined && !use->udef)
	{
	  dc_note (&scan->device_why, DC_WHY_DEVICE_CONDITIONAL, sym,
		   &scan->dc->loc);
	  return false;
	}
    }

  return true;
}



/* Warn why a DO CONCURRENT construct is not lowered to OpenMP, or, if
   DEVICE, not offloaded, for reason R.  */

static void
dc_warn (dc_reason *r, bool device)
{
  const char *name = r->sym ? r->sym->name : NULL;
  int opt = OPT_Wdo_concurrent_to_openmp;

  switch (r->why)
    {
    case DC_WHY_IO:
      gfc_warning (opt, "Input/output statement at %L keeps DO CONCURRENT "
		   "serial", &r->where);
      break;
    case DC_WHY_DIRECTIVE:
      gfc_warning (opt, "OpenMP or OpenACC directive at %L keeps DO "
		   "CONCURRENT serial", &r->where);
      break;
    case DC_WHY_STATIC_LOCAL:
      gfc_warning (opt, "Variable with static storage in the BLOCK construct "
		   "at %L keeps DO CONCURRENT serial", &r->where);
      break;
    case DC_WHY_LABEL_ASSIGN:
      gfc_warning (opt, "ASSIGN statement at %L keeps DO CONCURRENT serial",
		   &r->where);
      break;
    case DC_WHY_UNTRACKED_DEF:
      gfc_warning (opt, "Allocation, pointer assignment or association of "
		   "%qs at %L keeps DO CONCURRENT serial", name, &r->where);
      break;
    case DC_WHY_ELEMENTAL_DEF:
      gfc_warning (opt, "Definition of %qs by the elemental call at %L "
		   "keeps DO CONCURRENT serial; consider a LOCAL locality "
		   "spec", name, &r->where);
      break;
    case DC_WHY_DYNAMIC_CALL:
      gfc_warning (opt, "Call through a procedure pointer or binding at %L "
		   "keeps DO CONCURRENT serial", &r->where);
      break;
    case DC_WHY_SHARED_PART:
      gfc_warning (opt, "Definition of %qs at %L, which another iteration "
		   "may also define, keeps DO CONCURRENT serial; consider a "
		   "LOCAL locality spec", name, &r->where);
      break;
    case DC_WHY_MASK:
      gfc_warning (opt, "DO CONCURRENT at %L stays serial because its body "
		   "defines a variable that its mask references, or the mask "
		   "references a procedure", &r->where);
      break;
    case DC_WHY_REF_BEFORE_DEF:
      gfc_warning (opt, "DO CONCURRENT at %L references %qs before every "
		   "iteration defines it, so it stays serial; consider a "
		   "REDUCE or LOCAL locality spec", &r->where, name);
      break;
    case DC_WHY_NOT_PRIVATIZABLE:
      gfc_warning (opt, "DO CONCURRENT at %L defines %qs, which cannot be "
		   "given a private copy, so it stays serial; consider a "
		   "LOCAL locality spec", &r->where, name);
      break;
    case DC_WHY_DEVICE_CALL:
      if (name)
	gfc_warning (opt, "Reference to %qs at %L keeps DO CONCURRENT on "
		     "the host; no declare target directive makes it "
		     "available on the device", name, &r->where);
      else
	gfc_warning (opt, "Call through a procedure pointer or binding at %L "
		     "keeps DO CONCURRENT on the host", &r->where);
      break;
    case DC_WHY_DEVICE_FINAL:
      gfc_warning (opt, "Possible finalization at %L keeps DO CONCURRENT on "
		   "the host", &r->where);
      break;
    case DC_WHY_DEVICE_VAR:
      gfc_warning (opt, "Variable %qs at %L cannot be mapped implicitly, so "
		   "DO CONCURRENT runs on the host", name, &r->where);
      break;
    case DC_WHY_DEVICE_TYPE:
      gfc_warning (opt, "Type %s at %L is not supported on the device, so "
		   "DO CONCURRENT runs on the host", gfc_typename (r->ts),
		   &r->where);
      break;
    case DC_WHY_DEVICE_REDUCE:
      gfc_warning (opt, "Reduction of %qs at %L is not supported on the "
		   "device for its kind and operation, so DO CONCURRENT runs "
		   "on the host", name, &r->where);
      break;
    case DC_WHY_DEVICE_CONDITIONAL:
      gfc_warning (opt, "DO CONCURRENT at %L runs on the host because only "
		   "some iterations may define %qs", &r->where, name);
      break;
    case DC_WHY_NONE:
      gcc_assert (!device);
      break;
    }
}


/* State of the search for a branch into a DO CONCURRENT construct.  */

struct dc_entry
{
  gfc_code *dc;
  hash_set<gfc_st_label *> labels;
  gfc_code *branch;
};


static int
dc_add_label (gfc_code **cp, int *, void *data)
{
  if ((*cp)->here)
    ((dc_entry *) data)->labels.add ((*cp)->here);
  return 0;
}


static bool
dc_entry_label (dc_entry *s, gfc_st_label *label)
{
  return label && s->labels.contains (label);
}


static int
dc_find_entry (gfc_code **cp, int *walk_subtrees, void *data)
{
  dc_entry *s = (dc_entry *) data;
  gfc_code *c = *cp;

  if (c == s->dc)
    {
      *walk_subtrees = 0;
      return 0;
    }

  bool entry = (dc_entry_label (s, c->label1) || dc_entry_label (s, c->label2)
		|| dc_entry_label (s, c->label3));
  /* The label list of an assigned GOTO.  */
  if (c->op == EXEC_GOTO)
    for (gfc_code *b = c->block; b; b = b->block)
      entry |= dc_entry_label (s, b->label1);
  /* The ERR=, END= and EOR= labels of an input/output statement.  */
  switch (c->op)
    {
    case EXEC_READ:
    case EXEC_WRITE:
      entry |= (dc_entry_label (s, c->ext.dt->err)
		|| dc_entry_label (s, c->ext.dt->end)
		|| dc_entry_label (s, c->ext.dt->eor));
      break;
    case EXEC_OPEN:
      entry |= dc_entry_label (s, c->ext.open->err);
      break;
    case EXEC_CLOSE:
      entry |= dc_entry_label (s, c->ext.close->err);
      break;
    case EXEC_BACKSPACE:
    case EXEC_ENDFILE:
    case EXEC_REWIND:
    case EXEC_FLUSH:
      entry |= dc_entry_label (s, c->ext.filepos->err);
      break;
    case EXEC_INQUIRE:
      entry |= dc_entry_label (s, c->ext.inquire->err);
      break;
    case EXEC_WAIT:
      entry |= (dc_entry_label (s, c->ext.wait->err)
		|| dc_entry_label (s, c->ext.wait->end)
		|| dc_entry_label (s, c->ext.wait->eor));
      break;
    default:
      break;
    }
  /* The alternate return labels of a CALL.  */
  if (c->op == EXEC_CALL)
    for (gfc_actual_arglist *a = c->ext.actual; a; a = a->next)
      entry |= dc_entry_label (s, a->label);

  if (entry)
    s->branch = c;
  return entry;
}


/* A statement outside the DO CONCURRENT construct CODE that branches into
   it, or NULL.  Branching into a block is a legacy extension; an OpenMP
   construct cannot be entered that way.  */

static gfc_code *
dc_branch_into (gfc_code *code)
{
  dc_entry s;
  s.dc = code;
  s.branch = NULL;
  gfc_code_walker (&code->block->next, dc_add_label, dc_ignore_expr, &s);
  if (s.labels.is_empty ())
    return NULL;

  gfc_namespace *ns = gfc_current_ns;
  while (ns->construct_entities && ns->parent)
    ns = ns->parent;
  gfc_code_walker (&ns->code, dc_find_entry, dc_ignore_expr, &s);
  return s.branch;
}


static int
dc_threadprivate_expr (gfc_expr **ep, int *, void *data)
{
  gfc_expr *e = *ep;
  if (e->expr_type != EXPR_VARIABLE || !e->symtree->n.sym->attr.threadprivate)
    return dc_walk_type_params (e->param_list, dc_threadprivate_expr, data);
  *(gfc_expr **) data = e;
  return 1;
}


static int
dc_threadprivate_code (gfc_code **cp, int *, void *data)
{
  gfc_code *c = *cp;
  if (c->op != EXEC_BLOCK)
    return 0;
  return dc_walk_block_specs (c->ext.block.ns, c->ext.block.ns->sym_root,
			      dc_threadprivate_expr, data);
}


/* The first reference to a threadprivate variable in the DO CONCURRENT
   construct CODE, or NULL.  Each thread of the team would see its own
   copy of the variable.  */

static gfc_expr *
dc_threadprivate_ref (gfc_code *code)
{
  gfc_expr *found = NULL;
  if (!gfc_expr_walker (&code->expr1, dc_threadprivate_expr, &found))
    gfc_code_walker (&code->block->next, dc_threadprivate_code,
		     dc_threadprivate_expr, &found);
  return found;
}


/* True if the OpenMP clauses that dc_build_clauses makes of the SHARED
   and REDUCE locality specs of the DO CONCURRENT construct CODE are valid.
   An associate name, a Cray pointee or a threadprivate variable cannot
   appear in them, and a character variable or a pointer in a reduction.  */

static bool
dc_locality_ok (gfc_code *code)
{
  static const int listed[] = { LOCALITY_SHARED, LOCALITY_REDUCE };
  for (int i : listed)
    for (gfc_expr_list *el = code->ext.concur.locality[i]; el; el = el->next)
      {
	if (el->expr->expr_type != EXPR_VARIABLE)
	  continue;
	gfc_symbol *sym = el->expr->symtree->n.sym;
	if (sym->attr.associate_var || sym->attr.cray_pointee
	    || sym->attr.threadprivate
	    || (i == LOCALITY_REDUCE
		&& (sym->attr.pointer || sym->ts.type == BT_CHARACTER)))
	  return false;
      }

  return true;
}


/* The local NAME of a variable that a DO CONCURRENT construct references
   and that the TARGET DATA construct REGION around it maps.  OWN has the
   index-names and LOCAL variables of the construct and of those in it, which
   may share the symbols of variables outside.  */

struct dc_mapped_ref
{
  hash_set<gfc_symbol *> own;
  gfc_code *region;
  const char *name;
};


static int
dc_add_own_vars (gfc_code **cp, int *, void *data)
{
  gfc_code *c = *cp;
  if (c->op != EXEC_DO_CONCURRENT && c->op != EXEC_FORALL)
    return 0;

  dc_mapped_ref *ref = (dc_mapped_ref *) data;
  for (gfc_forall_iterator *fa = c->ext.concur.forall_iterator;
       fa; fa = fa->next)
    ref->own.add (fa->var->symtree->n.sym);
  for (gfc_expr_list *el = c->ext.concur.locality[LOCALITY_LOCAL];
       el; el = el->next)
    ref->own.add (el->expr->symtree->n.sym);
  return 0;
}


static int
dc_find_mapped_ref (gfc_expr **ep, int *, void *data)
{
  dc_mapped_ref *ref = (dc_mapped_ref *) data;
  if ((*ep)->expr_type != EXPR_VARIABLE)
    return 0;

  gfc_symbol *sym = (*ep)->symtree->n.sym;
  if (ref->own.contains (sym))
    return 0;

  for (omp_target_data *d = current_target_data; d; d = d->outer)
    for (gfc_omp_namelist *n = d->code->ext.omp_clauses->lists[OMP_LIST_MAP];
	 n; n = n->next)
      if (n->sym && dc_assoc_base (n->sym) == dc_assoc_base (sym))
	{
	  ref->region = d->code;
	  ref->name = (*ep)->symtree->name;
	  return 1;
	}

  return 0;
}


/* Return how the DO CONCURRENT construct CODE, which is not nested in an
   OpenMP or OpenACC construct, is lowered to OpenMP.  */

static enum gfc_dc_to_omp
dc_omp_lowering (gfc_code *code)
{
  if (!dc_locality_ok (code))
    {
      gfc_warning (OPT_Wdo_concurrent_to_openmp, "DO CONCURRENT at %L stays "
		   "serial because a variable of its SHARED or REDUCE "
		   "locality spec cannot appear in an OpenMP clause",
		   &code->loc);
      return GFC_DC_OMP_NONE;
    }

  /* The OpenMP loop would not honor these directives.  */
  for (gfc_forall_iterator *fa = code->ext.concur.forall_iterator;
       fa; fa = fa->next)
    if (fa->annot.unroll || fa->annot.novector)
      {
	gfc_warning (OPT_Wdo_concurrent_to_openmp, "DO CONCURRENT at %L "
		     "with !GCC$ UNROLL or NOVECTOR stays serial", &code->loc);
	return GFC_DC_OMP_NONE;
      }

  if (gfc_expr *e = dc_threadprivate_ref (code))
    {
      gfc_warning (OPT_Wdo_concurrent_to_openmp, "Reference to threadprivate "
		   "variable %qs at %L keeps DO CONCURRENT serial",
		   e->symtree->n.sym->name, &e->where);
      return GFC_DC_OMP_NONE;
    }

  dc_scan scan;
  if (!dc_scan_body (code, &scan))
    {
      dc_warn (&scan.host_why, false);
      return GFC_DC_OMP_NONE;
    }

  if (gfc_code *branch = dc_branch_into (code))
    {
      gfc_warning (OPT_Wdo_concurrent_to_openmp, "DO CONCURRENT at %L "
		   "stays serial because the statement at %L branches into "
		   "it", &code->loc, &branch->loc);
      return GFC_DC_OMP_NONE;
    }

  if (flag_do_concurrent_to_openmp == GFC_DC_OMP_DEVICE)
    {
      if (dc_device_ok (&scan))
	return GFC_DC_OMP_DEVICE;
      dc_warn (&scan.device_why, true);
    }

  return GFC_DC_OMP_HOST;
}


/* Return how the DO CONCURRENT construct CODE is lowered to OpenMP;
   GFC_DC_OMP_NONE keeps the serial lowering.  Unless
   -Wdo-concurrent-to-openmp is given, warn only about a construct that
   was to be offloaded and references a variable that a TARGET DATA
   construct around it maps.  */

enum gfc_dc_to_omp
gfc_dc_omp_lowering (gfc_code *code)
{
  gcc_assert (code->op == EXEC_DO_CONCURRENT);

  if (flag_do_concurrent_to_openmp == GFC_DC_OMP_NONE
      || gfc_omp_construct_depth > 0
      || code->ext.concur.forall_iterator == NULL)
    return GFC_DC_OMP_NONE;

  dc_mapped_ref ref;
  ref.region = NULL;
  ref.name = NULL;
  if (flag_do_concurrent_to_openmp == GFC_DC_OMP_DEVICE
      && current_target_data)
    {
      dc_add_own_vars (&code, NULL, &ref);
      if (!gfc_expr_walker (&code->expr1, dc_find_mapped_ref, &ref))
	gfc_code_walker (&code->block->next, dc_add_own_vars,
			 dc_find_mapped_ref, &ref);
    }

  int warn = warn_do_concurrent_to_openmp;
  if (warn < 0 && !ref.name)
    warn_do_concurrent_to_openmp = 0;
  enum gfc_dc_to_omp kind = dc_omp_lowering (code);
  warn_do_concurrent_to_openmp = warn;

  if (ref.name && kind != GFC_DC_OMP_DEVICE)
    gfc_warning (OPT_Wdo_concurrent_to_openmp, "DO CONCURRENT at %L uses the "
		 "host copy of %qs, which may differ from the device copy "
		 "that the TARGET DATA construct at %L maps", &code->loc,
		 ref.name, &ref.region->loc);

  return kind;
}


/* Convert a locality-spec list of variables into an OpenMP namelist.  */

static gfc_omp_namelist *
dc_namelist_from_locality (gfc_expr_list *list)
{
  gfc_omp_namelist *head = NULL, **tail = &head;

  for (; list; list = list->next)
    {
      gfc_omp_namelist *n = gfc_get_omp_namelist ();

      n->sym = list->expr->symtree->n.sym;
      n->where = list->expr->where;
      *tail = n;
      tail = &n->next;
    }

  return head;
}


/* Map the reduce-operation OP of a REDUCE locality spec to OpenMP.  */

static gfc_omp_reduction_op
dc_reduction_op (gfc_expr *op)
{
  if (op->expr_type == EXPR_OP)
    switch (op->value.op.op)
      {
      case INTRINSIC_PLUS: return OMP_REDUCTION_PLUS;
      case INTRINSIC_TIMES: return OMP_REDUCTION_TIMES;
      case INTRINSIC_AND: return OMP_REDUCTION_AND;
      case INTRINSIC_OR: return OMP_REDUCTION_OR;
      case INTRINSIC_EQV: return OMP_REDUCTION_EQV;
      case INTRINSIC_NEQV: return OMP_REDUCTION_NEQV;
      default: gcc_unreachable ();
      }

  switch (op->value.function.isym->id)
    {
    case GFC_ISYM_MIN: return OMP_REDUCTION_MIN;
    case GFC_ISYM_MAX: return OMP_REDUCTION_MAX;
    case GFC_ISYM_IAND: return OMP_REDUCTION_IAND;
    case GFC_ISYM_IOR: return OMP_REDUCTION_IOR;
    case GFC_ISYM_IEOR: return OMP_REDUCTION_IEOR;
    default: gcc_unreachable ();
    }
}


/* Convert the REDUCE locality specs LIST into an OpenMP reduction
   namelist.  Each reduce-operation in LIST precedes its variables.  */

static gfc_omp_namelist *
dc_namelist_from_reduce (gfc_expr_list *list)
{
  gfc_omp_namelist *head = NULL, **tail = &head;
  gfc_omp_reduction_op op = OMP_REDUCTION_NONE;

  for (; list; list = list->next)
    {
      if (list->expr->expr_type != EXPR_VARIABLE)
	{
	  op = dc_reduction_op (list->expr);
	  continue;
	}

      gfc_omp_namelist *n = gfc_get_omp_namelist ();

      n->sym = list->expr->symtree->n.sym;
      n->where = list->expr->where;
      n->u.reduction_op = op;
      *tail = n;
      tail = &n->next;
    }

  return head;
}


/* True if a target construct that references SYM maps it implicitly
   rather than making it firstprivate.  */

static bool
dc_mapped_implicitly (gfc_symbol *sym)
{
  tree decl = gfc_trans_omp_variable (sym, false);
  return (gfc_omp_allocatable_p (decl) || gfc_omp_scalar_target_p (decl)
	  || !gfc_omp_scalar_p (decl, false));
}


/* Build the gfc_omp_clauses of the OpenMP loop for CODE, whose body SCAN
   describes.  F2018 C1123 forbids a concurrent-limit or concurrent-step
   from referencing an index-name of the same construct, so the nest is
   rectangular.  LOCAL and LOCAL_INIT need no clause:
   gfc_trans_do_concurrent_iteration declares those variables inside the
   loop body.

   A variable of unspecified locality that the body defines as a whole
   needs a copy per iteration, but keeps the value from the one iteration
   that defines it, or its value if none does (F2018 11.1.7.5):
   conditional lastprivate.  Without the modifier, its value would be
   unspecified after a construct without iterations.  DISTRIBUTE does
   not allow the modifier, so on a device every iteration must define the
   variable (see dc_device_ok), and gfc_trans_omp_do_concurrent skips a
   construct without iterations.

   If DEVICE, the variables that the body defines in place are mapped
   tofrom: OpenMP makes scalars firstprivate on a target construct by
   default, and a SHARED one too.  What the body does not define, and the
   outer variable of a LOCAL_INIT spec, is mapped to: it needs no copying
   back, and its storage may be read-only, as that of a constant actual
   argument is.  */

static gfc_omp_clauses *
dc_build_clauses (gfc_code *code, dc_scan *scan, int collapse, bool device)
{
  gfc_omp_clauses *clauses = gfc_get_omp_clauses ();

  clauses->collapse = collapse;
  clauses->default_sharing = OMP_DEFAULT_SHARED;
  clauses->loc = code->loc;
  clauses->lists[OMP_LIST_SHARED]
    = dc_namelist_from_locality (code->ext.concur.locality[LOCALITY_SHARED]);
  clauses->lists[OMP_LIST_REDUCTION]
    = dc_namelist_from_reduce (code->ext.concur.locality[LOCALITY_REDUCE]);

  gfc_omp_namelist **lp = &clauses->lists[OMP_LIST_LASTPRIVATE];
  for (gfc_symbol *sym : scan->order)
    {
      dc_use *use = scan->uses.get (sym);
      if (!use->defined)
	continue;

      *lp = gfc_get_omp_namelist ();
      (*lp)->sym = sym;
      (*lp)->where = code->loc;
      (*lp)->u.lastprivate_conditional = !device;
      lp = &(*lp)->next;
    }

  if (device)
    {
      gfc_omp_namelist **mp = &clauses->lists[OMP_LIST_MAP];
      auto add_map = [&] (gfc_symbol *sym, locus *where, bool defined)
	{
	  *mp = gfc_get_omp_namelist ();
	  (*mp)->sym = sym;
	  (*mp)->where = *where;
	  (*mp)->u.map.op = defined ? OMP_MAP_TOFROM : OMP_MAP_TO;
	  mp = &(*mp)->next;
	};
      for (gfc_expr_list *el = code->ext.concur.locality[LOCALITY_SHARED];
	   el; el = el->next)
	add_map (el->expr->symtree->n.sym, &el->expr->where,
		 scan->defined.contains (el->expr->symtree->n.sym));
      for (gfc_expr_list *el = code->ext.concur.locality[LOCALITY_LOCAL_INIT];
	   el; el = el->next)
	if (dc_mapped_implicitly (el->expr->symtree->n.sym))
	  add_map (el->expr->symtree->n.sym, &el->expr->where, false);
      for (gfc_symbol *sym : scan->part_defs)
	if (!dc_locality_known (scan, sym))
	  add_map (sym, &code->loc, true);
      for (gfc_symbol *sym : scan->order)
	if (!scan->defined.contains (sym) && dc_mapped_implicitly (sym))
	  add_map (sym, &code->loc, false);
    }

  return clauses;
}


/* Point every CYCLE in the statement list C that targets construct FROM
   at construct TO instead.  */

static void
dc_retarget_cycle (gfc_code *c, gfc_code *from, gfc_code *to)
{
  for (; c; c = c->next)
    {
      if (c->op == EXEC_CYCLE && c->ext.which_construct == from)
	c->ext.which_construct = to;

      if (c->op == EXEC_BLOCK && c->ext.block.ns)
	dc_retarget_cycle (c->ext.block.ns->code, from, to);

      for (gfc_code *b = c->block; b; b = b->block)
	dc_retarget_cycle (b->next, from, to);
    }
}


/* Evaluate the concurrent-limits and concurrent-steps of the DO
   CONCURRENT construct CODE into BLOCK, before the construct
   (F2018 11.1.7.4.2), and push their values to VALS, three per
   concurrent-control.  */

static void
dc_eval_limits (gfc_code *code, vec<tree> *vals, stmtblock_t *block)
{
  for (gfc_forall_iterator *fa = code->ext.concur.forall_iterator;
       fa; fa = fa->next)
    {
      tree type = gfc_typenode_for_spec (&fa->var->symtree->n.sym->ts);
      gfc_expr *e[3] = { fa->start, fa->end, fa->stride };

      for (int i = 0; i < 3; i++)
	{
	  gfc_se se;
	  gfc_init_se (&se, NULL);
	  gfc_conv_expr_val (&se, e[i]);
	  gfc_add_block_to_block (block, &se.pre);
	  vals->safe_push (gfc_evaluate_now (fold_convert (type, se.expr),
					     block));
	  gfc_add_block_to_block (block, &se.post);
	}
    }
}


/* An expression for VAL, the value of the concurrent-limit or
   concurrent-step E, that a temporary symbol holds, or E if VAL is a
   constant.  A new expression is pushed to MADE.  */

static gfc_expr *
dc_limit_expr (gfc_expr *e, tree val, vec<gfc_expr *> *made)
{
  if (CONSTANT_CLASS_P (val))
    return e;

  gfc_symbol *sym = gfc_new_symbol ("dc_limit", NULL);
  sym->ts = e->ts;
  sym->attr.flavor = FL_VARIABLE;
  sym->attr.referenced = 1;
  sym->attr.temporary = 1;
  sym->backend_decl = val;

  gfc_symtree *root = NULL;
  gfc_symtree *st = gfc_new_symtree (&root, sym->name);
  st->n.sym = sym;
  gfc_expr *v = gfc_get_variable_expr (st);
  v->where = e->where;
  made->safe_push (v);
  return v;
}


/* Return a condition that the DO CONCURRENT construct whose limits and
   steps dc_eval_limits evaluated to VALS has iterations.  */

static tree
dc_has_iterations (vec<tree> &vals)
{
  tree cond = boolean_true_node;

  for (unsigned k = 0; k < vals.length (); k += 3)
    {
      tree *val = &vals[k];
      tree type = TREE_TYPE (val[0]);
      tree up = fold_build2_loc (input_location, LE_EXPR, logical_type_node,
				 val[0], val[1]);
      tree down = fold_build2_loc (input_location, GE_EXPR,
				   logical_type_node, val[0], val[1]);
      tree pos = fold_build2_loc (input_location, GT_EXPR, logical_type_node,
				  val[2], build_zero_cst (type));
      tree c = fold_build3_loc (input_location, COND_EXPR, logical_type_node,
				pos, up, down);
      cond = fold_build2_loc (input_location, TRUTH_ANDIF_EXPR,
			      logical_type_node, cond, c);
    }

  return cond;
}


/* Fewest iterations for which an offloaded construct runs on the device
   when its data is not there.  */

static const unsigned dc_device_min_iterations = 32;


/* A condition that is true if the DO CONCURRENT construct whose limits
   and steps dc_eval_limits evaluated to VALS has at least LIMIT
   iterations.  Partial counts are evaluated into BLOCK.  */

static tree
dc_min_iterations (vec<tree> &vals, unsigned limit, stmtblock_t *block)
{
  tree itype = gfc_array_index_type;
  tree lim = build_int_cst (itype, limit);
  tree total = build_int_cst (itype, 1);

  for (unsigned k = 0; k < vals.length (); k += 3)
    {
      tree *val = &vals[k];
      tree type = TREE_TYPE (val[0]);
      tree utype = unsigned_type_for (type);

      /* The number of steps, computed without overflow.  */
      tree pos = fold_build2 (GT_EXPR, logical_type_node, val[2],
			      build_zero_cst (type));
      tree start = fold_convert (utype, val[0]);
      tree end = fold_convert (utype, val[1]);
      tree step = fold_convert (utype, val[2]);
      tree nonempty
	= fold_build3 (COND_EXPR, logical_type_node, pos,
		       fold_build2 (LE_EXPR, logical_type_node, val[0], val[1]),
		       fold_build2 (GE_EXPR, logical_type_node, val[0],
				    val[1]));
      tree span = fold_build3 (COND_EXPR, utype, pos,
			       fold_build2 (MINUS_EXPR, utype, end, start),
			       fold_build2 (MINUS_EXPR, utype, start, end));
      step = fold_build3 (COND_EXPR, utype, pos, step,
			  fold_build1 (NEGATE_EXPR, utype, step));
      tree steps = fold_build2 (TRUNC_DIV_EXPR, utype, span, step);
      steps = fold_build2 (MIN_EXPR, utype, steps,
			   build_int_cst (utype, limit - 1));
      tree count = fold_build2 (PLUS_EXPR, itype,
				fold_convert (itype, steps),
				build_int_cst (itype, 1));
      count = fold_build3 (COND_EXPR, itype, nonempty, count,
			   build_zero_cst (itype));
      total = fold_build2 (MIN_EXPR, itype,
			   fold_build2 (MULT_EXPR, itype, total, count), lim);
      total = gfc_evaluate_now (total, block);
    }

  return fold_build2 (GE_EXPR, logical_type_node, total, lim);
}


/* The variables of a DO CONCURRENT construct that a target construct for
   it would map, in the order of their first appearance.  */

struct dc_mapped_vars
{
  dc_scan *scan;
  hash_set<gfc_symbol *> seen;
  /* The symtrees of the first references, which name a renamed
     use-associated variable by its local name.  */
  auto_vec<gfc_symtree *> vars;
  /* A variable whose presence is not checked is referenced.  */
  bool unchecked;
};

static void
dc_add_mapped_var (dc_mapped_vars *m, gfc_symtree *st)
{
  if (!m->seen.add (st->n.sym))
    m->vars.safe_push (st);
}

static int
dc_mapped_var_r (gfc_expr **ep, int *, void *data)
{
  dc_mapped_vars *m = (dc_mapped_vars *) data;
  if ((*ep)->expr_type == EXPR_VARIABLE)
    {
      gfc_symbol *sym = (*ep)->symtree->n.sym;
      if (sym->attr.flavor == FL_VARIABLE && !dc_locality_known (m->scan, sym))
	{
	  /* A firstprivate scalar is not mapped.  */
	  if (m->scan->defined.contains (sym)
	      || sym->attr.omp_declare_target
	      || dc_mapped_implicitly (sym))
	    dc_add_mapped_var (m, (*ep)->symtree);
	}
      else if (sym->attr.flavor == FL_PROCEDURE)
	/* The result of the function, referenced by its name.  */
	m->unchecked = true;
    }
  return 0;
}

/* A condition that is true if a variable that the DO CONCURRENT construct
   CODE, scanned into SCAN, would map is present on the default device;
   the addresses are evaluated into BLOCK.  A construct that calls a
   procedure may reach declare target variables through it, so for it
   the condition is true.  */

static tree
dc_any_present (gfc_code *code, dc_scan *scan, stmtblock_t *block)
{
  if (scan->calls)
    return logical_true_node;

  dc_mapped_vars m;
  m.scan = scan;
  m.unchecked = false;
  static const int mapped[] = { LOCALITY_SHARED, LOCALITY_REDUCE,
				LOCALITY_LOCAL_INIT };
  for (int i : mapped)
    for (gfc_expr_list *el = code->ext.concur.locality[i]; el; el = el->next)
      if (el->expr->expr_type == EXPR_VARIABLE)
	dc_add_mapped_var (&m, el->expr->symtree);
  if (code->expr1)
    gfc_expr_walker (&code->expr1, dc_mapped_var_r, &m);
  gfc_code_walker (&code->block->next, gfc_dummy_code_callback,
		   dc_mapped_var_r, &m);
  if (m.unchecked)
    return logical_true_node;

  tree cond = NULL_TREE;
  for (gfc_symtree *st : m.vars)
    {
      gfc_symbol *sym = st->n.sym;
      gfc_expr *e = gfc_get_variable_expr (st);
      /* For the locus of a bounds check.  */
      e->where = code->loc;
      gfc_se se;
      gfc_init_se (&se, NULL);
      tree addr;
      if (e->rank)
	{
	  gfc_conv_expr_descriptor (&se, e);
	  addr = gfc_conv_descriptor_data_get (se.expr);
	}
      else
	{
	  gfc_conv_expr_reference (&se, e);
	  addr = se.expr;
	}
      gfc_free_expr (e);

      tree tmp = gfc_create_var (const_ptr_type_node, "dc_addr");
      stmtblock_t inner;
      gfc_init_block (&inner);
      gfc_add_block_to_block (&inner, &se.pre);
      gfc_add_modify (&inner, tmp, fold_convert (const_ptr_type_node, addr));
      gfc_add_block_to_block (&inner, &se.post);
      tree set = gfc_finish_block (&inner);
      if (sym->attr.dummy && sym->attr.optional)
	set = build3_v (COND_EXPR, gfc_conv_expr_present (sym), set,
			build2_v (MODIFY_EXPR, tmp,
				  build_zero_cst (const_ptr_type_node)));
      gfc_add_expr_to_block (block, set);

      /* omp_default_device (OpenMP 6.0, 3.8.1).  */
      tree c = build_call_expr_loc (input_location,
				    gfor_fndecl_omp_target_is_present, 2,
				    tmp, build_int_cst (integer_type_node, -5));
      c = fold_build2 (NE_EXPR, logical_type_node, c, integer_zero_node);
      cond = (cond ? fold_build2 (TRUTH_ORIF_EXPR, logical_type_node, cond, c)
	      : c);
    }

  if (!cond)
    return logical_false_node;

  /* On the initial device, omp_target_is_present is always true.  */
  tree dev = build_call_expr_loc (input_location,
				  builtin_decl_explicit
				    (BUILT_IN_OMP_GET_DEFAULT_DEVICE), 0);
  tree host = build_call_expr_loc (input_location,
				   builtin_decl_explicit
				     (BUILT_IN_OMP_GET_INITIAL_DEVICE), 0);
  return fold_build2 (TRUTH_ANDIF_EXPR, logical_type_node,
		      fold_build2 (NE_EXPR, logical_type_node, dev, host),
		      cond);
}


static tree
dc_add_if_r (tree *tp, int *walk_subtrees, void *data)
{
  tree t = *tp;
  if (TREE_CODE (t) == OMP_TARGET || TREE_CODE (t) == OMP_PARALLEL)
    {
      tree c = build_omp_clause (EXPR_LOCATION (t), OMP_CLAUSE_IF);
      OMP_CLAUSE_IF_MODIFIER (c) = ERROR_MARK;
      OMP_CLAUSE_IF_EXPR (c) = (tree) data;
      tree *cp = (TREE_CODE (t) == OMP_TARGET ? &OMP_TARGET_CLAUSES (t)
		  : &OMP_PARALLEL_CLAUSES (t));
      while (*cp)
	cp = &OMP_CLAUSE_CHAIN (*cp);
      *cp = c;
    }
  else if (TYPE_P (t) || DECL_P (t) || CONSTANT_CLASS_P (t))
    *walk_subtrees = 0;
  return NULL_TREE;
}

/* Add an if clause with condition COND, evaluated into BLOCK, to the
   target and parallel constructs in STMT, so that, where it is false, the
   loop runs in the encountering thread.  */

static void
dc_add_if (tree stmt, tree cond, stmtblock_t *block)
{
  if (integer_nonzerop (cond))
    return;
  cond = gfc_evaluate_now (cond, block);
  walk_tree_without_duplicates (&stmt, dc_add_if_r, cond);
}


/* Return true if the DO CONCURRENT construct CODE has a REDUCE spec for an
   array.  */

static bool
dc_reduces_array (gfc_code *code)
{
  for (gfc_expr_list *el = code->ext.concur.locality[LOCALITY_REDUCE];
       el; el = el->next)
    if (el->expr->expr_type == EXPR_VARIABLE && el->expr->rank != 0)
      return true;
  return false;
}


static void
dc_reset_symtree (gfc_symtree *st, gfc_namespace *ns)
{
  if (!st)
    return;
  dc_reset_symtree (st->left, ns);
  dc_reset_symtree (st->right, ns);

  gfc_symbol *sym = st->n.sym;
  if (!sym || sym->ns != ns)
    return;
  if (sym->backend_decl && !TREE_STATIC (sym->backend_decl))
    sym->backend_decl = NULL_TREE;
  /* gfc_defer_symbol_init queues a symbol only once.  */
  sym->tlink = NULL;
}

static int
dc_reset_code_decls (gfc_code **c, int *, void *)
{
  if ((*c)->here)
    (*c)->here->backend_decl = NULL_TREE;

  if ((*c)->op == EXEC_BLOCK)
    {
      gfc_namespace *ns = (*c)->ext.block.ns;
      dc_reset_symtree (ns->sym_root, ns);
      /* The decl of a static entity, which keeps its decl, may use a
	 constant length.  */
      for (gfc_charlen *cl = ns->cl_list; cl; cl = cl->next)
	if (cl->backend_decl && TREE_CODE (cl->backend_decl) != INTEGER_CST)
	  cl->backend_decl = NULL_TREE;
      ns->proc_name->tlink = NULL;
    }
  return 0;
}

/* An entity of a BLOCK or ASSOCIATE construct and its attributes, which
   translating the construct may change.  */

struct dc_saved_attr
{
  gfc_symbol *sym;
  symbol_attribute attr;
};

static void
dc_save_symtree (gfc_symtree *st, gfc_namespace *ns,
		 vec<dc_saved_attr> *saved)
{
  if (!st)
    return;
  dc_save_symtree (st->left, ns, saved);
  dc_save_symtree (st->right, ns, saved);

  if (st->n.sym && st->n.sym->ns == ns)
    saved->safe_push ({ st->n.sym, st->n.sym->attr });
}

static int
dc_save_code_attrs (gfc_code **c, int *, void *data)
{
  if ((*c)->op == EXEC_BLOCK)
    dc_save_symtree ((*c)->ext.block.ns->sym_root, (*c)->ext.block.ns,
		     (vec<dc_saved_attr> *) data);
  return 0;
}

/* The length of a CHARACTER expression and its decl, which translating
   the expression may set.  */

struct dc_saved_cl
{
  gfc_charlen *cl;
  tree decl;
};

static int
dc_save_expr_cl (gfc_expr **ep, int *, void *data)
{
  gfc_expr *e = *ep;
  if (e->ts.type == BT_CHARACTER && e->ts.u.cl)
    ((vec<dc_saved_cl> *) data)->safe_push ({ e->ts.u.cl,
					      e->ts.u.cl->backend_decl });
  return 0;
}

/* Clear the decls that translating the body of CODE gave its labels and
   the automatic entities of its BLOCK and ASSOCIATE constructs, so that
   it can be translated again.  */

static void
dc_reset_body_decls (gfc_code *code)
{
  gfc_code_walker (&code->block->next, dc_reset_code_decls, dc_ignore_expr,
		   NULL);
}

/* What translating the body of a DO CONCURRENT construct changes, saved
   so that the body can be translated again.  */

struct dc_body_state
{
  auto_vec<dc_saved_attr> attrs;
  auto_vec<dc_saved_cl> cls;
};

/* Save into STATE what translating the body of CODE changes.  */

static void
dc_save_body (gfc_code *code, dc_body_state *state)
{
  gfc_code_walker (&code->block->next, dc_save_code_attrs, dc_ignore_expr,
		   &state->attrs);
  gfc_code_walker (&code->block->next, gfc_dummy_code_callback,
		   dc_save_expr_cl, &state->cls);
  if (code->expr1)
    gfc_expr_walker (&code->expr1, dc_save_expr_cl, &state->cls);
}

/* Undo what translating the body of CODE changed since dc_save_body
   saved STATE, so that it can be translated again.  */

static void
dc_restore_body (gfc_code *code, dc_body_state *state)
{
  /* trans_associate_var clears the ALLOCATABLE attribute of an associate
     name that it allocates.  */
  for (dc_saved_attr &s : state->attrs)
    s.sym->attr = s.attr;
  /* The decl of a static entity, which keeps its decl, may use a constant
     length.  */
  for (dc_saved_cl &s : state->cls)
    if (!s.cl->backend_decl || TREE_CODE (s.cl->backend_decl) != INTEGER_CST)
      s.cl->backend_decl = s.decl;
  dc_reset_body_decls (code);
}


/* The fewest iterations of the concurrent-controls other than the first
   for which a device runs the first control as a sequential loop in each
   of them; fewer cannot occupy a device.  */

static const unsigned dc_device_min_rows = 128;

/* Translate the DO CONCURRENT construct CODE, whose limits and steps
   dc_eval_limits evaluated to LIMITS, into an OpenMP loop on the host, or
   on a device if DEVICE.  If SEQ, the first concurrent-control is a
   sequential loop inside the collapsed others.  Set *LASTPRIVATE if the
   construct has lastprivate variables.  */

static tree
dc_trans_nest (gfc_code *code, dc_scan *scan, vec<tree> &limits,
	       vec<gfc_expr *> *limit_exprs, bool device, bool seq,
	       bool *lastprivate)
{
  gfc_forall_iterator *fa;
  gfc_code *par, *iter, *inner = NULL, *first = NULL;
  tree stmt;

  /* Build the chain of EXEC_DO nodes, one per concurrent-control, that
     the collapse walk expects.  As in the serial lowering, the last
     control is the outermost loop; index_interchange orders the controls
     for that.  The iterators alias expressions owned by CODE, except
     those in LIMIT_EXPRS; only those and the synthesized nodes are freed
     below.  */
  auto_vec<gfc_forall_iterator *> controls;
  for (fa = code->ext.concur.forall_iterator; fa; fa = fa->next)
    controls.safe_push (fa);
  int collapse = controls.length ();
  for (int k = collapse - 1; k >= 0; k--)
    {
      gfc_forall_iterator *ctl = controls[k];
      gfc_code *d = gfc_get_code (EXEC_DO);
      gfc_iterator *it = gfc_get_iterator ();

      it->index_name = true;
      it->var = ctl->var;
      it->start = dc_limit_expr (ctl->start, limits[3 * k], limit_exprs);
      it->end = dc_limit_expr (ctl->end, limits[3 * k + 1], limit_exprs);
      it->step = dc_limit_expr (ctl->stride, limits[3 * k + 2],
				limit_exprs);
      it->annot = ctl->annot;
      if (seq && k == 0)
	it->annot.ivdep = true;

      d->loc = code->loc;
      d->ext.iterator = it;
      d->block = gfc_get_code (EXEC_DO);
      d->block->loc = code->loc;

      if (inner)
	inner->block->next = d;
      else
	first = d;
      inner = d;
    }

  /* The innermost loop runs one iteration of CODE: a DO CONCURRENT
     without concurrent-controls that shares CODE's mask, body and
     locality specs, and that a CYCLE of CODE targets meanwhile.  */
  iter = gfc_get_code (EXEC_DO_CONCURRENT);
  iter->loc = code->loc;
  iter->expr1 = code->expr1;
  iter->block = code->block;
  memcpy (iter->ext.concur.locality, code->ext.concur.locality,
	  sizeof (iter->ext.concur.locality));
  inner->block->next = iter;
  dc_retarget_cycle (code->block->next, code, iter);

  /* 'parallel do simd': the SIMD part keeps the vectorization that the
     serial lowering gets from its implicit IVDEP annotation.  On a
     device, the same under 'target teams distribute', or without SIMD
     if SEQ, where the sequential loop has the annotation.  A called
     procedure or final subroutine may contain OpenMP constructs, which
     must not be encountered in a simd region (OpenMP 5.2, 10.4), so no
     SIMD then.  */
  bool simd = !seq && !scan->calls && !scan->internal_calls;
  gfc_exec_op op = (!device ? (simd ? EXEC_OMP_PARALLEL_DO_SIMD
			       : EXEC_OMP_PARALLEL_DO)
		    : simd ? EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO_SIMD
		    : EXEC_OMP_TARGET_TEAMS_DISTRIBUTE_PARALLEL_DO);

  par = gfc_get_code (op);
  par->loc = code->loc;
  par->ext.omp_clauses = dc_build_clauses (code, scan, collapse - seq,
					   device);
  if (seq)
    {
      gfc_omp_namelist *n = gfc_get_omp_namelist ();
      n->sym = controls[0]->var->symtree->n.sym;
      n->where = code->loc;
      par->ext.omp_clauses->lists[OMP_LIST_PRIVATE] = n;
    }
  par->block = gfc_get_code (op);
  par->block->loc = code->loc;
  par->block->next = first;

  gfc_omp_construct_depth++;
  if (device)
    stmt = gfc_trans_omp_target (par);
  else if (simd)
    stmt = gfc_trans_omp_parallel_do_simd (par, NULL, NULL);
  else
    stmt = gfc_trans_omp_parallel_do (par, false, NULL, NULL);
  gfc_omp_construct_depth--;
  *lastprivate = par->ext.omp_clauses->lists[OMP_LIST_LASTPRIVATE] != NULL;

  dc_retarget_cycle (code->block->next, iter, code);
  gfc_free_omp_clauses (par->ext.omp_clauses);
  free (par->block);
  free (par);
  for (gfc_code *d = first, *nextd; d; d = nextd)
    {
      nextd = d == inner ? NULL : d->block->next;
      free (d->ext.iterator);
      free (d->block);
      free (d);
    }
  free (iter);

  return stmt;
}


/* Translate the DO CONCURRENT construct CODE into an OpenMP loop on the
   host, or on a device if DEVICE.  */

static tree
dc_trans_omp (gfc_code *code, bool device)
{
  gfc_forall_iterator *fa;
  int collapse = 0, n = 0;
  stmtblock_t block;
  tree stmt;
  dc_scan scan;
  bool lastprivate;

  dc_scan_body (code, &scan);
  for (fa = code->ext.concur.forall_iterator; fa; fa = fa->next)
    collapse++;

  gfc_start_block (&block);

  auto_vec<tree> limits;
  auto_vec<gfc_expr *> limit_exprs;
  dc_eval_limits (code, &limits, &block);

  /* An index-name has the scope of the construct (F2018 19.4), so give
     each one a fresh decl, as the serial lowering does.  */
  gfc_saved_var *saved = XALLOCAVEC (gfc_saved_var, collapse);
  for (fa = code->ext.concur.forall_iterator; fa; fa = fa->next, n++)
    {
      gfc_symbol *sym = fa->var->symtree->n.sym;
      tree var = gfc_create_var (gfc_typenode_for_spec (&sym->ts), sym->name);
      gfc_shadow_sym (sym, var, &saved[n]);
    }

  /* On a device, a collapsed SIMD loop takes time for every row, every
     sequence of iterations of the first control, so it is slow where
     the first control has few iterations, but a sequential loop per row
     needs enough rows.  Choose by the number of rows.  The IVDEP
     annotation of the sequential loop would be wrong for an array
     reduction, in which several iterations may update the same
     element.  */
  tree rows = boolean_false_node;
  if (device && collapse > 1 && !dc_reduces_array (code))
    {
      auto_vec<tree> others;
      for (unsigned k = 3; k < limits.length (); k++)
	others.safe_push (limits[k]);
      rows = dc_min_iterations (others, dc_device_min_rows, &block);
    }
  if (integer_zerop (rows))
    stmt = dc_trans_nest (code, &scan, limits, &limit_exprs, device, false,
			  &lastprivate);
  else if (integer_nonzerop (rows))
    stmt = dc_trans_nest (code, &scan, limits, &limit_exprs, device, true,
			  &lastprivate);
  else
    {
      dc_body_state state;
      dc_save_body (code, &state);
      tree by_row = dc_trans_nest (code, &scan, limits, &limit_exprs, device,
				   true, &lastprivate);
      dc_restore_body (code, &state);
      /* The second translation would repeat the warnings of the first.  */
      bool inhibit = global_dc->m_inhibit_warnings;
      global_dc->m_inhibit_warnings = true;
      tree collapsed = dc_trans_nest (code, &scan, limits, &limit_exprs,
				      device, false, &lastprivate);
      global_dc->m_inhibit_warnings = inhibit;
      stmt = build3_v (COND_EXPR, rows, by_row, collapsed);
    }

  if (device)
    {
      omp_requires_mask
	= (enum omp_requires) (omp_requires_mask
			       | int (OMP_REQUIRES_TARGET_USED));

      /* Run a construct with few iterations on the host, where it is
	 faster, unless its data is on the device.  */
      tree enough = dc_min_iterations (limits, dc_device_min_iterations,
				       &block);
      if (!integer_nonzerop (enough))
	dc_add_if (stmt,
		   fold_build2 (TRUTH_ORIF_EXPR, logical_type_node, enough,
				dc_any_present (code, &scan, &block)),
		   &block);

      /* See dc_build_clauses.  */
      if (lastprivate)
	stmt = build3_v (COND_EXPR, dc_has_iterations (limits), stmt,
			 build_empty_stmt (input_location));
    }
  else
    /* A single iteration gains nothing from a team of threads.  */
    dc_add_if (stmt, dc_min_iterations (limits, 2, &block), &block);
  gfc_add_expr_to_block (&block, stmt);

  n = 0;
  for (fa = code->ext.concur.forall_iterator; fa; fa = fa->next, n++)
    gfc_restore_sym (fa->var->symtree->n.sym, &saved[n]);

  for (gfc_expr *e : limit_exprs)
    {
      gfc_symtree *st = e->symtree;
      gfc_free_expr (e);
      free (st->n.sym);
      free (st);
    }

  return gfc_finish_block (&block);
}


/* Translate the DO CONCURRENT construct CODE into an OpenMP loop on the
   host, or on a device if KIND is GFC_DC_OMP_DEVICE.  */

tree
gfc_trans_omp_do_concurrent (gfc_code *code, enum gfc_dc_to_omp kind)
{
  if (kind != GFC_DC_OMP_DEVICE || !dc_maybe_device_proc ())
    return dc_trans_omp (code, kind == GFC_DC_OMP_DEVICE);

  /* A target construct must not be encountered in a target region
     (OpenMP 5.2, 13.8), so where the procedure runs on the device, run
     the loop there as on the host.  The condition, device={kind(host)},
     resolves to a constant in each compiler, which removes the other
     branch also without optimization.  */
  dc_body_state state;
  dc_save_body (code, &state);
  tree device = dc_trans_omp (code, true);
  dc_restore_body (code, &state);
  /* The second translation would repeat the warnings of the first.  */
  bool inhibit = global_dc->m_inhibit_warnings;
  global_dc->m_inhibit_warnings = true;
  tree host = dc_trans_omp (code, false);
  global_dc->m_inhibit_warnings = inhibit;
  tree cond = build2 (OMP_TARGET_DEVICE_MATCHES, integer_type_node,
		      build_int_cst (integer_type_node,
				     (int) OMP_TRAIT_DEVICE_KIND),
		      make_trait_property (OMP_TP_NAMELIST_NODE,
					   get_identifier ("host"),
					   NULL_TREE));
  cond = build2_loc (input_location, NE_EXPR, logical_type_node, cond,
		     integer_zero_node);
  return build3_v (COND_EXPR, cond, device, host);
}
