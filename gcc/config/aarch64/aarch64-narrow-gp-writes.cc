/* GP register writes narrowing pass.
   Copyright The GNU Toolchain Authors.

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

#define IN_TARGET_CODE 1

#define INCLUDE_ALGORITHM
#define INCLUDE_FUNCTIONAL

#include "config.h"
#include "system.h"
#include "coretypes.h"
#include "backend.h"
#include "rtl.h"
#include "df.h"
#include "hash-map.h"
#include "rtl-ssa.h"
#include "rtlhooks-def.h"
#include "tree-pass.h"
#include "insn-attr.h"

using namespace rtl_ssa;

namespace {

/* This pass converts 64-bit (X-register) operations to 32-bit (W-register)
   operations when the upper 32 bits of the result are known to be zero.

   In AArch64, each 64-bit X register has a corresponding 32-bit W register
   that maps to its lower half.  When we can guarantee that the upper 32 bits
   are never used, we can safely narrow operations to use W registers instead.

   For example, the following code:
     uint64_t foo (uint64_t a) {
	 return (a & 255) + 3;
     }

   Without this pass, compiles to:
	and	x0, x0, 255
	add	x0, x0, 3
	ret

   But can be optimized to:
	and	x0, x0, 255
	add	w0, w0, 3
	ret

   The pass uses an RTL-SSA worklist to compute a nonzero-bit mask for
   register definitions.  When a mask changes, definitions that depend on it
   are processed again.  Once the worklist reaches a fixed point, the analysis
   is over and we can use the nonzero masks to narrow eligible SET and
   PARALLEL patterns.  */

const pass_data pass_data_narrow_gp_writes = {
  RTL_PASS,	      // type
  "narrow_gp_writes", // name
  OPTGROUP_NONE,      // optinfo_flags
  TV_MACH_DEP,	      // tv_id
  0,		      // properties_required
  0,		      // properties_provided
  0,		      // properties_destroyed
  0,		      // todo_flags_start
  TODO_df_finish,     // todo_flags_finish
};

using mask_t = unsigned HOST_WIDE_INT;

class narrow_gp_writes
{
public:
  narrow_gp_writes ();
  ~narrow_gp_writes ();

  void execute ();

  bool can_process_def_p (set_info *def) const;
  bool can_process_insn_p (insn_info *insn) const;
  bool process_def (set_info *def, bool first_pass);

  static narrow_gp_writes *get_instance ();
  mask_t lookup_nonzero_mask (set_info *def);
  insn_info *m_current_insn = nullptr;

private:
  mask_t lookup_nonzero_mask_at (set_info *def, insn_info *point,
				 bool first_pass);
  mask_t calculate_phi_mask (phi_info *phi, bool first_pass);
  mask_t calculate_insn_mask (set_info *def);
  void analyze ();

  static rtx build_narrow_src (rtx x);
  rtx build_narrow_set (insn_info *insn, rtx set);
  rtx build_narrow_parallel (insn_info *insn, rtx parallel);
  static bool try_apply_narrow_pattern (insn_info *insn, rtx new_pat);
  bool try_narrow_insn (insn_info *insn);
  void transform ();

  static narrow_gp_writes *m_instance;

  /* Map from register definitions to their nonzero bit masks.  */
  hash_map<set_info *, mask_t> m_nonzero_masks;
};

narrow_gp_writes *narrow_gp_writes::m_instance = nullptr;

narrow_gp_writes::narrow_gp_writes ()
{
  timevar_push (TV_MACH_DEP);
  calculate_dominance_info (CDI_DOMINATORS);
  df_analyze ();
  crtl->ssa = new rtl_ssa::function_info (cfun);
  m_instance = this;
}

narrow_gp_writes::~narrow_gp_writes ()
{
  m_instance = nullptr;
  crtl->ssa->perform_pending_updates ();
  delete crtl->ssa;
  crtl->ssa = nullptr;
  free_dominance_info (CDI_DOMINATORS);
  timevar_pop (TV_MACH_DEP);
}

narrow_gp_writes *
narrow_gp_writes::get_instance ()
{
  return m_instance;
}

/* Return the nonzero-bit mask for DEF.  If DEF is not in the map, assume
   that no useful mask is available and return the full mask for its mode.  */
mask_t
narrow_gp_writes::lookup_nonzero_mask (set_info *def)
{
  mask_t *mask = m_nonzero_masks.get (def);
  return mask ? *mask : GET_MODE_MASK (def->mode ());
}

/* Return true if INSN can be analyzed for nonzero bits.  */
bool
narrow_gp_writes::can_process_insn_p (insn_info *insn) const
{
  return insn->can_be_optimized () && !insn->is_asm () && !insn->is_jump ()
	 && !insn->has_pre_post_modify ();
}

/* If DEF_MODE is narrower than USE_MODE, RTL semantics say the
   upper bits are undefined, so treat them conservatively as potentially
   nonzero.  */
static mask_t
adjust_mask_for_use_mode (mask_t mask, machine_mode def_mode,
			  machine_mode use_mode)
{
  if (maybe_lt (GET_MODE_SIZE (def_mode), GET_MODE_SIZE (use_mode)))
    mask |= ~GET_MODE_MASK (def_mode);
  return mask;
}

/* RTL hooks callback for computing nonzero bits of registers.
   Updates NONZERO with the tracked nonzero bits for register X.  */
rtx
reg_nonzero_bits_for_narrow_gp_writes (const_rtx x, scalar_int_mode xmode,
				       scalar_int_mode, mask_t *nonzero)
{
  narrow_gp_writes *pass = narrow_gp_writes::get_instance ();
  insn_info *insn = pass->m_current_insn;
  if (!insn)
    return NULL_RTX;

  use_info *use = find_access (insn->uses (), REGNO (x));
  if (!use)
    return NULL_RTX;
  /* Since, find_access searches only by regno, ignore the result if its mode
     does not match XMODE.  */
  if (use->mode () != xmode)
    return NULL_RTX;
  set_info *reaching_def = use->def ();
  if (!reaching_def)
    return NULL_RTX;

  mask_t def_mask = pass->lookup_nonzero_mask (reaching_def);
  *nonzero &= adjust_mask_for_use_mode (def_mask, reaching_def->mode (),
					use->mode ());
  return NULL_RTX;
}

/* Return true if DEF is a GP-register definition that can be analyzed.  */
bool
narrow_gp_writes::can_process_def_p (set_info *def) const
{
  return GP_REGNUM_P (def->regno ());
}

/* Return the nonzero-bit mask for DEF when computing a mask at POINT.
   During FIRST_PASS, definitions at or after POINT have not been processed yet,
   so optimistically assume that they are zero.  */
mask_t
narrow_gp_writes::lookup_nonzero_mask_at (set_info *def, insn_info *point,
					  bool first_pass)
{
  if (first_pass && *def->insn () >= *point)
    return 0;
  return lookup_nonzero_mask (def);
}

/* Compute PHI's nonzero bit mask by ORing its input masks.  If an input
   cannot be analyzed, return the full mode mask.  */
mask_t
narrow_gp_writes::calculate_phi_mask (phi_info *phi, bool first_pass)
{
  mask_t phi_mode_mask = GET_MODE_MASK (phi->mode ());
  mask_t combined_mask = 0;
  for (use_info *phi_arg : phi->inputs ())
    {
      set_info *def = phi_arg->def ();
      if (!def
	  || (!def->insn ()->is_phi () && !can_process_insn_p (def->insn ())))
	return phi_mode_mask;
      mask_t def_mask = lookup_nonzero_mask_at (def, phi->insn (), first_pass);
      combined_mask |= adjust_mask_for_use_mode (def_mask, def->mode (),
						 phi->mode ());
      if ((combined_mask & phi_mode_mask) == phi_mode_mask)
	return phi_mode_mask;
    }
  return combined_mask & phi_mode_mask;
}

/* Compute DEF's nonzero bit mask by calling nonzero_bits on its source.

   The nonzero_bits hook provided by this pass uses m_current_insn.
   The hook is installed throughout the pass duration, so it may be
   called even later (eg. through simplify_gen_binary).
   Clear m_current_insn so those queries do not result in the hook making
   decisions based on a stale m_current_insn.  */
mask_t
narrow_gp_writes::calculate_insn_mask (set_info *def)
{
  insn_info *insn = def->insn ();
  rtx set = simple_regno_set (PATTERN (insn->rtl ()), def->regno ());
  if (!set)
    return GET_MODE_MASK (def->mode ());

  m_current_insn = insn;
  rtx set_src = SET_SRC (set);
  rtx set_dst = SET_DEST (set);
  mask_t mask = nonzero_bits (set_src, GET_MODE (set_dst));
  m_current_insn = nullptr;
  return mask;
}

/* Compute DEF's nonzero-bit mask.

   During FIRST_PASS, assume an optimistic zero mask for DEF.  On later visits,
   use its stored mask, or the full mode mask if DEF is not in the map.

   Store the new mask unless it is the full mode mask. In that case, remove the
   entry (since a missing entry represents the full mode mask.)

   Return true if the new mask differs from the previous mask, so that the
   definitions that use DEF can be processed again.  */
bool
narrow_gp_writes::process_def (set_info *def, bool first_pass)
{
  mask_t old_mask = lookup_nonzero_mask_at (def, def->insn (), first_pass);

  phi_info *phi = dyn_cast<phi_info *> (def);
  if (dump_file && (dump_flags & TDF_DETAILS))
    {
      if (phi)
	{
	  fprintf (dump_file, "Processing phi:\n");
	  dump (dump_file, phi);
	}
      else
	{
	  fprintf (dump_file, "\nProcessing insn:\n");
	  dump (dump_file, def->insn ());
	}
    }

  mask_t new_mask
    = phi ? calculate_phi_mask (phi, first_pass) : calculate_insn_mask (def);
  new_mask |= old_mask;

  /* Store an actual zero mask during FIRST_PASS.  Otherwise, later lookups
     would find no entry and return the full mode mask instead.  */
  if (first_pass && new_mask == 0)
    {
      m_nonzero_masks.put (def, 0);
      return false;
    }

  if (new_mask == old_mask)
    return false;

  mask_t mode_mask = GET_MODE_MASK (def->mode ());
  if ((new_mask & mode_mask) == mode_mask)
    m_nonzero_masks.remove (def);
  else
    m_nonzero_masks.put (def, new_mask);
  return true;
}

/* Compute nonzero bit masks for the selected definitions using an iterative
   worklist.  */
void
narrow_gp_writes::analyze ()
{
  def_propagation propagation;
  propagation.propagate (*this);
}

/* Build an SImode equivalent for the lower 32 bits of X.  Return NULL_RTX if
   this is not supported.  */
rtx
narrow_gp_writes::build_narrow_src (rtx x)
{
  rtx op = lowpart_subreg (SImode, x, DImode);
  rtx_code code = GET_CODE (op);

  /* If the generic lowpart logic simplifies it then use that.
     If it just results in wrapping X in a subreg or truncate then try harder
     below.  */
  if (code == SUBREG && subreg_lowpart_p (op)
      && GET_MODE (SUBREG_REG (op)) == DImode)
    op = SUBREG_REG (op);
  else if (code == TRUNCATE && GET_MODE (XEXP (op, 0)) == DImode)
    op = XEXP (op, 0);
  else
    return op;

  code = GET_CODE (op);
  switch (code)
    {
    case AND:
    case IOR:
    case XOR:
    case ASHIFT:
      {
	rtx op0 = build_narrow_src (XEXP (op, 0));
	rtx op1 = build_narrow_src (XEXP (op, 1));
	if (!op0 || !op1)
	  return NULL_RTX;
	return simplify_gen_binary (code, SImode, op0, op1);
      }

    case IF_THEN_ELSE:
      {
	rtx trueop = build_narrow_src (XEXP (op, 1));
	rtx falseop = build_narrow_src (XEXP (op, 2));
	if (!trueop || !falseop)
	  return NULL_RTX;
	return simplify_gen_ternary (code, SImode, GET_MODE (XEXP (op, 0)),
				     XEXP (op, 0), trueop, falseop);
      }

    default:
      return NULL_RTX;
    }
}

/* Build an equivalent replacement for SET in INSN using an SImode
   operation.  Return NULL_RTX if SET cannot be narrowed.  */
rtx
narrow_gp_writes::build_narrow_set (insn_info *insn, rtx set)
{
  set_info *sinfo = single_set_info (insn);
  if (!sinfo)
    return NULL_RTX;
  rtx dst = SET_DEST (set);
  rtx src = SET_SRC (set);
  if (!REG_P (dst) || !GP_REGNUM_P (REGNO (dst)))
    return NULL_RTX;
  gcc_checking_assert (sinfo->regno () == REGNO (dst));

  if (GET_MODE (dst) != DImode)
    return NULL_RTX;

  /* Skip sources that would get simplified to the original instruction
     after zero extending to DImode and using simplify_gen_unary.  */
  if (CONST_INT_P (src) || GET_CODE (src) == ZERO_EXTEND)
    return NULL_RTX;

  /* If mask overlaps with top 32 bits we can't narrow.  */
  mask_t mask = lookup_nonzero_mask (sinfo);
  if (~GET_MODE_MASK (SImode) & mask)
    {
      if (dump_file)
	fprintf (dump_file,
		 "Cannot narrow insn %d: mask " HOST_WIDE_INT_PRINT_HEX "\n",
		 INSN_UID (insn->rtl ()), mask);
      return NULL_RTX;
    }

  rtx narrowed_src = build_narrow_src (src);
  if (!narrowed_src)
    return NULL_RTX;

  /* Wrap the narrowed source in a ZERO_EXTEND back to DImode.  RTL
     semantics say that an SImode write leaves the upper 32 bits undefined,
     but on AArch64 writing a W register zeros them.  Without the
     ZERO_EXTEND a later pass could see that the SImode result matches the
     lower 32 bits, delete the write as redundant, and silently lose the
     upper-bit clearing.

     Use simplify_gen_unary so that the result is in canonical form.  */
  rtx simplified_src
    = simplify_gen_unary (ZERO_EXTEND, DImode, narrowed_src, SImode);

  /* If the simplified result is identical to the original source before
     narrowing, skip further processing.  */
  if (rtx_equal_p (simplified_src, src))
    {
      if (dump_file)
	fprintf (dump_file,
		 "Simplification reproduced original, "
		 "skipping insn %d\n",
		 INSN_UID (insn->rtl ()));
      return NULL_RTX;
    }

  if (dump_file)
    {
      fprintf (dump_file, "Can narrow insn %d:\n", INSN_UID (insn->rtl ()));
      print_rtl_single (dump_file, insn->rtl ());
    }

  return gen_rtx_SET (dst, simplified_src);
}

/* Build an equivalent replacement for PARALLEL in INSN by narrowing the
   expressions in its CC set and register set.  Return NULL_RTX if
   they cannot be narrowed.  */
rtx
narrow_gp_writes::build_narrow_parallel (insn_info *insn, rtx parallel)
{
  if (GET_CODE (parallel) != PARALLEL || XVECLEN (parallel, 0) != 2)
    return NULL_RTX;

  rtx cmp_set = XVECEXP (parallel, 0, 0);
  rtx set = XVECEXP (parallel, 0, 1);
  if (GET_CODE (cmp_set) != SET || GET_CODE (set) != SET)
    return NULL_RTX;

  if (!REG_P (SET_DEST (cmp_set)) || REGNO (SET_DEST (cmp_set)) != CC_REGNUM
      || GET_CODE (SET_SRC (cmp_set)) != COMPARE)
    return NULL_RTX;

  rtx set_src = SET_SRC (set);
  rtx set_dst = SET_DEST (set);
  if (!REG_P (set_dst) || !GP_REGNUM_P (REGNO (set_dst)))
    return NULL_RTX;

  if (GET_MODE (set_dst) != DImode)
    return NULL_RTX;

  /* Skip sources that would get simplified to the original instruction
     after zero extending to DImode and using simplify_gen_unary.  */
  if (CONST_INT_P (set_src) || GET_CODE (set_src) == ZERO_EXTEND)
    return NULL_RTX;

  def_info *def = find_access (insn->defs (), REGNO (set_dst));
  set_info *sinfo = dyn_cast<set_info *> (def);
  if (!sinfo)
    return NULL_RTX;

  rtx cmp_op0 = XEXP (SET_SRC (cmp_set), 0);
  rtx cmp_op1 = XEXP (SET_SRC (cmp_set), 1);
  if (cmp_op1 != CONST0_RTX (DImode) || !rtx_equal_p (set_src, cmp_op0))
    return NULL_RTX;

  mask_t mask = lookup_nonzero_mask (sinfo);

  /* CC_Zmode tests the Z flag, which is unaffected by narrowing as long as
     the upper 32 bits are known zero.

     CC_NZmode and CC_NZVmode also test the N flag.  Narrowing moves the
     sign bit from bit 63 to bit 31, so if bit 31 could be set, narrowing
     would flip N from 0 to 1.  We therefore require bit 31 to be zero
     as well.

     allowed_mask describes which bits are allowed to be nonzero for
     narrowing to be safe.  */
  machine_mode cc_mode = GET_MODE (SET_SRC (cmp_set));
  mask_t allowed_mask = 0;
  if (cc_mode == CC_Zmode)
    allowed_mask = GET_MODE_MASK (SImode);
  else if (cc_mode == CC_NZmode || cc_mode == CC_NZVmode)
    allowed_mask = GET_MODE_MASK (SImode) >> 1;
  else
    return NULL_RTX;

  if (mask & ~allowed_mask)
    {
      if (dump_file)
	fprintf (dump_file,
		 "Cannot narrow insn %d: mask " HOST_WIDE_INT_PRINT_HEX "\n",
		 INSN_UID (insn->rtl ()), mask);
      return NULL_RTX;
    }

  rtx narrowed_src = build_narrow_src (set_src);
  if (!narrowed_src)
    return NULL_RTX;

  /* Same as build_narrow_set: wrap in ZERO_EXTEND via simplify_gen_unary for
     canonical form, and bail out if the result reproduces the original.  */
  rtx simplified_src
    = simplify_gen_unary (ZERO_EXTEND, DImode, narrowed_src, SImode);

  if (rtx_equal_p (simplified_src, set_src))
    {
      if (dump_file)
	fprintf (dump_file,
		 "Simplification reproduced original, "
		 "skipping insn %d\n",
		 INSN_UID (insn->rtl ()));
      return NULL_RTX;
    }

  rtx new_set = gen_rtx_SET (set_dst, simplified_src);
  rtx new_cmp_set
    = gen_rtx_SET (SET_DEST (cmp_set),
		   gen_rtx_COMPARE (cc_mode, copy_rtx (narrowed_src),
				    CONST0_RTX (SImode)));
  return gen_rtx_PARALLEL (VOIDmode, gen_rtvec (2, new_cmp_set, new_set));
}

/* Attempt to replace INSN's pattern with NEW_PAT.  Return true if the
   replacement was successful.  */
bool
narrow_gp_writes::try_apply_narrow_pattern (insn_info *insn, rtx new_pat)
{
  int insn_uid = INSN_UID (insn->rtl ());
  if (dump_file)
    {
      fprintf (dump_file, "Trying to narrow insn %d:\n", insn_uid);
      print_rtl_single (dump_file, insn->rtl ());
      fprintf (dump_file, "with new pattern:\n");
      print_rtl_single (dump_file, new_pat);
    }

  auto attempt = crtl->ssa->new_change_attempt ();
  rtl_ssa::insn_change change (insn);
  rtx_insn *rtl = insn->rtl ();
  insn_change_watermark watermark;
  validate_change (rtl, &PATTERN (rtl), new_pat, 1);

  if (!rtl_ssa::recog (attempt, change))
    {
      if (dump_file)
	fprintf (dump_file,
		 "Narrowed pattern not recognised for insn %d, skipping\n",
		 insn_uid);
      return false;
    }

  if (!rtl_ssa::change_is_worthwhile (change))
    {
      if (dump_file)
	fprintf (dump_file,
		 "Narrowed pattern not worthwhile for insn %d, skipping\n",
		 insn_uid);
      return false;
    }

  confirm_change_group ();
  crtl->ssa->change_insn (change);
  if (dump_file)
    {
      fprintf (dump_file, "Successfully narrowed insn %d:\n", insn_uid);
      print_rtl_single (dump_file, new_pat);
    }
  return true;
}

/* Try to narrow INSN using the computed nonzero bit masks.  Return true
   if a narrowed replacement is successfully applied.  */
bool
narrow_gp_writes::try_narrow_insn (insn_info *insn)
{
  if (!can_process_insn_p (insn) || insn->has_volatile_refs ())
    return false;

  /* Let replacement simplification use the masks for INSN's reaching defs.  */
  m_current_insn = insn;
  rtx new_pat;
  if (auto set = single_set (insn->rtl ()))
    new_pat = build_narrow_set (insn, set);
  else
    new_pat = build_narrow_parallel (insn, PATTERN (insn->rtl ()));

  /* Stop using INSN's facts before validating or applying the change.  */
  m_current_insn = nullptr;

  if (!new_pat)
    return false;

  return try_apply_narrow_pattern (insn, new_pat);
}

/* Narrow eligible instructions using the computed nonzero bit masks.  */
void
narrow_gp_writes::transform ()
{
  unsigned HOST_WIDE_INT narrowed = 0;
  for (auto ebb : crtl->ssa->ebbs ())
    for (insn_info *insn : ebb->nondebug_insns ())
      if (try_narrow_insn (insn))
	narrowed++;

  if (dump_file)
    fprintf (dump_file,
	     "Narrowed " HOST_WIDE_INT_PRINT_UNSIGNED " instructions\n",
	     narrowed);
}

void
narrow_gp_writes::execute ()
{
  auto previous_hook = rtl_hooks.reg_nonzero_bits;
  rtl_hooks.reg_nonzero_bits = reg_nonzero_bits_for_narrow_gp_writes;
  analyze ();
  transform ();
  rtl_hooks.reg_nonzero_bits = previous_hook;
}

class pass_narrow_gp_writes : public rtl_opt_pass
{
public:
  pass_narrow_gp_writes (gcc::context *ctxt)
    : rtl_opt_pass (pass_data_narrow_gp_writes, ctxt)
  {}

  bool gate (function *) final override
  {
    /* aarch64_narrow_gp_writes takes three values:
       0: explicitly disabled by -mno-narrow-gp-writes.
       1: explicitly enabled by -mnarrow-gp-writes.
       2: default (Init(2)), enabled only if tuning flags request it.  */
    if (optimize < 2 || !aarch64_narrow_gp_writes)
      return false;

    return aarch64_narrow_gp_writes == 1
	   || (aarch64_tune_params.extra_tuning_flags
	       & AARCH64_EXTRA_TUNE_NARROW_GP_WRITES);
  }

  unsigned int execute (function *) final override
  {
    narrow_gp_writes ().execute ();
    return 0;
  }
};

} // namespace

/* Create a new narrow GP writes pass instance.  */

rtl_opt_pass *
make_pass_narrow_gp_writes (gcc::context *ctxt)
{
  return new pass_narrow_gp_writes (ctxt);
}
