// RTL SSA definition propagation                                  -*- C++ -*-
// Copyright The GNU Toolchain Authors.
//
// This file is part of GCC.
//
// GCC is free software; you can redistribute it and/or modify it under
// the terms of the GNU General Public License as published by the Free
// Software Foundation; either version 3, or (at your option) any later
// version.
//
// GCC is distributed in the hope that it will be useful, but WITHOUT ANY
// WARRANTY; without even the implied warranty of MERCHANTABILITY or
// FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
// for more details.
//
// You should have received a copy of the GNU General Public License
// along with GCC; see the file COPYING3.  If not see
// <http://www.gnu.org/licenses/>.

namespace rtl_ssa {

/* Propagate information through RTL-SSA definitions until a fixed point is
   reached.

   This runs in two phases:

   1. Visit every eligible definition once, in reverse postorder.  When a result
      changes, enqueue only the affected definitions that the scan has already
      passed (since the scan will reach the rest of the definitions anyway).

   2. Process the worklist.  Each time a result changes, enqueue every
      affected definition.  Continue until the worklist is empty.

   A definition is "affected" by a change if it is defined by a phi or insn
   that uses the changed result.

   CLIENT must provide:

   - can_process_insn_p (INSN): return true if INSN's definitions are candidates
     for processing.

   - can_process_def_p (DEF): return true if DEF itself can be processed.

   - process_def (DEF, FIRST_PASS): process DEF.  Return true if its result
     changed, meaning that the definitions that use it must be revisited.

     FIRST_PASS is true during the initial RPO walk.  */

class def_propagation
{
  unsigned int m_worklist_head = 0;
  auto_vec<set_info *> m_worklist;
  hash_set<set_info *> m_on_worklist;

  void enqueue (set_info *def);
  set_info *dequeue ();
  template <typename Client>
  void enqueue_affected_defs (set_info *changed_def, Client &client,
			      bool first_pass);
  template <typename Client>
  void process_def (set_info *def, Client &client, bool first_pass);
  template <typename Client>
  void maybe_process_def (def_info *def, Client &client, bool first_pass);

public:
  template <typename Client> void propagate (Client &client);
};

/* Remove and return the oldest definition on the worklist.  */
inline set_info *
def_propagation::dequeue ()
{
  set_info *def = m_worklist[m_worklist_head++];
  m_on_worklist.remove (def);
  return def;
}

/* Add DEF to the end of the worklist (unless already present).  */
inline void
def_propagation::enqueue (set_info *def)
{
  if (!m_on_worklist.add (def))
    m_worklist.safe_push (def);
}

/* Enqueue defs affected by CHANGED_DEF in the following way:

   FIRST_PASS is true:
   - Nondebug insn uses of CHANGED_DEF will show up later during the RPO scan,
     so these need not be enqueued.
   - A phi can come before CHANGED_DEF if the def is used along a back edge.
     Therefore, enqueue phis that are at or before CHANGED_DEF.

   FIRST_PASS is false:
   - Enqueue all affected definitions.  */
template <typename Client>
void
def_propagation::enqueue_affected_defs (set_info *changed_def, Client &client,
					bool first_pass)
{
  if (!first_pass)
    for (use_info *use : changed_def->nondebug_insn_uses ())
      {
	insn_info *user = use->insn ();
	if (!client.can_process_insn_p (user))
	  continue;

	for (def_info *def : user->defs ())
	  {
	    set_info *set = dyn_cast<set_info *> (def);
	    if (set && client.can_process_def_p (set))
	      enqueue (set);
	  }
      }

  insn_info *changed_insn = changed_def->insn ();
  for (use_info *use : changed_def->phi_uses ())
    {
      phi_info *phi = use->phi ();
      if (first_pass && *phi->insn () > *changed_insn)
	continue;
      if (client.can_process_def_p (phi))
	enqueue (phi);
    }
}

/* Ask CLIENT to process DEF.  If its result changes, enqueue the affected
   defs.

   FIRST_PASS is true during the initial RPO scan and false when revisiting a
   definition from the worklist.  */
template <typename Client>
void
def_propagation::process_def (set_info *def, Client &client, bool first_pass)
{
  if (client.process_def (def, first_pass))
    enqueue_affected_defs (def, client, first_pass);
}

/* Process DEF if it is a set that CLIENT can handle.  */
template <typename Client>
void
def_propagation::maybe_process_def (def_info *def, Client &client,
				    bool first_pass)
{
  set_info *set = dyn_cast<set_info *> (def);
  if (set && client.can_process_def_p (set))
    process_def (set, client, first_pass);
}

/* Process eligible definitions in RPO, then revisit affected defs until the
   worklist is empty.  */
template <typename Client>
void
def_propagation::propagate (Client &client)
{
  for (ebb_info *ebb : crtl->ssa->ebbs ())
    {
      for (phi_info *phi : ebb->phis ())
	maybe_process_def (phi, client, true);

      for (insn_info *insn : ebb->nondebug_insns ())
	{
	  if (!client.can_process_insn_p (insn))
	    continue;
	  for (def_info *def : insn->defs ())
	    maybe_process_def (def, client, true);
	}
    }

  while (m_worklist_head < m_worklist.length ())
    process_def (dequeue (), client, false);
}
} // namespace rtl_ssa
