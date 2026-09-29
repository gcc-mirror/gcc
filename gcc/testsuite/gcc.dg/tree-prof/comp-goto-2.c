/* { dg-require-effective-target label_values } */
/* { dg-require-effective-target indirect_jumps } */
/* { dg-options "-O2 -fdump-ipa-profile -fdump-tree-rebuild_frequencies1-details -fdump-rtl-compgotos" } */

/* The edges of a factored computed goto cannot be instrumented.  Their
   counts must be recovered from the profile, or the measured counts of the
   whole dispatch loop are lost.  op_inc is also reached by a normal edge.  */

enum { OP_INC, OP_DEC, OP_JNZ, OP_HALT };

__attribute__ ((noipa)) long
run (const unsigned char *pc, long n)
{
  static void *const labels[] = { &&op_inc, &&op_dec, &&op_jnz, &&op_halt };
  long acc = 0;
  goto *labels[*pc];
 op_inc:
  acc++;
  pc++;
  goto *labels[*pc];
 op_dec:
  n--;
  pc++;
  goto *labels[*pc];
 op_jnz:
  if (n)
    {
      pc -= 2;
      goto op_inc;
    }
  pc++;
  goto *labels[*pc];
 op_halt:
  return acc;
}

static const unsigned char prog[] = { OP_INC, OP_DEC, OP_JNZ, OP_HALT };

int
main (void)
{
  for (int i = 0; i < 10; i++)
    if (run (prog, 1000) != 1000)
      __builtin_abort ();
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump-times "Computed goto edge from \[0-9\]+ to \[0-9\]+, count: \[1-9\]" 4 "profile" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "marked unlikely by (forward|backward) prop" "rebuild_frequencies1" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "Profile is inconsistent" "rebuild_frequencies1" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump "Function flags: count:10 \\(precise\\)" "profile" } } */
/* { dg-final-use-not-autofdo { scan-rtl-dump "Duplicating computed goto" "compgotos" { target { aarch64*-*-* || x86_64-*-* } } } } */
