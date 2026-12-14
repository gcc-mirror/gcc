/* Verify that switch conversion arrays ('CSWTCH') created in offloaded
   functions work, in particular, if there are several identical ones.  */

/* See also '../libgomp.c-c++-common/target-cswtch-1.c'.  */

/* A 'switch', to be instantiated multiple times, resulting in identical
   'CSWTCH' arrays, 'DECL_MERGEABLE', so may end up with the same host address.

   { dg-additional-options -ftree-switch-conversion }
   { dg-additional-options -fdump-tree-switchconv }
   { dg-additional-options -save-temps }

   { dg-final { scan-tree-dump-times {Switch converted} 2 switchconv { target __OPTIMIZE__ } } }

   Check that also for offloaded functions we get the same host-side handling
   as, for example, 'gcc.dg/tree-ssa/cswtch-6.c', gcc.dg/tree-ssa/cswtch-7.c'.
   { dg-final { scan-assembler {(?n)^\s*\.section\s+\.rodata\.cst[^\n]+\n(\s*\.(align|size|type)\s+[^\n]+\n)*CSWTCH\S*:} { target { elf && __OPTIMIZE__ } xfail { { sparc*-*-* && solaris_as } || { hppa*-*-hpux* } } } } }

   Check that the 'CSWTCH'es aren't entered into the offload variable table
   ('omp declare target' with 'local' clause); otherwise, we'd run into
   'libgomp: Duplicate node' when loading the offload image.
   (Do a 'canary' positive check first, to ascertain that we're using the
   correct pattern in the following 'CSWTCH' negative check.)
   { dg-final { scan-assembler {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+canary} { target offloading_enabled } } }
   { dg-final { scan-assembler-not {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+CSWTCH} { target offloading_enabled } } } */

#define FIB_SWITCH(X, R) \
  switch (X) \
    { \
    case 0: R = 0; break; \
    case 1: R = 1; break; \
    case 2: R = 1; break; \
    case 3: R = 2; break; \
    case 4: R = 3; break; \
    case 5: R = 5; break; \
    case 6: R = 8; break; \
    case 7: R = 13; break; \
    default: R = -1; break; \
    }

int canary;
#pragma acc declare create(canary)

static int
fib (int n)
{
  return n < 2 ? n : fib (n - 1) + fib (n - 2);
}

int
main ()
{
  for (int x = -2; x < 10; ++x)
    {
      int r1, r2;

      #pragma acc serial copyout(r1)
      /* { dg-bogus {using 'vector_length \(32\)', ignoring 1} {} { target openacc_nvidia_accel_selected xfail *-*-* } .-1 } */
      {
	int r;
	FIB_SWITCH (x, r)
	r1 = r;
      }

      #pragma acc serial copyout(r2)
      /* { dg-bogus {using 'vector_length \(32\)', ignoring 1} {} { target openacc_nvidia_accel_selected xfail *-*-* } .-1 } */
      {
	int r;
	FIB_SWITCH (x, r)
	r2 = r;
      }

      int r_expected = (x >= 0 && x <= 7) ? fib (x) : -1;
      if (r1 != r_expected
	  || r2 != r_expected)
	__builtin_abort ();
    }

  return 0;
}
