/* PR ipa/95796 */
/* { dg-do compile } */
/* { dg-require-ifunc "" } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

__attribute__((target_clones("default", "avx2")))
static unsigned
helper (unsigned x)
{
  return 3 * x + 1;
}

__attribute__((target_clones("default", "sse4.2")))
unsigned
caller (unsigned x)
{
  return helper (x);
}

/* The caller's target_clones list does not determine which version of the
   helper the resolver would select.  Do not inline the unexpanded helper
   during early inlining and thereby bypass the resolver.  */
/* { dg-final { scan-tree-dump "= helper \\(" "optimized" } } */
