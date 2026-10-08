/* PR ipa/95796 */
/* { dg-do compile } */
/* { dg-require-ifunc "" } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

__attribute__((target_clones("default", "sse4.2")))
static unsigned
helper (unsigned x)
{
  return 3 * x + 1;
}

__attribute__((target_clones("sse4.2", "default")))
unsigned
caller (unsigned x)
{
  return helper (x);
}

/* Both callers should inline the matching helper, despite the different
   order of the target_clones arguments.  */
/* { dg-final { scan-tree-dump-not "= helper" "optimized" } } */
