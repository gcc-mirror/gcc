/* PR ipa/95796 */
/* { dg-do compile } */
/* { dg-require-ifunc "" } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

template <class T>
__attribute__((target_clones("default", "sse4.2")))
static T
helper (T x)
{
  return 3 * x + 1;
}

__attribute__((target_clones("sse4.2", "default")))
unsigned
caller (unsigned x)
{
  return helper (x);
}

/* { dg-final { scan-tree-dump-not "= helper" "optimized" } } */
