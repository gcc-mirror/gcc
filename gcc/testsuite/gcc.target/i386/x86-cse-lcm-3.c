/* PR target/128483 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=x86-64-v4 -fdump-rtl-x86_cse" } */

/* The same broadcast in both arms of an if/else.  Neither copy is
   redundant, so each arm keeps its own broadcast rather than sharing
   one placed before the branch.  */

typedef long long v8di __attribute__ ((vector_size (64)));

void
foo (v8di *a, v8di *b, int c)
{
  if (c)
    *a += (v8di) {} + 7;
  else
    *b += (v8di) {} + 7;
}

/* { dg-final { scan-rtl-dump-not "Place:" "x86_cse" } } */
