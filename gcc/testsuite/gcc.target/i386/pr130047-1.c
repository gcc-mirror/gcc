/* PR target/130047 */
/* { dg-do assemble { target { ! x32 } } } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -mbranch-cost=5" } */

extern __thread int t1 __attribute__((tls_model("initial-exec")));

long
f (int c, long *p)
{
  char *tp = (char *) __builtin_thread_pointer ();
  return c ? (char *) &t1 - tp : *p;
}
