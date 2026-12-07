/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu -fexceptions -fno-reorder-blocks-and-partition" } */

__thread int t;
extern void may_throw (void);
extern void use_tls (int *);

static inline void
cl (int *p)
{
  if (*p)
    use_tls (&t);
  else
    t = 1;
}

/* In the cleanup landing pad, %rax holds the exception pointer and %rdx
   is unused.  The TLS call must go in the landing pad, after %rax is
   saved.  */

void
foo (int c)
{
  int x __attribute__((cleanup (cl))) = c;
  may_throw ();
  __builtin_unreachable ();
}

/* { dg-final { scan-assembler "call\[^\n\]*may_throw\[^\n\]*\n(\[^\n\]*\n)*?\[^\n\]*mov\[^\n\]*rax\[^\n\]*\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
