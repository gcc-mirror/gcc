/* PR c/128922 */
/* { dg-do compile } */
/* { dg-options "-Wreturn-local-addr" } */
/* { dg-require-effective-target trampolines } */

typedef int (*fun_t) (void);

fun_t
f (int x)
{
  int g (void) { return x; }
  auto int g (void);
  static fun_t p = g;	/* { dg-error "initializer element is not constant" } */
  return g;		/* { dg-warning "function returns address of nested function referencing local context" } */
}

fun_t
h (void)
{
  int g (void) { return 1; }
  auto int g (void);
  static fun_t p = g;
  return g;
}

int
k (int x)
{
  int g (void) { return x; }	/* { dg-message "previous definition" } */
  auto int g (void);
  int g (void) { return 2; }	/* { dg-error "redefinition of .g." } */
  return g ();
}
