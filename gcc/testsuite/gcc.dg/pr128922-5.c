/* PR c/128922 */
/* { dg-do compile } */
/* { dg-options "" } */

static int g (void);

int
f (void)
{
  int g (void);		/* { dg-message "previous declaration" } */
  auto int g (void);	/* { dg-error "declaration of .g. with no linkage follows extern declaration" } */
  /* { dg-error "nested function .g. declared but never defined" "" { target *-*-* } .-1 } */
  return g ();
}

int
h (int x)
{
  int g (void);			/* { dg-message "previous declaration" } */
  int g (void) { return x; }	/* { dg-error "declaration of .g. with no linkage follows extern declaration" } */
  return g ();
}
