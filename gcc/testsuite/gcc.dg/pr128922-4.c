/* PR c/128922 */
/* { dg-do compile } */
/* { dg-options "" } */

int
f (void)
{
  extern inline int g (void) { return 1; }	/* { dg-error "nested function .g. declared .extern." } */
  return g ();
}

int
h (int x)
{
  extern inline __attribute__ ((gnu_inline)) int g (void) { return 1; }	/* { dg-error "nested function .g. declared .extern." } */
  /* { dg-message "previous definition" "" { target *-*-* } .-1 } */
  int g (void) { return x; }	/* { dg-error "redefinition of .g." } */
  return g ();
}

int
k (void)
{
  extern _Thread_local inline int g (void) { return 1; }	/* { dg-error "nested function .g. declared .extern." } */
  /* { dg-error "function definition declared ._Thread_local." "" { target *-*-* } .-1 } */
  return g ();
}

int
m (int x)
{
  extern __thread inline __attribute__ ((gnu_inline)) int g (void) { return 1; }	/* { dg-error "nested function .g. declared .extern." } */
  /* { dg-error "function definition declared .__thread." "" { target *-*-* } .-1 } */
  /* { dg-message "previous definition" "" { target *-*-* } .-2 } */
  int g (void) { return x; }	/* { dg-error "redefinition of .g." } */
  return g ();
}
