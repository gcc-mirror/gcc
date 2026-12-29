/* PR target/130047 */
/* { dg-do run { target { ia32 && *-*-linux* } } } */
/* { dg-options "-O2 -mbranch-cost=5 -fno-pic -no-pie -fno-plt" } */

extern void abort (void);
typedef void (*fn_t) (void);

__attribute__((noipa)) fn_t
f (int c, fn_t *p)
{
  return c ? abort : *p;
}

int
main (void)
{
  fn_t p = 0;
  if (f (1, &p) != abort)
    abort ();
}
