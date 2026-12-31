/* PR target/130157 */
/* { dg-do run { target { *-*-linux* && lp64 } } } */
/* { dg-options "-O2 -mabi=sysv" } */

/* FN is live across a call, so it prefers a register that the MS ABI
   preserves.  */

#define MS_ABI __attribute__((ms_abi, noipa))

typedef long (__attribute__((ms_abi)) *fn_t) (long, long);
typedef void (__attribute__((ms_abi)) *vfn_t) (void);

int count;

MS_ABI void
inc (void)
{
  count++;
}

MS_ABI long
callee (long a, long b)
{
  return a * 10 + b;
}

MS_ABI long
caller (long a, long b, fn_t fn)
{
  inc ();
  return fn (a + 1, b);
}

MS_ABI void
void_caller (vfn_t fn)
{
  inc ();
  fn ();
}

int
main (void)
{
  if (caller (1, 2, callee) != 22)
    __builtin_abort ();
  void_caller (inc);
  if (count != 3)
    __builtin_abort ();
  return 0;
}
