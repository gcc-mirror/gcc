/* PR target/130158 */
/* { dg-do run { target { *-*-linux* && lp64 } } } */
/* { dg-options "-O2 -mabi=sysv -fcall-used-rbx" } */

/* A function with the MS ABI must not save and restore %rbx here,
   since %rbx can hold the address of a sibcall.  */

typedef void (__attribute__((ms_abi)) *fn_t) (void);

int count;

__attribute__((ms_abi, noipa)) void
inc (void)
{
  count++;
}

__attribute__((ms_abi, noipa)) void
caller (fn_t fn)
{
  inc ();
  fn ();
}

int
main (void)
{
  caller (inc);
  if (count != 2)
    __builtin_abort ();
  return 0;
}
