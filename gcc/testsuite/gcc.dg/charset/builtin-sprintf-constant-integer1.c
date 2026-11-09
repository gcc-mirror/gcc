/* Ensure that the transformation of sprintf targeting %d where the argument is
   compile-time known works even when the execution charset differs from the
   host one.  */

/* { dg-do run } */
/* { dg-require-iconv "IBM1047" } */
/* { dg-options "-O2 -fexec-charset=IBM1047" } */

int main()
{
  char buf[6];
  __builtin_sprintf (buf, "a%db", -42);
  if (__builtin_strcmp (buf, "a-42b"))
    __builtin_abort();
  return 0;
}
