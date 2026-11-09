/* GCC shouldn't simplify sprintf calls that use %.<precision>s where
   precision > target's INT_MAX.

   { dg-require-effective-target int32 }
   { dg-options "-O2 -Wno-format -fdump-tree-optimized" } */

typedef __SIZE_TYPE__ size_t;

#define sprintf(...) __builtin_sprintf (__VA_ARGS__)

/* strnlen is not an ISO C function.  GCC only emits calls to it when the
   program declares and uses it.  And to simplify %1234.s, GCC needs
   strnlen.  */
size_t strnlen (const char *, size_t);

size_t use_strnlen (const char *s)
{
  return strnlen (s, 4);
}

void test1 (char *d, const char *s)
{
  sprintf (d, "%.2147483648s", s);
}

void test2 (char *d, const char *s)
{
  sprintf (d, "%.*s", 2147483648U, s);
}

void test3 (char *d, const char *s)
{
  sprintf (d, "%.*s", 2147483648, s);
}

/* { dg-final { scan-tree-dump-times "sprintf" 3 "optimized" } } */
