/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-modref -fdump-tree-optimized" } */

/* Verify that unknown-offset jump functions originating from maybe_null
   builtins do not cause ipa-modref to attribute or drop stores of a
   -fno-delete-null-pointer-checks callee that may legitimately access
   address 0.  */

__attribute__ ((noinline, optimize ("-fno-delete-null-pointer-checks")))
static void
write_byte (char *p)
{
  *p = 42;
}

__attribute__ ((noinline, pure, optimize ("-fno-delete-null-pointer-checks")))
static int
read_zero (void)
{
  return *(char *) 0;
}

__attribute__ ((noinline))
static void
middle (char *buf, int c)
{
  write_byte (__builtin_strchr (buf, c));
}

int
test_direct (int c)
{
  char local_buf[16] = "abc";
  int a = read_zero ();
  middle (local_buf, c);
  int b = read_zero ();
  return a + b;
}

/* { dg-final { scan-ipa-dump "Propagated modref for middle/\[^\n\]*\n(?:\[^\n\]+\n)*?  Global memory written" "modref" } } */
/* { dg-final { scan-tree-dump-times "= read_zero \\(\\)" 2 "optimized" } } */
