/* Verify that the calls to __gcc_ltoa and __gcc_ultoa that replace sprintf
   calls with %d and %u directives are known to only write through their
   first argument and not to read any other memory, so that they neither
   clobber nor read GLOBAL, and the first store to it is dead.
   { dg-do compile }
   { dg-require-effective-target size32plus }
   { dg-options "-O2 -Wno-format -fno-printf-return-value -fdump-tree-optimized" } */

int global;
char buf[32];

void f_d (int i)
{
  global = 1;
  __builtin_sprintf (buf, "%d", i);
  global = 2;
}

void f_u (unsigned u)
{
  global = 3;
  __builtin_sprintf (buf, "%u", u);
  global = 4;
}

/* { dg-final { scan-tree-dump-not "global = \[13\];" "optimized" { target { ! llp64 } } } } */
/* { dg-final { scan-tree-dump "global = 2;" "optimized" } } */
/* { dg-final { scan-tree-dump "global = 4;" "optimized" } } */
