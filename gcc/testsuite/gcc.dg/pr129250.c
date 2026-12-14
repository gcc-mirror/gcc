/* PR tree-optimization/129250 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized -fexec-charset=UTF-8" } */

void kill (void);
void keep (void);

void
foo (int x)
{
  x = (x & 1) + 224;
  x = __builtin_toupper (x);
  if (x == ' ' || (x >= '0' && x <= '9') || (x >= 'a' && x <= 'z'))
    kill ();
}

void
bar (int x, int y)
{
  if (y)
    x = 'j' + (x % (unsigned) ('q' - 'j'));
  else
    x = 'A' + (x % (unsigned) ('I' - 'A'));
  x = __builtin_toupper (x);
  if ((x < 'A' || x > 'H') && (x < 'J' || x > 'P'))
    kill ();
}

void
baz (int x)
{
  if (x == 'i')
    return;
  if ((x < '0' || x > '9') && (x < 'a' || x > 'z'))
    return;
  x = __builtin_toupper (x);
  if ((x < '0' || x > '9') && (x < 'A' || x > 'H') && (x < 'J' || x > 'Z'))
    kill ();
}

void
qux (int x)
{
  x = (x & 1) + 224;
  x = __builtin_tolower (x);
  if (x == ' ' || (x >= '0' && x <= '9') || (x >= 'A' && x <= 'Z'))
    kill ();
}

void
fred (int x, int y)
{
  if (y)
    x = 'J' + (x % (unsigned) ('Q' - 'J'));
  else
    x = 'a' + (x % (unsigned) ('i' - 'a'));
  x = __builtin_tolower (x);
  if ((x < 'a' || x > 'h') && (x < 'j' || x > 'p'))
    kill ();
}

void
corge (int x)
{
  if (x == 'I')
    return;
  if ((x < '0' || x > '9') && (x < 'A' || x > 'Z'))
    return;
  x = __builtin_tolower (x);
  if ((x < '0' || x > '9') && (x < 'a' || x > 'h') && (x < 'j' || x > 'z'))
    kill ();
}

void
xyzzy (int x)
{
  x = (x & 1) + 224;
  x = __builtin_toupper (x);
  if (x == 192)
    keep ();
}

/* { dg-final { scan-tree-dump-not "kill" "optimized" } }  */
/* { dg-final { scan-tree-dump-times "keep" 1 "optimized" } } */
