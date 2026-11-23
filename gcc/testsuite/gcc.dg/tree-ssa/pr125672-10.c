/* PR tree-optimization/125672 */
/* { dg-do run } */
/* { dg-options "-O2 -fgimple -fdump-tree-mergediam-details" } */

/* The earlier diamond is a half diamond whose arm is not empty.  */

[[gnu::noipa]]
int __GIMPLE (ssa,startwith("mergediam"))
f (int c, int a, int b, int p, int q, int * o)
{
  int x;
  int y;
  int _1;
  int _2;

  __BB(2):
  if (c_3(D) > 0)
    goto __BB3;
  else
    goto __BB4;

  __BB(3):
  __MEM <int> (o_10(D)) = a_5(D);
  goto __BB4;

  __BB(4):
  x_4 = __PHI (__BB2: b_6(D), __BB3: a_5(D));
  if (c_3(D) > 0)
    goto __BB5;
  else
    goto __BB6;

  __BB(5):
  goto __BB7;

  __BB(6):
  goto __BB7;

  __BB(7):
  y_7 = __PHI (__BB5: p_8(D), __BB6: q_9(D));
  _1 = x_4 * 10;
  _2 = _1 + y_7;
  return _2;
}

/* The same with the arm on the false path, and the later diamond tests the
   inverse condition.  */

[[gnu::noipa]]
int __GIMPLE (ssa,startwith("mergediam"))
g (int c, int a, int b, int p, int q, int * o)
{
  int x;
  int y;
  int _1;
  int _2;

  __BB(2):
  if (c_3(D) > 0)
    goto __BB4;
  else
    goto __BB3;

  __BB(3):
  __MEM <int> (o_10(D)) = b_6(D);
  goto __BB4;

  __BB(4):
  x_4 = __PHI (__BB2: a_5(D), __BB3: b_6(D));
  if (c_3(D) <= 0)
    goto __BB5;
  else
    goto __BB6;

  __BB(5):
  goto __BB7;

  __BB(6):
  goto __BB7;

  __BB(7):
  y_7 = __PHI (__BB5: p_8(D), __BB6: q_9(D));
  _1 = x_4 * 10;
  _2 = _1 + y_7;
  return _2;
}

int
main (void)
{
  int o = 0;
  if (f (1, 1, 2, 3, 4, &o) != 13 || o != 1)
    __builtin_abort ();
  if (f (0, 1, 2, 3, 4, &o) != 24 || o != 1)
    __builtin_abort ();
  if (g (1, 1, 2, 3, 4, &o) != 14 || o != 1)
    __builtin_abort ();
  if (g (0, 1, 2, 3, 4, &o) != 23 || o != 2)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-times "Merging diamond" 2 "mergediam" } } */
