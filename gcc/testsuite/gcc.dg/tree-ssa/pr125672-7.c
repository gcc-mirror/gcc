/* PR tree-optimization/125672 */
/* { dg-do run } */
/* { dg-options "-O2 -fgimple -fdump-tree-mergediam-details" } */

/* The later diamond reaches its join through arms on both paths.  */

[[gnu::noipa]]
int __GIMPLE (ssa,startwith("mergediam"))
f (int c, int a, int b, int p, int q)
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
  goto __BB4;

  __BB(4):
  x_4 = __PHI (__BB2: a_5(D), __BB3: b_6(D));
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

/* A block on the same condition that does not head a diamond (bb 4) does
   not hide the earlier diamond from a later one.  */

[[gnu::noipa]]
int __GIMPLE (ssa,startwith("mergediam"))
g (int c, int a, int b, int p, int q, int * o)
{
  int y;
  int x;
  int _1;
  int _4;
  int _16;

  __BB(2):
  if (c_7(D) > 0)
    goto __BB4;
  else
    goto __BB3;

  __BB(3):
  goto __BB4;

  __BB(4):
  x_2 = __PHI (__BB2: a_9(D), __BB3: b_8(D));
  __MEM <int> (o_11(D)) = x_2;
  if (c_7(D) > 0)
    goto __BB5;
  else
    goto __BB6;

  __BB(5):
  __MEM <int> (o_11(D) + _Literal (int *) 4) = a_9(D);
  _1 = __MEM <int> (o_11(D) + _Literal (int *) 8);
  if (_1 == 0)
    goto __BB9;
  else
    goto __BB6;

  __BB(6):
  if (c_7(D) > 0)
    goto __BB8;
  else
    goto __BB7;

  __BB(7):
  goto __BB8;

  __BB(8):
  y_3 = __PHI (__BB6: p_15(D), __BB7: q_14(D));
  _16 = x_2 + y_3;
  goto __BB9;

  __BB(9):
  _4 = __PHI (__BB5: 1, __BB8: _16);
  return _4;
}

int
main (void)
{
  int o[3] = { 0, 0, 1 };
  if (f (1, 1, 2, 3, 4) != 13 || f (0, 1, 2, 3, 4) != 24
      || g (1, 1, 2, 3, 4, o) != 4 || g (0, 1, 2, 3, 4, o) != 6)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-times "Merging diamond" 2 "mergediam" } } */
