/* Check arms that hold a comparison and a dependent conditional select.  */
/* { dg-do run } */
/* { dg-options "-O3 --param=max-rtl-if-conversion-unpredictable-cost=100" } */
/* { dg-additional-options "-fdump-rtl-ce1" { target aarch64*-*-* } } */
/* { dg-final { scan-rtl-dump-times "if-conversion succeeded through noce_convert_multiple_sets" 5 "ce1" { target aarch64*-*-* } } } */

#ifdef __aarch64__
/* Keep MAX and MIN as a comparison and a conditional select.  */
#pragma GCC target "+nocssc"
#endif

struct result { int score, alpha; };

__attribute__ ((noipa)) struct result
update_scores (const int *children, unsigned int count, int beta,
	       int score, int alpha)
{
  for (unsigned int i = 0; i < count; ++i)
    {
      int child_score = children[i];
      if (child_score >= beta)
	return (struct result) { child_score, alpha };
      if (child_score > score)
	{
	  score = child_score;
	  if (score > alpha)
	    alpha = score;
	}
    }
  return (struct result) { score, alpha };
}

volatile int out_x, out_y;

__attribute__ ((noipa)) void
dependent (int c, int a, int b, int x, int y)
{
  if (x > c)
    {
      x = a > b ? a : b;
      y = x + y;
      x = x > y ? x : y;
    }
  else
    {
      y = a < b ? a : b;
      x = x - y;
    }
  out_x = x;
  out_y = y;
}

/* Keep both inputs available while the arm results are selected.  */
__attribute__ ((noipa)) void
snapshots (unsigned int n, int c, int a, int b, int x, int y)
{
  while (n--)
    if (x > c)
      {
	int old = x;
	x = y;
	y = a > b ? a : b;
	y += old;
      }
    else
      {
	y = x;
	x = a < b ? a : b;
      }
  out_x = x;
  out_y = y;
}

/* The outer comparison can trap, so each select tests the condition.  */
__attribute__ ((noipa)) void
fp_outer (double d, double e, int a, int b, int x, int y)
{
  if (!(d > e))
    {
      x = a > b ? a : b;
      y = x + y;
    }
  out_x = x;
  out_y = y;
}

/* Only the then arm has a comparison.  */
__attribute__ ((noipa)) void
mixed (int c, int a, int b, int x, int y)
{
  if (x > c)
    {
      x = a > b ? a : b;
      y = x + y;
    }
  else
    {
      y = x + 1;
      x = a - b;
    }
  out_x = x;
  out_y = y;
}

__attribute__ ((optimize ("O0"))) int
main (void)
{
  static const int children[] = { -9, 4, 2, 8, -3, 12, 6 };
  for (unsigned int n = 0; n <= 7; ++n)
    for (int beta = -10; beta <= 14; ++beta)
      for (int score = -10; score <= 14; score += 3)
	for (int alpha = -10; alpha <= 14; alpha += 3)
	  {
	    int s = score, a = alpha;
	    for (unsigned int i = 0; i < n; ++i)
	      {
		int v = children[i];
		if (v >= beta)
		  {
		    s = v;
		    break;
		  }
		if (v <= s)
		  continue;
		s = v;
		if (a < v)
		  a = v;
	      }
	    struct result r = update_scores (children, n, beta, score, alpha);
	    if (r.score != s || r.alpha != a)
	      __builtin_abort ();
	  }

  for (int c = -1; c <= 1; ++c)
    for (int a = -3; a <= 3; ++a)
      for (int b = -3; b <= 3; ++b)
	for (int x = -3; x <= 3; ++x)
	  for (int y = -3; y <= 3; ++y)
	    {
	      int p, q;
	      if (x > c)
		{
		  p = a;
		  if (b > p)
		    p = b;
		  q = p + y;
		  if (q > p)
		    p = q;
		}
	      else
		{
		  q = a;
		  if (b < q)
		    q = b;
		  p = x - q;
		}
	      dependent (c, a, b, x, y);
	      if (out_x != p || out_y != q)
		__builtin_abort ();

	      p = x;
	      q = y;
	      for (unsigned int i = 0; i < 3; ++i)
		if (p > c)
		  {
		    int old = p;
		    p = q;
		    q = a > b ? a : b;
		    q += old;
		  }
		else
		  {
		    q = p;
		    p = a < b ? a : b;
		  }
	      snapshots (3, c, a, b, x, y);
	      if (out_x != p || out_y != q)
		__builtin_abort ();
	    }

  static const double v[] = { -1.0, 0.0, 1.0, __builtin_nan ("") };
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j)
      for (int a = -2; a <= 2; ++a)
	for (int b = -2; b <= 2; ++b)
	  {
	    int p = 5, q = 7;
	    if (!(v[i] > v[j]))
	      {
		p = a > b ? a : b;
		q = p + q;
	      }
	    fp_outer (v[i], v[j], a, b, 5, 7);
	    if (out_x != p || out_y != q)
	      __builtin_abort ();
	  }

  for (int c = -1; c <= 1; ++c)
    for (int a = -2; a <= 2; ++a)
      for (int b = -2; b <= 2; ++b)
	for (int x = -2; x <= 2; ++x)
	  {
	    int p, q;
	    if (x > c)
	      {
		p = a > b ? a : b;
		q = p + 3;
	      }
	    else
	      {
		q = x + 1;
		p = a - b;
	      }
	    mixed (c, a, b, x, 3);
	    if (out_x != p || out_y != q)
	      __builtin_abort ();
	  }
  return 0;
}
