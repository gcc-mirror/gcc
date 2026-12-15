/* Convert arms that hold a comparison and a conditional select.  */
/* { dg-do compile } */
/* { dg-options "-O3 -fdump-rtl-ce1 --param=max-rtl-if-conversion-unpredictable-cost=100" } */

/* Keep MAX as a comparison and a conditional select.  */
#pragma GCC target "+nocssc"

struct result { int score, alpha; };

struct result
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

/* An arm with one output and the comparison it needs.  No other lowering
   accepts an arm that sets the condition codes.  */

int
single_output (const int *pc, const int *pd, int y, int n)
{
  int x = 0;
  for (int i = 0; i < n; i++)
    {
      int c = pc[i], d = pd[i];
      if (c > d)
	x = x > y ? x : y;
      x += c;
    }
  return x;
}

/* { dg-final { scan-rtl-dump-times "if-conversion succeeded through noce_convert_multiple_sets" 2 "ce1" } } */
