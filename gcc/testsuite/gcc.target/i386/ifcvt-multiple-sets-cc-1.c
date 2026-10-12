/* Convert an arm that holds a comparison and a conditional move.  */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -mtune=generic -fdump-rtl-ce1" } */

struct result { int score, best; };

struct result
update_best (const int *children, unsigned int count, int score, int best)
{
  for (unsigned int i = 0; i < count; ++i)
    {
      int child = children[i];
      if (child > score)
	{
	  score = child;
	  best = child > best ? (int) i : best;
	}
    }
  return (struct result) { score, best };
}

/* { dg-final { scan-rtl-dump-times "if-conversion succeeded through noce_convert_multiple_sets" 2 "ce1" } } */
