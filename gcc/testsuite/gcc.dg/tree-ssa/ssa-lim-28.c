/* { dg-do compile } */
/* { dg-require-effective-target lp64 } */
/* { dg-options "-O2 -fno-strict-aliasing -fdump-tree-lim2-details" } */

struct rc { unsigned range, code; };
struct s { struct rc rc; unsigned short probs[16][256]; };

void
f2 (struct s *s, unsigned k)
{
  unsigned short *probs = s->probs[k];
  unsigned i = 1;
  do
    {
      unsigned short *p = &probs[i];
      unsigned bound = (s->rc.range >> 11) * *p;
      s->rc.range = bound;
      *p += (2048 - *p) >> 5;
      i = 2 * i + (bound & 1);
    }
  while (i < 256);
}

struct s2 { unsigned short probs[16][256]; struct rc rc; };

void
f_neg (struct s2 *s, unsigned k)
{
  unsigned short *probs = s->probs[k & 15];
  unsigned i = 1;
  do
    {
      unsigned short *p = &probs[i];
      unsigned bound = (s->rc.range >> 11) * *p;
      s->rc.range = bound;
      *p += (2048 - *p) >> 5;
      i = 2 * i + (bound & 1);
    }
  while (i < 256);
}

/* Verify store motion of s->rc.range out of both loops.  */
/* { dg-final { scan-tree-dump-times "Executing store motion of \[^\\n\r\]*->rc.range" 2 "lim2" } } */
