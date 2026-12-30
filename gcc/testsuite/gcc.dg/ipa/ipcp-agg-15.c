/* { dg-do compile } */
/* { dg-options "-O3" } */

/* Verify that ipa_agg_value_from_jfunc agrees with propagate_aggregate_lattice
   when a caller has both a stored aggregate value and a readonly global address
   for the same parameter.  */

struct S { int x; };
struct T { int y; };

static const struct S g = { 1 };

extern int sink (int);

static int
callee (const struct T *t, int n)
{
  int y = t->y;
  int acc = 0;
  for (int i = 0; i < n; i++)
    if (y == 2)
      acc += sink (i);
    else
      acc += sink (i + y) + sink (i * 2) + sink (i * 3) + sink (i * 4)
	     + sink (i * 5) + sink (i * 6) + sink (i * 7) + sink (i * 8);
  return acc;
}

static int
wrapper (const struct S *p, int n)
{
  struct T t;
  t.y = p->x;
  return callee (&t, n) + sink (n + 10) + sink (n + 20) + sink (n + 30);
}

int
entry (int flag, int n)
{
  if (flag)
    {
      *(int *)&g.x = 2;
      return wrapper (&g, n);
    }
  return 0;
}

int
other (const struct T *t, int n)
{
  return callee (t, n);
}
