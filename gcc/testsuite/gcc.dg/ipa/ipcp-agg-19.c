/* { dg-do compile } */
/* { dg-options "-O3 --param=ipa-max-agg-items=2" } */

/* Verify that propagate_aggregate_lattice and ipa_agg_value_from_jfunc agree
   when a caller's aggregate lattice hits param_ipa_max_agg_items, so
   decide_about_value does not ICE in ipcp_val_replacement_ok_p.  */

struct Big { int f[4]; };
struct T { int y; };

static const struct Big g = { { 1, 1, 1, 1 } };

extern int sink (int);

static int
callee (const struct T *t, int c, int n)
{
  int y = t->y;
  int acc = 0;
  for (int i = 0; i < n; i++)
    if (y == 1)
      acc += sink (i + c);
    else
      acc += sink (i + y) + sink (i * 2) + sink (i * 3) + sink (i * 4)
	     + sink (i * 5) + sink (i * 6) + sink (i * 7) + sink (i * 8);
  return acc;
}

static int
wrapper (const struct Big *p, int c, int n)
{
  struct T t;
  t.y = p->f[2];
  int acc = callee (&t, c, n);
  for (int i = 0; i < c; i++)
    acc += sink (i + (c == 20 ? 1 : c));
  return acc + sink (p->f[0] + p->f[1]);
}

int
entry2 (int flag, int n)
{
  if (flag)
    {
      *(int *)&g.f[2] = 2;
      return wrapper (&g, 20, n);
    }
  return 0;
}

int
entry1 (int n, int a)
{
  struct Big s;
  s.f[0] = 1;
  s.f[1] = 2;
  return wrapper (&s, a, n);
}

int
other (const struct T *t, int c, int n)
{
  return callee (t, c, n);
}
