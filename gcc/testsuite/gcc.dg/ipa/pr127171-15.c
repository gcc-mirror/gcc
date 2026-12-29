/* { dg-do compile } */
/* { dg-options "-O2" } */

/* Parameters passed to builtins returning an adjusted pointer to them must
   not have described controlled uses, otherwise composing the resulting
   unknown-offset pass-through jump function during inlining ICEs in
   propagate_controlled_uses.  */

extern void use (const char *);

static int
cmp (const char *a, const char *b)
{
  if (!a || !b)
    return a != b;
  return __builtin_strcmp (a, b);
}

void
f_strstr (const char *fmt, const char *line)
{
  const char *c = __builtin_strstr (fmt, "#=");
  if (cmp (c, line))
    use (fmt);
}

static int
cmp1 (const char *a, const char *b)
{
  if (!a || !b)
    return a != b;
  return __builtin_strcmp (a, b);
}

void
f_strchr (const char *fmt, const char *line)
{
  const char *c = __builtin_strchr (fmt, '#');
  if (cmp1 (c, line))
    use (fmt);
}

static int
cmp2 (char *a, const char *b)
{
  return __builtin_strcmp (a, b);
}

void
f_stpcpy (char *dst, const char *src, const char *line)
{
  char *e = __builtin_stpcpy (dst, src);
  if (cmp2 (e, line))
    use (dst);
}
