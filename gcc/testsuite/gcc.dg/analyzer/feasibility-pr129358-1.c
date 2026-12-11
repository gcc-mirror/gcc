/* Verify that feasibility-checking suppresses warnings even if
   we hit the "analyzer-max-constraints" limit during egraph
   exploration.  */

/* { dg-additional-options "--param analyzer-max-constraints=2" } */

void
test (int a, int b, int c)
{
  void *p = (void *)0;

  if (a > 10)
    if (b > 10)
      if (c > 10)
	p = __builtin_malloc (1024);

  if (a > 10)
    if (b > 10)
      if (c > 10)
	__builtin_free (p);
} /* { dg-bogus "leak" "PR analyzer/129358" } */
