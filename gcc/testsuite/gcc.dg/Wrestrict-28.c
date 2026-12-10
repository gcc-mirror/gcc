/* PR tree-optimization/114644 - wrong -Wrestrict on snprintf() of distinct
   struct array members
   Same as Wrestrict-27.c but at -Og, where the strlen pass does the checking.
   { dg-do compile }
   { dg-options "-Og -Wall -Wrestrict" } */

struct E { char a[10], b[10]; };
struct P { int n; struct E arr[8]; };
struct S { struct E arr1[4], arr2[4]; };

extern struct E s[10];
extern struct S x;
extern char d[10];

/* Distinct members never overlap, whichever elements the indices select.  */

void
distinct_members (int i, int j)
{
  __builtin_snprintf (s[i].a, 10, "%s", s[j].b);
  __builtin_snprintf (s[i].b, 10, "%s", s[j].a);
}

void
distinct_members_same_array (int i, int j)
{
  __builtin_snprintf (x.arr1[i].b, 10, "%s", x.arr1[j].a);
}

void
same_member_different_arrays (int i, int j)
{
  __builtin_snprintf (x.arr1[i].a, 10, "%s", x.arr2[j].a);
}

void
distinct_members_through_pointer (struct P *p, int i)
{
  struct E *e = &p->arr[i];
  __builtin_snprintf (e->a, 10, "%s", e->b);
}

void
distinct_members_constant_index (void)
{
  __builtin_snprintf (s[1].a, 10, "%s", s[1].b);
}

/* The same member of elements that may be the same one may overlap.  */

void
same_member (int i, int j)
{
  __builtin_snprintf (s[i].a, 10, "%s", s[j].a);  /* { dg-warning "argument 4 may overlap destination object" } */
}

void
same_member_same_index (int i)
{
  /* The overlap is certain, but saying it might is acceptable.  */
  __builtin_snprintf (s[i].a, 10, "%s", s[i].a);  /* { dg-warning "argument 4 (may overlap|overlaps) destination object" } */
}

void
array_element (int i)
{
  __builtin_snprintf (d, 10, "%s", &d[i]);  /* { dg-warning "argument 4 may overlap destination object" } */
}

void
same_member_through_pointer (struct P *p, int i)
{
  struct E *e = &p->arr[i];
  __builtin_snprintf (e->a, 10, "%s", p->arr[0].a);  /* { dg-warning "argument 4 may overlap destination object" } */
}

void
same_member_through_pointers (struct P *p, int i, int j)
{
  struct E *e = &p->arr[i], *f = &p->arr[j];
  __builtin_snprintf (e->a, 10, "%s", f->a);  /* { dg-warning "argument 4 may overlap destination object" } */
}

/* The same member of the same element certainly overlaps.  */

void
same_member_constant_index (void)
{
  __builtin_snprintf (s[1].a, 10, "%s", s[1].a);  /* { dg-warning "argument 4 overlaps destination object" } */
}

/* Index I may be 1, but there is no warning.  */

void
constant_and_variable_index (int i)
{
  __builtin_snprintf (s[1].a, 10, "%s", s[i].a);  /* { dg-warning "argument 4 may overlap destination object" "missing warning" { xfail *-*-* } } */
}
