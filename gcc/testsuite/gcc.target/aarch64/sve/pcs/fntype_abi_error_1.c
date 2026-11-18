/* { dg-do compile } */
/* { dg-options "-O2" } */

/* Check that erroneous types in the argument and return types of a
   function do not ICE when the ABI of the function type is queried.  */

struct s1
{
  int i;
  void x[1];	/* { dg-error "array of voids" } */
};

struct s2
{
  struct undef f;	/* { dg-error "field 'f' has incomplete type" } */
  int i;
};

union u1
{
  int i;
  struct s2 s[2];
};

struct s3
{
  int a[];	/* { dg-error "flexible array member not at end of struct" } */
  int b;
};

int
struct_arg (struct s1 a, int y)
{
  return y;
}

int
nested_arg (union u1 a)
{
  return a.i;
}

struct s2
struct_ret (void)
{
  struct s2 r = { .i = 1 };
  return r;
}

int
flex_arg (struct s3 a)
{
  return a.b;
}

struct s3
flex_ret (struct s3 *p)
{
  return *p;
}

int
call (struct s1 *p, union u1 *q, struct s3 *r)
{
  return (struct_arg (*p, 1) + nested_arg (*q) + struct_ret ().i
	  + flex_arg (*r) + flex_ret (r).b);
}
