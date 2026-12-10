/* { dg-do compile } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_long_long } */
/* { dg-additional-options "-O3 -fno-tree-loop-distribute-patterns" } */

struct X;

template<typename Value>
struct iter_equals_val
{
  Value& value;

  explicit
  iter_equals_val (Value& val)
    : value (val)
  {}

  template<typename Iter>
  bool
  operator() (Iter it)
  { return *it == value; }
};

template<typename Iter, typename Pred>
inline Iter
find_if (Iter first, Iter last, Pred pred)
{
#pragma GCC unroll 4
  while (first != last && !pred (first))
    ++first;
  return first;
}

__attribute__((noipa, noinline))
X **
find_ptr (X **first, X **last, X *needle)
{
  iter_equals_val<X *> pred (needle);
  return find_if (first, last, pred);
}

struct object_pool
{
  X **first;
  X **last;

  __attribute__((noipa, noinline))
  bool
  return_object (X *needle, bool reset)
  {
    iter_equals_val<X *> pred (needle);
    X **pos = find_if (first, last, pred);
    if (pos == last)
      return false;

    if (!reset)
      {
	for (X **it = pos; it + 1 != last; ++it)
	  *it = *(it + 1);
	--last;
      }

    return true;
  }
};

__attribute__((noipa, noinline))
bool
return_to_pool (object_pool *pool, X *needle, bool reset)
{
  return pool->return_object (needle, reset);
}

__attribute__((noipa, noinline))
bool
dom_string_equals (const unsigned short *lhs, unsigned long lhs_length,
		   const unsigned short *rhs, unsigned long rhs_length)
{
  if (lhs_length != rhs_length)
    return false;
  if (lhs_length == 0)
    return true;

  const unsigned short *end = lhs + lhs_length;
  while (*lhs == *rhs)
    {
      ++lhs;
      if (lhs == end)
	return true;
      ++rhs;
    }
  return false;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
