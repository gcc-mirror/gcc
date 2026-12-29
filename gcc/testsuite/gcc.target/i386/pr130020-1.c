/* PR target/130020 */
/* { dg-do compile } */
/* { dg-options "-O2 -mavx512fp16 -mavx512vl" } */

typedef _Float16 v4hf __attribute__ ((vector_size (8)));
typedef short v4hi __attribute__ ((vector_size (8)));
typedef _Float16 v2hf __attribute__ ((vector_size (4)));
typedef short v2hi __attribute__ ((vector_size (4)));

v4hi
f1 (double x, v4hi y, v4hf a, v4hf b)
{
  v4hi p, m = a > b;
  __builtin_memcpy (&p, &x, sizeof (p));
  return (m & p) | (~m & y);
}

v4hi
f2 (double x, v4hi y, v4hf a, v4hf b)
{
  v4hi p, m = a > b;
  __builtin_memcpy (&p, &x, sizeof (p));
  return (m & y) | (~m & p);
}

v2hi
f3 (float x, v2hi y, v2hf a, v2hf b)
{
  v2hi p, m = a > b;
  __builtin_memcpy (&p, &x, sizeof (p));
  return (m & p) | (~m & y);
}

v2hi
f4 (float x, v2hi y, v2hf a, v2hf b)
{
  v2hi p, m = a > b;
  __builtin_memcpy (&p, &x, sizeof (p));
  return (m & y) | (~m & p);
}
