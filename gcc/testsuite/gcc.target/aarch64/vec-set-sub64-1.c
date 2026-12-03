/* { dg-do run } */
/* { dg-options "-O2" } */

typedef short v2hi __attribute__ ((vector_size (4)));
typedef signed char v4qi __attribute__ ((vector_size (4)));
typedef signed char v2qi __attribute__ ((vector_size (2)));
typedef _Float16 v2hf __attribute__ ((vector_size (4)));
typedef short v8hi __attribute__ ((vector_size (16)));

__attribute__ ((noipa)) v2hi
init_v2hi (short a)
{
  return (v2hi) { a, 0 };
}

__attribute__ ((noipa)) v4qi
init_v4qi (signed char a, signed char b)
{
  return (v4qi) { a, b, 0, 0 };
}

__attribute__ ((noipa)) v2qi
init_v2qi (signed char a)
{
  return (v2qi) { 0, a };
}

__attribute__ ((noipa)) v2hf
init_v2hf (_Float16 a)
{
  return (v2hf) { a, 0 };
}

__attribute__ ((noipa)) v2hi
set_v2hi (v2hi x, short a)
{
  x[1] = a;
  return x;
}

__attribute__ ((noipa)) v4qi
set_v4qi (v4qi x, signed char a)
{
  x[2] = a;
  return x;
}

__attribute__ ((noipa)) v2hf
set_v2hf (v2hf x, _Float16 a)
{
  x[0] = a;
  return x;
}

__attribute__ ((noipa)) v8hi
init_v8hi (short x, short y, short z, short w)
{
  return (v8hi) { x, y, z, w, x, y, z, w };
}

#define CHECK(X, ...)						\
  do								\
    {								\
      __typeof (X) x_ = (X), e_ = { __VA_ARGS__ };		\
      if (__builtin_memcmp (&x_, &e_, sizeof (x_)))		\
	__builtin_abort ();					\
    }								\
  while (0)

int
main (void)
{
  CHECK (init_v2hi (0x1234), 0x1234, 0);
  CHECK (init_v4qi (5, 6), 5, 6, 0, 0);
  CHECK (init_v2qi (7), 0, 7);
  CHECK (init_v2hf (3), 3, 0);
  CHECK (set_v2hi ((v2hi) { 1, 2 }, 9), 1, 9);
  CHECK (set_v4qi ((v4qi) { 1, 2, 3, 4 }, 9), 1, 2, 9, 4);
  CHECK (set_v2hf ((v2hf) { 1, 2 }, 9), 9, 2);
  CHECK (init_v8hi (1, 2, 3, 4), 1, 2, 3, 4, 1, 2, 3, 4);
  return 0;
}
