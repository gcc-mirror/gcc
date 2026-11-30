/* Check lane printing with different source and destination widths.  */

typedef int v2si __attribute__ ((vector_size (8)));
typedef int v4si __attribute__ ((vector_size (16)));
typedef float v2sf __attribute__ ((vector_size (8)));
typedef float v4sf __attribute__ ((vector_size (16)));

v4si
dup_64_to_128 (v2si x)
{
  return __builtin_shufflevector (x, x, 1, 1, 1, 1);
}

v4si
copy_64_to_128 (v4si a, v2si b)
{
  a[1] = b[0];
  return a;
}

v2si
copy_128_to_64 (v2si a, v4si b)
{
  a[1] = b[2];
  return a;
}

int
extract_lane (v4si x)
{
  return x[2];
}

v4sf
mul_64_to_128 (v4sf x, v2sf y)
{
  return x * __builtin_shufflevector (y, y, 1, 1, 1, 1);
}

v4si
set_lane (v4si x, int y)
{
  x[1] = y;
  return x;
}

v4si
load_lane (v4si x, const int *p)
{
  x[2] = *p;
  return x;
}

v4sf
fms_64_to_128 (v4sf acc, v4sf x, v2sf y)
{
  return acc - x * __builtin_shufflevector (y, y, 1, 1, 1, 1);
}

float
fms_scalar (float x, v4sf y, float acc)
{
  return __builtin_fmaf (-x, y[2], acc);
}
