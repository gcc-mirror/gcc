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
