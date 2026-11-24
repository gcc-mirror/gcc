/* PR target/128923 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -march=x86-64" } */

struct Vec3 { float x, y, z; };
struct Point { struct Vec3 coord; int id; };
struct Box { struct Vec3 min, max; };

struct Box
boxOf (const struct Point *p, int n)
{
  struct Box b = { { 3.4e38f, 3.4e38f, 3.4e38f },
		   { -3.4e38f, -3.4e38f, -3.4e38f } };
  for (int i = 0; i < n; ++i)
    {
      const struct Vec3 *q = &p[i].coord;
      b.min.x = q->x < b.min.x ? q->x : b.min.x;
      b.max.x = q->x > b.max.x ? q->x : b.max.x;
      b.min.y = q->y < b.min.y ? q->y : b.min.y;
      b.max.y = q->y > b.max.y ? q->y : b.max.y;
      b.min.z = q->z < b.min.z ? q->z : b.min.z;
      b.max.z = q->z > b.max.z ? q->z : b.max.z;
    }
  return b;
}

/* A two-lane vectorized "p > max ? p : max" must be maxps, not a compare
   and a blend.  */
/* { dg-final { scan-assembler-times "maxps" 1 } } */
/* { dg-final { scan-assembler-times "minps" 1 } } */
/* { dg-final { scan-assembler-not "cmp\[a-z\]*ps" } } */
/* { dg-final { scan-assembler-not "blendvps" } } */
/* { dg-final { scan-assembler-not "andnps" } } */
