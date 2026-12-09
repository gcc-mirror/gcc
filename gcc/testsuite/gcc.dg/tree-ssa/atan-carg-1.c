/* { dg-do compile } */
/* { dg-options "-O1 -fno-fast-math -fmath-errno -fdump-tree-optimized" } */
/* PR middle-end/128798 */

float atan2f (float, float);

float r, x, y, z;

void
f (void)
{
	  r = __builtin_cargf (z);
}

void
g (void)
{
	  __builtin_atan2f (y, x);
}

/* cargf to atan2f should not happen if errno math is on */
/* { dg-final { scan-tree-dump-times "atan2f " 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "cargf " 1 "optimized" } } */
