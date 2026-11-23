/* PR tree-optimization/125672 */
/* Each select on aa[i] is repeated.  The repeated diamonds are merged
   instead of threaded.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-mergediam-details -fdump-tree-threadfull1-details" } */

void
f (int *a, int *b, int *c, int *d, int *e, int *rr0, int *rr1)
{
  int aa[4] = { a[0], a[1], a[2], a[3] };
  int bb[4] = { b[0], b[1], b[2], b[3] };
  int cc[4] = { c[0], c[1], c[2], c[3] };
  int dd[4] = { d[0], d[1], d[2], d[3] };
  int ee[4] = { e[0], e[1], e[2], e[3] };
  int r0[4];
  int r1[4];
  if (aa[0]) r0[0] = bb[0]; else r0[0] = cc[0];
  if (aa[1]) r0[1] = bb[1]; else r0[1] = cc[1];
  if (aa[2]) r0[2] = bb[2]; else r0[2] = cc[2];
  if (aa[3]) r0[3] = bb[3]; else r0[3] = cc[3];

  if (aa[0]) r1[0] = dd[0]; else r1[0] = ee[0];
  if (aa[1]) r1[1] = dd[1]; else r1[1] = ee[1];
  if (aa[2]) r1[2] = dd[2]; else r1[2] = ee[2];
  if (aa[3]) r1[3] = dd[3]; else r1[3] = ee[3];
  rr0[0] = r0[0];
  rr0[1] = r0[1];
  rr0[2] = r0[2];
  rr0[3] = r0[3];
  rr1[0] = r1[0];
  rr1[1] = r1[1];
  rr1[2] = r1[2];
  rr1[3] = r1[3];
}

/* { dg-final { scan-tree-dump-times "Merging diamond" 4 "mergediam" } } */
/* { dg-final { scan-tree-dump-not "Registering jump thread" "threadfull1" } } */
