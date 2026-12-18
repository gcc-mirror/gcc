/* PR tree-optimization/129425 */
/* { dg-do compile } */
/* { dg-require-effective-target int32plus } */
/* { dg-options "-O2 -fno-tree-reassoc -fdump-tree-lim2-details" } */

/* Expanding the widened address computation has to be cached to avoid
   exponential compile-time.  */

int arr[1 << 20];

void f (int x0, int y0)
{
  for (unsigned i = 0; i < 100; i++)
    {
      int x1 = x0 + y0, y1 = x0 + 2 * y0;
      int x2 = x1 + y1, y2 = x1 + 2 * y1;
      int x3 = x2 + y2, y3 = x2 + 2 * y2;
      int x4 = x3 + y3, y4 = x3 + 2 * y3;
      int x5 = x4 + y4, y5 = x4 + 2 * y4;
      int x6 = x5 + y5, y6 = x5 + 2 * y5;
      int x7 = x6 + y6, y7 = x6 + 2 * y6;
      int x8 = x7 + y7, y8 = x7 + 2 * y7;
      int x9 = x8 + y8, y9 = x8 + 2 * y8;
      int x10 = x9 + y9, y10 = x9 + 2 * y9;
      int x11 = x10 + y10, y11 = x10 + 2 * y10;
      int x12 = x11 + y11, y12 = x11 + 2 * y11;
      int x13 = x12 + y12, y13 = x12 + 2 * y12;
      int x14 = x13 + y13, y14 = x13 + 2 * y13;
      int x15 = x14 + y14, y15 = x14 + 2 * y14;
      int x16 = x15 + y15, y16 = x15 + 2 * y15;
      int x17 = x16 + y16, y17 = x16 + 2 * y16;
      int x18 = x17 + y17, y18 = x17 + 2 * y17;
      int x19 = x18 + y18, y19 = x18 + 2 * y18;
      int x20 = x19 + y19, y20 = x19 + 2 * y19;
      int x21 = x20 + y20, y21 = x20 + 2 * y20;
      int x22 = x21 + y21, y22 = x21 + 2 * y21;
      int x23 = x22 + y22, y23 = x22 + 2 * y22;
      int x24 = x23 + y23, y24 = x23 + 2 * y23;
      int x25 = x24 + y24, y25 = x24 + 2 * y24;
      int x26 = x25 + y25, y26 = x25 + 2 * y25;
      int x27 = x26 + y26, y27 = x26 + 2 * y26;
      int x28 = x27 + y27, y28 = x27 + 2 * y27;
      int x29 = x28 + y28, y29 = x28 + 2 * y28;
      int x30 = x29 + y29, y30 = x29 + 2 * y29;
      int x31 = x30 + y30, y31 = x30 + 2 * y30;
      int x32 = x31 + y31, y32 = x31 + 2 * y31;
      int x33 = x32 + y32, y33 = x32 + 2 * y32;
      int x34 = x33 + y33, y34 = x33 + 2 * y33;
      int x35 = x34 + y34, y35 = x34 + 2 * y34;
      int x36 = x35 + y35, y36 = x35 + 2 * y35;
      int x37 = x36 + y36, y37 = x36 + 2 * y36;
      int x38 = x37 + y37, y38 = x37 + 2 * y37;
      int x39 = x38 + y38, y39 = x38 + 2 * y38;
      int x40 = x39 + y39, y40 = x39 + 2 * y39;
      arr[x40] += i;
      arr[x40 + 1] += i;
    }
}

/* { dg-final { scan-tree-dump-times "Executing store motion of" 2 "lim2" } } */
