/* { dg-do compile } */
/* { dg-additional-options "-fnon-call-exceptions -fno-tree-fre -fno-tree-ccp" } */
/* PR tree-optimization/128765 */

int n, q;
void f(double x)
{
  double a = x;
  for (int i = 0; i < n; i++)
    try { q += a < x; }
    catch (...) { for (int k = 0; k < n; k++) a = a; }
}
int main() { n = 3; f(1.0); return q; }
