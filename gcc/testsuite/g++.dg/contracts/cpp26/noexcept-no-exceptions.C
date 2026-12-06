// PR c++/127173
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fcontracts -fno-exceptions" }

int f (int x) noexcept pre (x > 0)
{
  return x + 1;
}

int g (int x) noexcept post (r : r > 0)
{
  return x + 1;
}

int h (const int x) noexcept pre (x > 0) post (r : r > x)
{
  return x + 1;
}
