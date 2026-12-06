// PR c++/127173
// { dg-do compile { target { c++11 && c++14_down } } }
// { dg-additional-options "-fcontracts -Wno-deprecated" }

int f (int x) throw (int) pre (x > 0)
{
  return x + 1;
}

int g (const int x) throw (int) pre (x > 0) post (r : r > x)
{
  return x + 1;
}
