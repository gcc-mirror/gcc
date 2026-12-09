// { dg-do compile { target c++26 } }

#include <meta>

constexpr int i = 0;
const int p = ++std::meta::extract<const int &>(^^i); // { dg-error "" }
