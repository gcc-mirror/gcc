// PR c++/129229
// { dg-module-do link }
// { dg-additional-options "-fmodules" }

import loc_bound_m;

int main ()
{
  return call_both (1) - 5;
}
