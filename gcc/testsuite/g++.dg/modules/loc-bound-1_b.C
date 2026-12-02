// PR c++/129229
// { dg-additional-options "-fmodules -Wno-global-module" }
// { dg-module-cmi loc_bound_m:p }

module;
#define PART_MAC(x) ((x) + 2)
export module loc_bound_m:p;

export inline int part_fn (int a)
{
  return PART_MAC (a);
}
