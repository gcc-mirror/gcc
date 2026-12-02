// PR c++/129229
// { dg-additional-options "-fmodules -Wno-global-module" }
// { dg-module-cmi loc_bound_dep }

module;
#define DEP_MAC(x) ((x) + 1)
export module loc_bound_dep;

export template <typename T> inline T dep_fn (T a)
{
  return DEP_MAC (a);
}
