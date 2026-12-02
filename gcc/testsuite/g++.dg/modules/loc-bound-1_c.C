// PR c++/129229
// { dg-module-do link }
// { dg-additional-options "-fmodules" }
// { dg-module-cmi loc_bound_m }

export module loc_bound_m;
import loc_bound_dep;
export import :p;

export inline int call_both (int a)
{
  return dep_fn (a) + part_fn (a);
}
