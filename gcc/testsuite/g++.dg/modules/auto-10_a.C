// PR c++/129187
// { dg-module-do run }
// { dg-additional-options -fmodules-ts }
// { dg-module-cmi m }

module;
#include "auto-10.h"
export module m;

export using X = alias_t<trait, int, int>;
