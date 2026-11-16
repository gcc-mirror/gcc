// PR c++/128425
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

#include <meta>

using T = int[];
static_assert(not has_identifier(std::meta::reflect_constant_array(T{0})));

struct S { int m; };
static_assert(not has_identifier(std::meta::reflect_constant(S{0})));
