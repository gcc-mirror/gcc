// PR c++/128425
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

#include <meta>

constexpr auto r = std::meta::reflect_constant_string ("abcd");
static_assert (is_object (r));
static_assert (!is_variable (r));
static_assert (!has_identifier (r));
static_assert (object_of (r) == r);
static_assert (type_of (r) == ^^const char[5]);
