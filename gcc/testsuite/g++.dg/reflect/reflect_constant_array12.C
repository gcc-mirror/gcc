// PR c++/128425
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

#include <meta>

using T = int[];

constexpr auto r = std::meta::reflect_constant_array (T{0});
static_assert (is_object (r));
static_assert (!is_variable (r));
static_assert (!has_identifier (r));
static_assert (has_static_storage_duration (r));
static_assert (!has_linkage (r));
static_assert (!has_internal_linkage (r));
static_assert (!has_external_linkage (r));
static_assert (!has_module_linkage (r));
static_assert (!has_c_language_linkage (r));
static_assert (object_of (r) == r);
static_assert (type_of (r) == ^^const int[1]);

struct S { int m; };
template<S s>
constexpr auto r2 = std::meta::reflect_constant (s);
static_assert (is_object (r2<S{1}>));
static_assert (!is_variable (r2<S{1}>));
static_assert (!has_identifier (r2<S{1}>));
static_assert (has_static_storage_duration (r2<S{1}>));
static_assert (!has_linkage (r2<S{1}>));
static_assert (!has_internal_linkage (r2<S{1}>));
static_assert (!has_external_linkage (r2<S{1}>));
static_assert (!has_module_linkage (r2<S{1}>));
static_assert (!has_c_language_linkage (r2<S{1}>));
static_assert (object_of (r2<S{1}>) == r2<S{1}>);
static_assert (type_of (r2<S{1}>) == ^^const S);

template<S> struct X { };
static_assert (r2<S{1}> == template_arguments_of (^^X<S{1}>)[0]);
