// PR c++/128850
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

#include <meta>

struct S {
  template<typename T> void f (T) {}
  template<typename T> static void g (T) {}
  template<int N> void h () {}
};

static_assert (std::meta::has_template_arguments (^^S::f<int>));
static_assert (std::meta::template_of (^^S::f<int>) == ^^S::f);
static_assert (std::meta::template_arguments_of (^^S::f<int>)[0] == ^^int);
static_assert (std::meta::template_arguments_of (^^S::g<long>)[0] == ^^long);
static_assert (std::meta::template_arguments_of (^^S::h<3>).size () == 1);
template<typename T> void ff (T) {}
static_assert (std::meta::template_arguments_of (^^ff<char>)[0] == ^^char);
