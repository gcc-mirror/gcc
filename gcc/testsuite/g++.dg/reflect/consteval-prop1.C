// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }
// Like consteval-prop20.C but using Reflection.

consteval auto id(int i) { return ^^int; }

constexpr auto
f (auto i)
{
  return id (i);
}

void
g ()
{
  auto p = &f<int>; // { dg-error ".p. uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
}
