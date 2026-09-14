// { dg-do compile { target c++26 } }
// Test that we properly detect using consteval-only variables without
// constexpr/constinit.

using info = decltype(^^int);

info r1 = ^^int;  // { dg-error ".r1. uses a consteval-only value" }
const info r2 = ^^int;  // { dg-error ".r2. uses a consteval-only value" }

constexpr info r3 = ^^int;
constinit info r4 = ^^int;  // { dg-error ".r4. uses a consteval-only value" }
const info *const p1 = &r3;  // { dg-error ".p1. uses a consteval-only value" }
info *p2;
const info &q = r3;  // { dg-error ".q. uses a consteval-only value" }

void
g ()
{
  info l1 = ^^int;  // { dg-error ".l1. uses a consteval-only value" }
  const info l2 = ^^int;  // { dg-error ".l2. uses a consteval-only value" }
  constexpr info l3 = ^^int;
  static info l4 = ^^int;  // { dg-error ".l4. uses a consteval-only value" }
  static const info l5 = ^^int;  // { dg-error ".l5. uses a consteval-only value" }
  static constexpr info l6 = ^^int;
  static constinit info l7 = ^^int;  // { dg-error ".l7. uses a consteval-only value" }
}

consteval void
f ()
{
  info l1 = ^^int;
  const info l2 = ^^int;
  constexpr info l3 = ^^int;
  // Are these really OK?  Only if we don't call this function, I suppose.
  // See error8.C for that scenario.
  static info l4 = ^^int;
  static const info l5 = ^^int;
  static constexpr info l6 = ^^int;
  static constinit info l7 = ^^int;
}
