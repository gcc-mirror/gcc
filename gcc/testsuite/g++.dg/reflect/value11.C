// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

consteval int g () { return 1; }
consteval auto h () { return &g; }

struct O { consteval auto mf () const { return ^^int; } };
constexpr auto pm = &O::mf;

auto fn1 (O o) { return (o.*pm) (); }	  // { dg-error "consteval-only value" }
consteval auto fn2 (O o) { return (o.*pm) (); }

consteval auto
fn3 (O o)
{
  // All fine: immediate function context.
  auto pm = &O::mf;
  constexpr auto cpm = &O::mf;
  constexpr auto cp = h ();
  return ((o.*pm) (), (o.*cpm) (), (*cp) ());
}

void
fn4 (O o)
{
  static constexpr auto spm = &O::mf;
  constexpr auto lpm = &O::mf;
  (o.*spm) ();	// { dg-error "consteval-only value" }
  (o.*lpm) ();	// { dg-error "consteval-only value" }
}
