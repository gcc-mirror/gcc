// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do compile { target c++20 } }
// { dg-additional-options "-fno-immediate-escalation" }
// With escalation disabled, check_out_of_consteval_use has to diagnose where
// it would otherwise promote.

consteval int g () { return 1; }
consteval auto h () { return &g; }

template<auto>
constexpr void
ex ()
{
  auto x = h ();		  // { dg-error "consteval-only" }
}
template void ex<0> ();

auto lam = [] { return h (); };	  // { dg-error "consteval-only" }
