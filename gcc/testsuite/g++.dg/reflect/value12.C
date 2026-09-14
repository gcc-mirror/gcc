// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do compile { target c++20 } }

consteval int f () { return 1; }
consteval auto g () { return &f; }
consteval auto h () { return &g; }

int
fn ()
{
  int i = f ();
  i += g () ();	      // { dg-error "consteval-only value outside an immediate function context" }
  i += h () () ();    // { dg-error "consteval-only value outside an immediate function context" }
  return i;
}

constexpr int
cfn ()
{
  int i = f ();
  i += g () ();	      // { dg-error "consteval-only value outside an immediate function context" }
  i += h () () ();    // { dg-error "consteval-only value outside an immediate function context" }
  return i;
}
