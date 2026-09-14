// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do compile { target c++20 } }
// Reflection not enabled: the consteval-only value model has to work for
// pointers to immediate functions without any of the reflection machinery.

struct O { consteval int mf () const { return 1; } };
constexpr auto pm1 = &O::mf;
void sink (int (O::*) () const);
int (O::*gp) () const;

void f1 () { gp = pm1; }      // { dg-error "consteval-only value outside an immediate function context" }
void f2 () { sink (pm1); }    // { dg-error "consteval-only value outside an immediate function context" }
auto f3 () { return pm1; }    // { dg-error "consteval-only value outside an immediate function context" }
