// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// The same entity streamed from two distinct module sources (the module
// and a separately imported header unit) marks the binding vector as
// having duplicates, so lookup of the name engages deduping mode; the
// using-declarator in NS then arrives after the underlying declaration
// via add_value.  It must not crash the lookup: a using-declarator is
// remembered for reflection there, but deduping state must be
// disengaged before replacing the lookup value.  ^^S * has the type-id
// form and must be accepted once the lookup is fixed.
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fmodules" }

import m6;
import "p4466-2_b.H";
using namespace NS::N2;
using namespace NS;
constexpr auto r = ^^S *;
