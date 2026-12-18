// PR c++/124169
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

enum class Jazz { BOP };
using Jazz::BOP;
constexpr auto r = ^^BOP;   // { dg-error "cannot be applied to a using-declaration" }

struct A { enum Mode { Phrygian }; };
struct B : A { using A::Phrygian; };
struct C : A { using A::Mode; };
constexpr auto r2 = ^^B::Phrygian;    // { dg-error "cannot be applied to a using-declaration" }
constexpr auto r3 = ^^C::Mode;	      // { dg-error "cannot be applied to a using-declaration" }
