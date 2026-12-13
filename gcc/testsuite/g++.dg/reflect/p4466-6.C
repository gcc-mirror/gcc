// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A reflection-transparent using-declarator that names more than one
// function does not make the operand denote a single entity: after the
// using-declarator is erased, the id-expression still denotes the whole
// overload set, so the reflection is ill-formed exactly as if there were
// no using-declarator at all.  The copy made during lookup must not
// truncate the overload chain either: dropping the tail functions
// silently reflects just the head function and leaks lookup state, which
// crashes a subsequent differently-ordered lookup of the same set.
// { dg-do compile { target c++26 } }

namespace NS {
  inline namespace I {
    void g (int);
    void g (long);
  }
  using I::g;			// reflection-transparent, names 2 functions
}
constexpr auto R1 = ^^NS::g;	// { dg-error "cannot take the reflection of an overload set" }

namespace NS2 {
  inline namespace I2 {
    void g (int);
    void g (long);
  }
  using I2::g;			// reflection-transparent, names 2 functions
  constexpr auto R2 = ^^g;	// { dg-error "cannot take the reflection of an overload set" }
}

// Without the using-declarator, the same overload sets are rejected.
namespace NS3 {
  inline namespace I3 {
    void g (int);
    void g (long);
  }
}
constexpr auto R3 = ^^NS3::g;	// { dg-error "cannot take the reflection of an overload set" }

// A reflection-transparent using-declarator naming a single function
// is fine.
namespace NS4 {
  inline namespace I4 {
    void g (int);
  }
  using I4::g;			// reflection-transparent
}
constexpr auto R4 = ^^NS4::g;

// The same overload set reflected twice, the second time from a scope
// where a using-directive changes the order in which the namespaces are
// searched: the first reflection must not leave state that crashes the
// second lookup.
inline namespace A {
  void foo (int);
  void foo (double);
}
using A::foo;			// reflection-transparent, names 2 functions
constexpr auto R5 = ^^foo;	// { dg-error "cannot take the reflection of an overload set" }
void
test ()
{
  using namespace A;
  constexpr auto R6 = ^^foo;	// { dg-error "cannot take the reflection of an overload set" }
}
