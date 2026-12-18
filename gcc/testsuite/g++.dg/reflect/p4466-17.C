// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// Reflection-transparency is a property of the using-declarator itself:
// neither a using-directive nor qualifying through another namespace
// changes it.  These reflections denote functions whose using-declarators
// are reflection-transparent.
// { dg-do compile { target c++26 } }

namespace NS {
  inline namespace Inline {
    void foo ();
  }
  using Inline::foo;			// reflection-transparent
}

constexpr auto R1 = ^^NS::foo;
using namespace NS;
constexpr auto R2 = ^^foo;

void
bar ()
{
  using namespace NS;
  constexpr auto R3 = ^^foo;
}

namespace B {
  inline namespace I {
    void f ();
  }
  using I::f;				// reflection-transparent
}

namespace C {
  using namespace B;
}

constexpr auto R4 = ^^C::f;

void
baz ()
{
  using namespace B;
  constexpr auto R5 = ^^f;
}
