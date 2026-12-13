// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// A namespace alias denotes the same namespace and its set of inline
// namespaces; reflection through the alias must not differ from reflection
// through the original namespace name.
// { dg-do compile { target c++26 } }

namespace NS {
  inline namespace Inline {
    void f ();
  }
  using Inline::f;			// reflection-transparent
}
namespace Alias = NS;
constexpr auto R1 = ^^NS::f;
constexpr auto R2 = ^^Alias::f;

namespace NS2 {
  void g ();
  using NS2::g;			// reflection-transparent
}
namespace Alias2 = NS2;
constexpr auto R3 = ^^NS2::g;
constexpr auto R4 = ^^Alias2::g;
