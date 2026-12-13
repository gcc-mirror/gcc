// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

namespace NS {
  enum class Enum1 { E1 };
  using Enum1::E1;			// not reflection-transparent
  enum Enum2 { E2 };
  using Enum2::E2;			// not reflection-transparent
  inline namespace Inline {
    void f();
  }
  inline namespace Sibling {
    using Inline::f;			// not reflection-transparent
  }
  using Sibling::f;			// reflection-transparent
  void g();
  using NS::g;				// reflection-transparent
  inline namespace Inline {
    using NS::g;			// not reflection-transparent
  }
}
constexpr auto R1 = ^^NS::f;
constexpr auto R2 = ^^NS::g;
constexpr auto R3 = ^^NS::E1;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R4 = ^^NS::E2;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R5 = ^^NS::Sibling::f;	// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R6 = ^^NS::Inline::g;	// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
