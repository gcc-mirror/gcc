// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

namespace NS {
  enum class Enum1 { E1 };
  using Enum1::E1;
  enum Enum2 { E2 };
  using Enum2::E2;
  inline namespace Inline {
    void f();
  }
  inline namespace Sibling {
    using Inline::f;
  }
  using Sibling::f;
  void g();
  using NS::g;
  inline namespace Inline {
    using NS::g;
  }
}
constexpr auto R1 = ^^NS::f;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R2 = ^^NS::g;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R3 = ^^NS::E1;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R4 = ^^NS::E2;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R5 = ^^NS::Sibling::f;	// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R6 = ^^NS::Inline::g;	// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
