// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fmodules -Wno-global-module" }
// { dg-module-cmi foo }

module;

namespace NS {
  enum class Enum1 { E1 };
  using Enum1::E1;			// not reflection-transparent
  enum Enum2 { E2 };
  using Enum2::E2;			// not reflection-transparent
  inline namespace Inline {
    void f();
    void g();
  }
  inline namespace Sibling {
    using Inline::g;			// not reflection-transparent
  }
  using Inline::f;			// reflection-transparent
  void h();
  using NS::h;				// reflection-transparent
  void i();
  inline namespace Inline {
    using NS::i;			// not reflection-transparent
  }
}

export module foo;

export namespace NS {
  using NS::Enum1;
  using NS::E1;
  using NS::Enum2;
  using NS::E2;
  inline namespace Inline {
    using NS::Inline::f;
    using NS::Inline::g;
    using NS::Inline::i;
  }
  inline namespace Sibling {
    using NS::Sibling::g;
  }
  using NS::f;
  using NS::h;
  using NS::i;
}
