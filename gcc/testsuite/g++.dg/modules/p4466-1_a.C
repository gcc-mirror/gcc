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

export module foo;

export namespace NS {
  using NS::Enum1;
  using NS::E1;
  using NS::Enum2;
  using NS::E2;
  using NS::f;
  namespace Inline {
    using NS::Inline::f;
    using NS::Inline::g;
  }
  namespace Sibling {
    using NS::Sibling::f;
  }
  using NS::g;
}
