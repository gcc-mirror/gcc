// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

namespace A {
  int a;
  void foo ();
  struct S { int s; };
  template <typename T>
  T bar (T x) { return x; }
  template <int N>
  inline constexpr int b = N;
}
using A::a;
using A::foo;
using A::S;
using A::bar;
using A::b;
namespace A {
  constexpr auto r1 = ^^a;
  constexpr auto r2 = ^^foo;
  constexpr auto r3 = ^^S;
  constexpr auto r4 = ^^bar;
  constexpr auto r5 = ^^b;
}
constexpr auto r6 = ^^a;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r7 = ^^foo;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r8 = ^^S;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r9 = ^^bar;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r10 = ^^b;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
namespace B {
  inline namespace C {
    int c;
    void baz ();
    struct T { int t; };
    template <typename T>
    T qux (T x) { return x; }
    template <int N>
    inline constexpr int d = N;
  }
}
using B::C::c;
using B::baz;
using B::C::T;
using B::qux;
using B::C::d;
namespace B {
  constexpr auto r11 = ^^c;
  constexpr auto r12 = ^^baz;
  constexpr auto r13 = ^^T;
  constexpr auto r14 = ^^qux;
  constexpr auto r15 = ^^d;
}
constexpr auto r16 = ^^c;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r17 = ^^baz;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r18 = ^^T;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r19 = ^^qux;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r20 = ^^d;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
namespace B {
  inline namespace C {
    constexpr auto r21 = ^^c;
    constexpr auto r22 = ^^baz;
    constexpr auto r23 = ^^T;
    constexpr auto r24 = ^^qux;
    constexpr auto r25 = ^^d;
  }
}
