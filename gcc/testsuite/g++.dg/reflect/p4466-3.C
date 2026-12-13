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
constexpr auto r1 = ^^A::a;
constexpr auto r2 = ^^A::foo;
constexpr auto r3 = ^^A::S;
constexpr auto r4 = ^^A::bar;
constexpr auto r5 = ^^A::b;
using A::a;
using A::foo;
using A::S;
using A::bar;
using A::b;
constexpr auto r6 = ^^::a;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r7 = ^^::foo;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r8 = ^^::S;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r9 = ^^::bar;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r10 = ^^::b;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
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
constexpr auto r11 = ^^B::c;
constexpr auto r12 = ^^B::baz;
constexpr auto r13 = ^^B::T;
constexpr auto r14 = ^^B::qux;
constexpr auto r15 = ^^B::d;
using B::C::c;
using B::baz;
using B::C::T;
using B::qux;
using B::C::d;
constexpr auto r16 = ^^::c;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r17 = ^^::baz;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r18 = ^^::T;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r19 = ^^::qux;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r20 = ^^::d;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
enum class E {
  E0, E1
};
using enum E;
constexpr auto r21 = ^^E0;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r22 = ^^::E1;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
enum F {
  F0, F1
};
constexpr auto r23 = ^^F0;
constexpr auto r24 = ^^::F1;
using enum F;
constexpr auto r25 = ^^F0;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto r26 = ^^::F1;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
