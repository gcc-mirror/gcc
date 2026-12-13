// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

namespace {
  int a;
  void foo ();
  struct S { int s; };
  template <typename T>
  T bar (T x) { return x; }
  template <int N>
  inline constexpr int b = N;
}
constexpr auto r1 = ^^a;
constexpr auto r2 = ^^foo;
constexpr auto r3 = ^^S;
constexpr auto r4 = ^^bar;
constexpr auto r5 = ^^b;
using ::a;
using ::foo;
using ::S;
using ::bar;
using ::b;
constexpr auto r6 = ^^a;
constexpr auto r7 = ^^foo;
constexpr auto r8 = ^^S;
constexpr auto r9 = ^^bar;
constexpr auto r10 = ^^b;
inline namespace A {
  int c;
  void baz ();
  struct T { int t; };
  template <typename T>
  T qux (T x) { return x; }
  template <int N>
  inline constexpr int d = N;
}
constexpr auto r11 = ^^c;
constexpr auto r12 = ^^baz;
constexpr auto r13 = ^^T;
constexpr auto r14 = ^^qux;
constexpr auto r15 = ^^d;
using ::c;
using ::baz;
using ::T;
using ::qux;
using ::d;
constexpr auto r16 = ^^c;
constexpr auto r17 = ^^baz;
constexpr auto r18 = ^^T;
constexpr auto r19 = ^^qux;
constexpr auto r20 = ^^d;
inline namespace B {
  int e;
  void corge ();
  struct U { int u; };
  template <typename T>
  T waldo (T x) { return x; }
  template <int N>
  inline constexpr int f = N;
}
constexpr auto r21 = ^^e;
constexpr auto r22 = ^^corge;
constexpr auto r23 = ^^U;
constexpr auto r24 = ^^waldo;
constexpr auto r25 = ^^f;
using namespace B;
constexpr auto r26 = ^^e;
constexpr auto r27 = ^^corge;
constexpr auto r28 = ^^U;
constexpr auto r29 = ^^waldo;
constexpr auto r30 = ^^f;
inline namespace A {
  constexpr auto r31 = ^^c;
  constexpr auto r32 = ^^baz;
  constexpr auto r33 = ^^T;
  constexpr auto r34 = ^^qux;
  constexpr auto r35 = ^^d;
}
inline namespace B {
  constexpr auto r36 = ^^e;
  constexpr auto r37 = ^^corge;
  constexpr auto r38 = ^^U;
  constexpr auto r39 = ^^waldo;
  constexpr auto r40 = ^^f;
}
