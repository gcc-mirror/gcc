// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do compile { target c++23 } }

consteval int imm () { return 1; }
struct T {
  int (*fp) ();
  int x;
  int a[2];
};
constexpr T t{&imm, 1, {2, 3}};
constexpr const int *p1 = &t.x;
constexpr const int (*p2)[2] = &t.a;
const int *const *q1 = &p1;          // { dg-error "consteval-only" }
const int (*const *q2)[2] = &p2;     // { dg-error "consteval-only" }
