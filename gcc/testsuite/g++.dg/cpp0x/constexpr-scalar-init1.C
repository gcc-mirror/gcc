// PR c++/126811 c++/127395
// { dg-do compile { target c++11 } }

// The static_asserts ensure that we actually test the pathway.

enum E { e0 = 0, e7 = 7 };
struct C { int m; int n; void mf (); };
using P = int *;
using PM = int C::*;			// scalar: takes the failing path
using PMF = void (C::*) ();		// RECORD_TYPE, so a different path
using CD = _Complex double;		// SCALAR_TYPE_P via ARITHMETIC_TYPE_P
typedef int V __attribute__((vector_size (16)));
typedef float VF __attribute__((vector_size (16)));

template <int> void scalars ()
{
  constexpr int i0 = int{};
  constexpr int i7 = int{7};
  constexpr char c0 = char{};
  constexpr bool b0 = bool{};
  constexpr bool b1 = bool{true};
  constexpr float f0 = float{};
  constexpr float f2 = float{2};
  constexpr double d0 = double{};
  constexpr double d1 = double{1};
  constexpr E ee = E{};
  constexpr P pp = P{};
  constexpr PM pm = PM{};
  constexpr CD cd = CD{};

  static_assert (i0 == 0, "int{}");
  static_assert (i7 == 7, "int{7}");
  static_assert (c0 == 0, "char{}");
  static_assert (b0 == false, "bool{}");
  static_assert (b1 == true, "bool{true}");
  static_assert (f0 == 0.0f, "float{}");
  static_assert (f2 == 2.0f, "float{2}");
  static_assert (d0 == 0.0, "double{}");
  static_assert (d1 == 1.0, "double{1}");
  static_assert (ee == e0, "E{}");
  static_assert (pp == nullptr, "P{}");
  static_assert (pm == nullptr, "PM{}");
  static_assert (__real cd == 0.0 && __imag cd == 0.0, "_Complex double{}");
}

template <int> void ptrmem ()
{
  constexpr PM null = PM{};		// empty: needs build_value_init,
  constexpr PM nullp = PM{nullptr};	// not build_zero_cst
					// one element: needs the C++
					// conversion, not fold_convert
  constexpr PM first = &C::m;
  constexpr PM second = PM{&C::n};

  static_assert (null == nullptr, "PM{}");
  static_assert (nullp == nullptr, "PM{nullptr}");
  static_assert (null != first, "null PM is not offset 0");
  static_assert (second == &C::n, "PM{&C::n}");
}

template <int> void vectors ()
{
  constexpr V v0 = V{};
  constexpr V v4 = V{1,2,3,4};
  constexpr VF vf0 = VF{};
  static_assert (v0[0] == 0, "V{}");
  static_assert (v4[0] == 1 && v4[3] == 4, "V{1,2,3,4}");
  static_assert (vf0[2] == 0.0f, "VF{}");
}

template <int> void ptrmemfunc ()
{
  constexpr PMF p = PMF{};
  static_assert (p == nullptr, "PMF{}");
}

struct S { int x; double y; };

template <int> void aggregates ()
{
  constexpr int a4[4] = {1,2,3,4};
  constexpr int a0[4] = {};
  constexpr S s = S{1,2.0};
  constexpr S sz = S{};
  static_assert (a4[0] == 1 && a4[3] == 4, "int[4] = {1,2,3,4}");
  static_assert (a0[0] == 0 && a0[3] == 0, "int[4] = {}");
  static_assert (s.x == 1 && s.y == 2.0, "S{1,2.0}");
  static_assert (sz.x == 0 && sz.y == 0.0, "S{}");
}

// The fix should not touch this.
template <int N> void dependent ()
{
  constexpr int i = int{N};
  constexpr double d = double{N};
  static_assert (i == 3, "int{N}");
  static_assert (d == 3.0, "double{N}");
}

// or this...
template <int> void not_constexpr ()
{
  int i = int{5};
  double d = double{};
  V v = V{1,2,3,4};
  (void) i; (void) d; (void) v;
}

// CONSTRUCTOR should not reach the effected path.
void nontemplate ()
{
  constexpr int i7 = int{7};
  constexpr double d1 = double{1};
  constexpr PM pm = PM{};
  constexpr V v4 = V{1,2,3,4};
  static_assert (i7 == 7, "int{7} outside a template");
  static_assert (d1 == 1.0, "double{1} outside a template");
  static_assert (pm == nullptr, "PM{} outside a template");
  static_assert (v4[3] == 4, "V{1,2,3,4} outside a template");
}

void use ()
{
  scalars<0> ();
  ptrmem<0> ();
  vectors<0> ();
  ptrmemfunc<0> ();
  aggregates<0> ();
  dependent<3> ();
  not_constexpr<0> ();
}
