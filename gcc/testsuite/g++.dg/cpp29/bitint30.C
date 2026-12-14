// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

template <typename T>
struct S { static constexpr bool v = false; };

template <int N>
struct S <unsigned _BitInt(N)> { static constexpr bool v = true; };

template <int N>
constexpr bool
foo ()
{
  return S <unsigned _BitInt(42 > N ? 42 : N)>::v;	// { dg-bogus "template argument 1 is invalid" }
}

static_assert (foo <0> (), "");
static_assert (foo <64> (), "");
