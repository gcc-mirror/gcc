// P3666R5 - Bit-precise integers
// Test module streaming of dependent and non-dependent _BitInt types.
// { dg-module-do run }
// { dg-additional-options "-fmodules-ts -Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

export module bitint;
// { dg-module-cmi bitint }

// Class template with dependent _BitInt member and member function.
export template<int N>
struct A
{
  _BitInt(N) m;
  constexpr _BitInt(N) get (_BitInt(N) x) const { return x + m; }
};

// Function templates with dependent signed/unsigned _BitInt in their
// signature.
export template<int N>
constexpr _BitInt(N) qux (_BitInt(N) x) { return x * 2 - 1; }

export template<int N>
constexpr unsigned _BitInt(N) uqux (unsigned _BitInt(N) x) { return x - 1uwb; }

// Mergeable pattern with a dependent bit-precise type, whose
// instantiations are constant evaluated in the importing TU.
export template<int N>
constexpr _BitInt(N + 1) var = _BitInt(N + 1) (N * 3);

// Non-dependent bit-precise integer types.
export struct B
{
  _BitInt(37) a;
  unsigned _BitInt(7) b;
};

// Enumeration with bit-precise underlying type.
export enum E : _BitInt(5) { E1 = -15, E2 = 15 };
export constexpr E ev = E2;
