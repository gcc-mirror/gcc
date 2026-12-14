// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

template <int N> struct A { void foo (_BitInt(N)); };
template <int N> void A <N>::foo (_BitInt(N)) {}	// { dg-bogus "no declaration matches" }

template <int N> struct B { static _BitInt(N) m; };
template <int N> _BitInt(N) B <N>::m;			// { dg-bogus "conflicting declaration" }

template <int N> void bar (_BitInt(N));
template <int N> void bar (_BitInt(N));

int
main ()
{
  bar <5> (0wb);					// { dg-bogus "call of overloaded 'bar<5>\\\(_BitInt\\\(1\\\)\\\)' is ambiguous" }
}
