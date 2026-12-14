// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

using size_t = decltype (sizeof 0);

template <int N>
void foo (_BitInt (N));			// { dg-error "'_BitInt' argument '0' is not a positive integer constant expression" }
					// { dg-error "'_BitInt' argument '\[0-9]*' is larger than 'BITINT_MAXWIDTH' '\[0-9]*'" "" { target *-*-* } .-1 }
template <size_t N>
void bar (_BitInt (N + 1));

void
baz ()
{
  foo <0> (0);				// { dg-error "no matching function for call to 'foo<0>\\\(int\\\)'" }
  foo <1> (0);
  foo <__BITINT_MAXWIDTH__> (0);
  foo <__BITINT_MAXWIDTH__ + 1> (0);	// { dg-error "no matching function for call to 'foo<\\\(\[0-9]* \\\+ 1\\\)>\\\(int\\\)'" }
  bar <26> (0);
  bar (123456789wb);			// { dg-error "no matching function for call to 'bar\\\(_BitInt\\\(28\\\)\\\)'" }
  bar <27> (123456789wb);
}
