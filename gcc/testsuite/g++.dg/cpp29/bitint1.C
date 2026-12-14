// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

void
foo (int x)
{
  _BitInt (1) a;
  signed _BitInt (1) b;
  _BitInt (0) c;		// { dg-error "'_BitInt' argument '0' is not a positive integer constant expression" }
  unsigned _BitInt (0) d;	// { dg-error "'_BitInt' argument '0' is not a positive integer constant expression" }
  _BitInt (-42) e;		// { dg-error "narrowing conversion of '-42' from 'int' to '\[^'\n\r]*'" }
  _BitInt (-5) unsigned f;	// { dg-error "narrowing conversion of '-5' from 'int' to '\[^'\n\r]*'" }
  _BitInt (4294967295ULL) g;	// { dg-error "'_BitInt' argument '4294967295' is larger than 'BITINT_MAXWIDTH' '\[0-9]+'" }
  long _BitInt (42) h;		// { dg-error "'long' specified with '_BitInt\\\(42\\\)'" }
  long long _BitInt (42) i;	// { dg-error "'long long' specified with '_BitInt\\\(42\\\)'" }
  _BitInt (42) long j;		// { dg-error "'long' specified with '_BitInt\\\(42\\\)'" }
  _BitInt (42) long long k;	// { dg-error "'long long' specified with '_BitInt\\\(42\\\)'" }
  short _BitInt (42) l;		// { dg-error "'short' specified with '_BitInt\\\(42\\\)'" }
  _BitInt (42) short m;		// { dg-error "'short' specified with '_BitInt\\\(42\\\)'" }
  _Complex _BitInt (42) n;	// { dg-error "complex invalid for 'n'" }
  _BitInt (42) _Complex o;	// { dg-error "complex invalid for 'o'" }
  int _BitInt (42) p;		// { dg-error "two or more data types in declaration of 'p'" }
  _BitInt (42) int q;		// { dg-error "two or more data types in declaration of 'q'" }
  _BitInt (x) r;		// { dg-error "'x' is not a constant expression" }
}				// { dg-error "'_BitInt' argument is not an integer constant expression" "" { target *-*-* } .-1 }
