// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-pedantic" }
// { dg-require-effective-target bitint }

auto a = 123wb;		// { dg-warning "'wb' literal suffixes before C\\\+\\\+29 are a GCC extension" "" { target c++26_down } }
auto b = 234uwb;	// { dg-warning "'wb' literal suffixes before C\\\+\\\+29 are a GCC extension" "" { target c++26_down } }
_BitInt(1) c;		// { dg-warning "'_BitInt' only available with" "" { target c++26_down } }
unsigned _BitInt(1) d;	// { dg-warning "'_BitInt' only available with" "" { target c++26_down } }
_BitInt(1) signed e;	// { dg-warning "'_BitInt' only available with" "" { target c++26_down } }
