// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-require-effective-target bitint }

_BitInt(63) a;					// { dg-error "'_BitInt' only available with" "" { target c++26_down } }
signed _BitInt(15) b;				// { dg-error "'_BitInt' only available with" "" { target c++26_down } }
unsigned _BitInt(31) c;				// { dg-error "'_BitInt' only available with" "" { target c++26_down } }
int d = 21wb;					// { dg-error "'wb' literal suffixes before C\\\+\\\+29 are a GCC extension" "" { target c++26_down } }
long long e = 60594869054uwb;			// { dg-error "'wb' literal suffixes before C\\\+\\\+29 are a GCC extension" "" { target c++26_down } }
__extension__ _BitInt(63) f;
__extension__ _BitInt(15) g;
__extension__ unsigned _BitInt(31) h;
int i = __extension__ 21wb;			// { dg-error "'wb' literal suffixes before C\\\+\\\+29 are a GCC extension" "" { target c++26_down } }
long long j = __extension__ 60594869054uwb;	// { dg-error "'wb' literal suffixes before C\\\+\\\+29 are a GCC extension" "" { target c++26_down } }
#if 0wb == 0					// { dg-error "'wb' literal suffixes before C\\\+\\\+29 are a GCC extension" "" { target c++26_down } }
#endif
#if 0uwb == 0					// { dg-error "'wb' literal suffixes before C\\\+\\\+29 are a GCC extension" "" { target c++26_down } }
#endif
