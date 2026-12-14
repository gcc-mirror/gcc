// { dg-do compile { target c++11 } }

struct S;
struct W { int w; };
union U { int u; long v; };
using A = __make_unsigned (S);		// { dg-error "'make_unsigned' on non-integral or 'bool' type 'S'" }
using B = __make_unsigned (W);		// { dg-error "'make_unsigned' on non-integral or 'bool' type 'W'" }
using C = __make_unsigned (U);		// { dg-error "'make_unsigned' on non-integral or 'bool' type 'U'" }
using D = __make_unsigned (double);	// { dg-error "'make_unsigned' on non-integral or 'bool' type 'double'" }
using E = __make_unsigned (const bool);	// { dg-error "'make_unsigned' on non-integral or 'bool' type 'const bool'" }
