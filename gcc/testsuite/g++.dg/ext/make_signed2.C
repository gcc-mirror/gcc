// { dg-do compile { target c++11 } }

struct S;
struct W { int w; };
union U { int u; long v; };
using A = __make_signed (S);		// { dg-error "'make_signed' on non-integral or 'bool' type 'S'" }
using B = __make_signed (W);		// { dg-error "'make_signed' on non-integral or 'bool' type 'W'" }
using C = __make_signed (U);		// { dg-error "'make_signed' on non-integral or 'bool' type 'U'" }
using D = __make_signed (double);	// { dg-error "'make_signed' on non-integral or 'bool' type 'double'" }
using E = __make_signed (const bool);	// { dg-error "'make_signed' on non-integral or 'bool' type 'const bool'" }
