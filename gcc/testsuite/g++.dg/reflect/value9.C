// PR c++/125820
// P4101R1, Consteval-only Values for C++26
// { dg-do compile { target c++20 } }
// Reflection not enabled; P4101 is a DR so this has to work without any of the
// C++26 reflection machinery.

consteval int g () { return 1; }
consteval auto h () { return &g; }

constexpr auto a1 = h ();
auto a2 = h ();			  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
constinit auto a3 = h ();	  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
constexpr auto a4 = &g;
auto a5 = &g;			  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }

constexpr auto &r1 = g;
auto &r2 = g;			  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }

struct O { consteval int mf () const { return 1; } };
constexpr auto pm1 = &O::mf;
auto pm2 = &O::mf;		  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }

consteval int f () { return 1; }
constexpr auto fp = &f;

static_assert (h () != nullptr);
static_assert (&O::mf != nullptr);
constexpr bool b1 = h () == &g;
int arr[h () == &g ? 2 : 1];

int u1 () { return f (); }
int u2 () { return (*f) (); }	// { dg-error "consteval-only value outside" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// We fold fp to f and don't detect the error.
int u3 () { return (*fp) (); }	// { dg-error "taking address of an immediate function" "" { xfail *-*-* } }
// And this should probably be rejected as well.
int u4 () { return fp (); }

consteval int fv (int i) { return i; }
constexpr auto fvp = &fv;
int u5 (int i) { return (*fvp) (i); }	// { dg-error "not a constant expression" }

void
fn ()
{
  auto p = h ();  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }

  auto p2 = &g;	// { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }

  int i = (&g, 42);   // { dg-error "initializer of non-.constexpr. variable .i. uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
}

constexpr void
cfn ()
{
  auto p = h ();  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }

  auto p2 = &g;	// { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
}

void
fn2 ()
{
  auto pm = &O::mf;		  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
  (void) pm;
}

consteval int
fn3 (O o)
{
  // All fine: immediate function context.
  auto pm = &O::mf;
  constexpr auto cpm = &O::mf;
  constexpr auto cp = h ();
  return (o.*pm) () + (o.*cpm) () + (*cp) ();
}

// This may be invalid and only accepted due to extra folding we perform?
int use1 (O o) { return (o.*pm1) (); }
consteval int use2 (O o) { return (o.*pm1) (); }

void
fn4 (O o)
{
  static constexpr auto spm = &O::mf;
  constexpr auto lpm = &O::mf;
  // These are probably only accepted due to overzealous folding too.
  (o.*spm) ();
  (o.*lpm) ();
}

void
fn5 ()
{
  (void) sizeof (h ());
  using T = decltype (&g);
  using U = decltype (&O::mf);
  static_assert (sizeof (T) == sizeof (T));
  static_assert (sizeof (U) == sizeof (U));
}

#if __cpp_if_consteval >= 202106L
constexpr int
fn6 ()
{
  if consteval
    {
      auto p = h ();
      return (*p) ();
    }
  else
    {
      return 0;
    }
}
static_assert (fn6 () == 1);
#endif

void fn7 () { h (); }		  // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn8 () { if (h () != nullptr); } // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn9 () { auto p = h (); }	  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
void fn10 () { (void) h (); }	  // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn11 () { h (), 0; }	  // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn12 () { bool b = h () == &g; }	// { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
struct S { int (*p)(); };
consteval S k () { return { &g }; }
void fn13 () { k (); }		  // { dg-error "consteval-only value" }
void fn14 () { if (k ().p) ; }	  // { dg-error "consteval-only value" }
void fn15 () { bool b = &g == nullptr; }	// { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
void fn16 () { if (h () == &g) ; }	  // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn17 () { bool b = h () == h (); }	    // { dg-error "consteval-only value" "PR127478" { xfail *-*-* } }
void fn18 () { bool b = h () != nullptr; }    // { dg-error "consteval-only value" "PR127478" { xfail *-*-* } }
void fn19 () { bool b; b = h () == &g; }  // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }

void
fn20 ()
{
  k ();	  // { dg-error "consteval-only value" }
  k ();	  // { dg-error "consteval-only value" }
  k ();	  // { dg-error "consteval-only value" }
  k ();	  // { dg-error "consteval-only value" }
}

void fn21 () { if (k ().p != nullptr) ; } // { dg-error "consteval-only value" }
void fn22 () { bool b = k ().p; }	  // { dg-error "consteval-only value" "PR127478" { xfail *-*-* } }
void fn23 () { int i = k ().p (); }	  // { dg-error "consteval-only value" "PR127478" { xfail *-*-* } }
struct T { int i; int (*p)(); };
consteval T t () { return { 42, &g }; }
void fn24 () { int i = t ().i; }	  // { dg-error "consteval-only value" "PR127478" { xfail *-*-* } }
void fn25 () { bool b; b = k ().p; }	  // { dg-error "consteval-only value" }
void fn26 () { while (k ().p) break; }	  // { dg-error "consteval-only value" }
bool fn27 () { return k ().p != nullptr; }  // { dg-error "consteval-only value" }
void fn28 (bool x) { if (k ().p && x) ; }   // { dg-error "consteval-only value" }
void fn29 (bool x) { if (x && k ().p) ; }   // { dg-error "consteval-only value" }
int (*q) ();
void fn30 () { if (!h ()) ; }	    // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn31 () { if (h ()) ; }	    // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn32 () { if (h () == q) ; }   // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// This is not expected to work before P3496.
void fn33 () { int i; i = h () (); }  // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn34 () { if (h () () == 1) ; }  // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
void fn35 () { int i = h () (); }     // { dg-error "consteval-only value" "PR127478" { xfail *-*-* } }
void fn36 () { &g; }		  // { dg-error "taking address of an immediate function" }
void fn37 () { &O::mf; }	  // { dg-error "taking address of an immediate function" }

void (*fnp) ();
consteval void cf () { }
void nf () { }

void
fn38 ()
{
  (void) (fnp == fnp);
  (void) (fnp == &cf);		  // { dg-error "taking address of an immediate function" }
  fnp = &nf;
  fnp = &cf;			  // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
}
struct A { int (*fp) (); };
constexpr A tbl[] = { { &g }, { &g } };
struct A2 { int (O::*fp) () const; };
constexpr A2 tbl2[] = { { &O::mf }, { &O::mf } };

constexpr const A *pp = &tbl[0];
const A *fpp () { return pp; }	  // { dg-error "consteval-only value" }

constexpr const A2 *pp2 = &tbl2[0];
const A2 *fpp2 () { return pp2; }  // { dg-error "consteval-only value" }

consteval int use3 () { return tbl[0].fp (); }
// These are probably only accepted due to overzealous folding too.
int use4 () { return tbl[1].fp (); }
constexpr int use5 () { return tbl[0].fp (); }

template <auto>
constexpr void
ex ()
{
  auto x = h ();
}
auto pex = &ex<0>;		  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }

auto lam = [] { return h (); };
constexpr auto lv1 = lam ();
auto lv2 = lam ();		  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }
auto lv3 = &decltype (lam)::operator ();  // { dg-error "uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
// { dg-message "add .constexpr." "" { target *-*-* } .-2 }

template <auto V> struct C { };
auto c1 = C<&g> ();
auto c2 = C<&O::mf> ();
auto c3 = C<h ()> ();

// Subexpressions of an immediate invocation.
consteval int call (int (*p) ()) { return p (); }
int x = call (&g);
void fn39 () { int y = call (h ()); }
