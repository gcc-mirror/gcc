// PR c++/126811 c++/127439 c++/127593
// { dg-do compile { target c++11 } }

// This covers a CONSTRUCTOR holding both
//   * an already-folded NSDMI sub-tree
//   * an undigested IMPLICIT_CONV_EXPR

struct A { double m = 1; };		// NSDMI -> FLOAT_EXPR once digested

// The constructor is deliberately DECLARED BUT NOT DEFINED: that is what
// leaves the conversion from "" 

struct a { constexpr a (const char *); }; // { dg-warning {inline function 'constexpr a::a.const char..' used but never defined} }

struct Mix { A x; a y; };

template <typename> void copy_list_init ()
{
  constexpr Mix m = { {}, "" };
  (void) m;
}

template <typename> void direct_list_init ()
{
  constexpr Mix m{ {}, "" };
  (void) m;
}

// Nested case.
template <typename> void nested ()
{
  constexpr A x[]{ {} };
  (void) x;
}

// opposite requirement in the same syntax.
template <typename> void array_of_class ()
{
  constexpr a c[] = { "" };
  (void) c;
}

#if __cplusplus >= 202002L
// Designated initializers put the two halves at the SAME level with nothing
// nested: `m` comes from the NSDMI, `y` from the conversion.
struct Mix2 { double m = 1; a y; };

template <typename> void designated ()
{
  constexpr Mix2 v{ .y = "" };
  (void) v;
}
#endif

// Value coverage for the same shape with a DEFINED constructor, so the
// initializer really is constant-evaluated and the result can be checked.
// This is the case a fix must not silently break while stopping the ICEs.
struct b { constexpr b (const char *s) : p (s) {} const char *p; };
struct MixDef { A x; b y; };

template <typename> void values ()
{
  constexpr MixDef m{ {}, "" };
  static_assert (m.x.m == 1.0, "NSDMI half");
  static_assert (m.y.p[0] == 0, "converted half");
}

// The same mixture reached through a real instantiation takes a different route
// inside tsubst (non-null ARGS), and used to ICE there too rather than give this
// diagnostic.
template <typename> void instantiated ()
{
  constexpr Mix m = { {}, "" };	// { dg-error "used before its definition" }
  (void) m;
}

void use ()
{
  nested<int> ();
  instantiated<int> ();
  values<int> ();
}
