// PR c++/125359
// A cdtor whose linkage is DECIDED and which this translation unit therefore
// emits must still be decloned: the C1/C2 clones become thunks and the unified
// C4 body is emitted.  That body must not be published.  Whether a C4 exists at
// all is a private consequence of the flags the defining TU was built with, so
// no other TU may name one.

// { dg-do run }
// { dg-options "-fdeclone-ctor-dtor -save-temps -fdump-tree-gimple" }

struct V { int v; V (); };
V::V () : v (1) {}

struct B : virtual V
{
  int n;
  B (int);
};

B::B (int x) : n (x * 3 + 1) {}

struct D : B				// uses B::C2
{
  D (int x) : B (x) {}
};

B *p;
D *q;

int
main ()
{
  p = new B (2);			// uses B::C1
  q = new D (5);
  return !(p->n == 7 && q->n == 16 && p->v == 1 && q->v == 1);
}

// { dg-final { scan-assembler "_ZN1BC4Ei" } }
// { dg-final { scan-assembler-not "globa?l\[^\n\]*_ZN1BC4Ei" } }

// The size win, asserted where the decision is MADE: the gimple dump is the
// front end's own output, so it separates what the front end did from anything
// the optimisers later do with it.  Each clone's whole body is a single
// forwarding call to the unified body, which the dump distinguishes by its
// extra in-charge parameter.  No assembly, so no object format and no call
// mnemonic is involved.
// { dg-final { scan-tree-dump-times {void B::B \(struct B \* const this, int x\)\s+\{\s+B::B \(this, 1, 0B, x\);\s+\}} 1 "gimple" } }
// { dg-final { scan-tree-dump-times {void B::B \(struct B \* const this, const void \* \* __vtt_parm, int x\)\s+\{\s+B::B \(this, 0, __vtt_parm, x\);\s+\}} 1 "gimple" } }

// The same objective stated over the whole program rather than one TU: no
// unified body survives the link as a global definition.  nm's letter case is what carries that, so it is
// restricted to Darwin, where hiding a definition does make it local; D::C4
// here is one-only and relies on exactly that.  A wider selector would need
// an effective target that probes locality rather than mere acceptance of
// the attribute: PE-COFF accepts it and applies it to the export table,
// leaving the symbol global.
// { dg-final { scan-symbol-not {[ \t][TW][ \t][^\n]*_Z[^\n]*[CD]4E} { target *-*-darwin* } } }
