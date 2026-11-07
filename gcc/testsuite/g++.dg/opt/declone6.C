// PR c++/125359
// The explicit instantiation declaration case, with no library involved.
//
// declone6.h holds inline definitions plus `extern template struct B<int>;', so
// the bodies are VISIBLE in both TUs while neither is told to emit them, and
// declone6-b.cc is the one designated emitter.  The program is exactly what
// [temp.explicit] asks for.
//
// At -Os the clones become forwarding thunks to a unified C4 body.  Inlining a
// thunk here materialises a call to that C4 -- but no source can name a C4, so
// no TU can be asked to export one, and this TU is not the emitter.  Before the
// fix this TU was left referencing __ZN1BIiEC4Ei; after it, it references the
// C1 and C2 clones, which are exactly the symbols the emitter publishes.

// { dg-do run }
// { dg-options "-std=gnu++20 -Os -save-temps" }
// { dg-additional-sources "declone6-b.cc" }

#include "declone6.h"

struct D : B<int>			// derived: uses B<int>::C2 (base-object ctor)
{
  D (int x) : B<int> (x) {}
};

B<int> *p;
D *q;

int
main ()
{
  p = new B<int> (2);			// uses B<int>::C1 (complete-object ctor)
  q = new D (5);
  return !(p->n != 0 && q->n != 0 && b_probe != 0);
}

// { dg-final { scan-assembler-not "_ZN1BIiEC4Ei" { target { ! comdat_group } } } }
// Both clones, separately: a single C[12] pattern is satisfied by half the shape.
// These are also what keeps the test HONEST -- if the ctor ever became small enough
// to inline wholesale, this TU would reference neither clone and these rows fail
// rather than the test passing without exercising anything.
// { dg-final { scan-assembler "_ZN1BIiEC1Ei" { target { ! comdat_group } } } }
// { dg-final { scan-assembler "_ZN1BIiEC2Ei" { target { ! comdat_group } } } }

// The designated emitter is the TU where the decision is visible, so scan it too.
// It must publish the clones and must NOT have been asked for a unified body.
// { dg-final { scan-file-not declone6-b.s "_ZN1BIiEC4Ei" { target { ! comdat_group } } } }
// { dg-final { scan-file declone6-b.s "_ZN1BIiEC1Ei" { target { ! comdat_group } } } }
// { dg-final { scan-file declone6-b.s "_ZN1BIiEC2Ei" { target { ! comdat_group } } } }

// ... and in that same TU the COPY ctor IS decloned -- its unified body is emitted,
// and hidden -- because nothing forced it out during the parse.  That is the
// control: it shows declone is active there, so the absent C4 above is a decision
// about this cdtor and not declone being disabled.  Whether the clones then keep
// the call or copy that body back is the inliner's business, and at -Os this one
// is small enough that they copy it; the decloning is what is asserted here.
// { dg-final { scan-file declone6-b.s "_ZN1BIiEC4ERKS0_" { target { ! comdat_group } } } }

// Over the whole program: no unified body is left as a global definition.  nm's letter case is what carries that, so it is
// restricted to Darwin, where hiding a definition does make it local.  A
// wider selector would need an effective target that probes locality rather
// than mere acceptance of the attribute: PE-COFF accepts it and applies it
// to the export table, leaving the symbol global.
// { dg-final { scan-symbol-not {[ \t][TW][ \t][^\n]*_Z[^\n]*[CD]4E} { target *-*-darwin* } } }
