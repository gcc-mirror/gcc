// PR c++/125359
// The forced-thunking case: cdtors that cannot be cloned.
//
// This is declone6.C with the cdtors marked noclone.  That matters because it
// is the one path on which the front end has no choice: declining to thunk
// would send a non-copyable body down the ordinary clone path, which sorry()s.
// So the thunks exist whatever the linkage decision turns out to be, and the
// unified body they call must be emitted by whichever TU is designated to emit
// the entity -- here the explicit instantiation definition in declone8-b.cc.
//
// The test is therefore that the program LINKS AND RUNS: a forced thunk whose
// body nobody emits is exactly the link failure this PR is about.

// { dg-do run }
// { dg-options "-std=gnu++20 -Os -save-temps" }
// { dg-additional-sources "declone8-b.cc" }

#include "declone8.h"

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
  int r = !(p->n != 0 && q->n != 0 && b_probe != 0);
  delete p;
  delete q;
  return r;
}

// This TU is not the emitter, so it must not define the unified body itself --
// it refers to the one the emitter publishes.  The reference is what keeps the
// test honest: if the forced path ever stopped thunking, this row would fail
// rather than the test passing without exercising anything.
// { dg-final { scan-assembler "_ZN1BIiEC4Ei" { target { ! comdat_group } } } }

// The designated emitter must publish the unified body, since the thunks in
// every other TU branch to it.
// { dg-final { scan-file declone8-b.s "_ZN1BIiEC4Ei" { target { ! comdat_group } } } }
// ... and the clones, which are what the ordinary callers reference.
// { dg-final { scan-file declone8-b.s "_ZN1BIiEC1Ei" { target { ! comdat_group } } } }
// { dg-final { scan-file declone8-b.s "_ZN1BIiEC2Ei" { target { ! comdat_group } } } }

// Over the whole program: the unified body is an implementation detail, so no
// global definition of one survives the link even though a TU had to emit it.
// nm's letter case is what carries that, so it is
// restricted to Darwin, where hiding a definition does make it local.  A
// wider selector would need an effective target that probes locality rather
// than mere acceptance of the attribute: PE-COFF accepts it and applies it
// to the export table, leaving the symbol global.
// { dg-final { scan-symbol-not {[ \t][TW][ \t][^\n]*_Z[^\n]*[CD]4E} { target *-*-darwin* } } }
