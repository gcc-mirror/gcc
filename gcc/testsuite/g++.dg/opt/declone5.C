// PR c++/125359
// A thunk and the unified body it calls stand in together for one cdtor, so
// they have to be selected together at link time.

// A target without COMDAT groups has nothing to bind them with, 
// so we need to ensure that the unified body is emitted when used.

// { dg-do run }
// { dg-options "-fdeclone-ctor-dtor -save-temps -fdump-tree-gimple" }
// { dg-require-visibility "" }

struct V { int v; V () : v (1) {} };

template <typename T>
struct B : virtual V
{
  T n;
  __attribute__((noinline)) B (T x) : n (x * 3 + 1) {}
  __attribute__((noinline)) ~B () { n = 0; }
};

struct D : B<int>			// uses B<int>::C2
{
  D (int x) : B<int> (x) {}
};

B<int> *p;
D *q;

int
main ()
{
  p = new B<int> (2);			// uses B<int>::C1
  q = new D (5);
  int r = !(p->n == 7 && q->n == 16 && p->v == 1 && q->v == 1);
  delete p;
  delete q;
  return r;
}

// { dg-final { scan-assembler "_ZN1BIiEC4Ei" } }

// For cases we need to emit it - we make it hidden (it is an impl. detail).
// { dg-final { scan-hidden "_ZN1BIiEC4Ei" { target { ! comdat_group } } } }
// The C1/C2 clones are the interface and must stay as visible as the cdtor was.
// { dg-final { scan-assembler "_ZN1BIiEC1Ei" } }
// { dg-final { scan-not-hidden "_ZN1BIiEC1Ei" { target { ! comdat_group } } } }
// C2 is the clone the derived class uses, so it needs the same treatment as C1.
// { dg-final { scan-assembler "_ZN1BIiEC2Ei" } }
// { dg-final { scan-not-hidden "_ZN1BIiEC2Ei" { target { ! comdat_group } } } }

// The same applies to the dtor, which is why this test has one and deletes both
// objects: the unified body is hidden, the clones are not.
// { dg-final { scan-assembler "_ZN1BIiED4Ev" } }
// { dg-final { scan-hidden "_ZN1BIiED4Ev" { target { ! comdat_group } } } }
// { dg-final { scan-not-hidden "_ZN1BIiED1Ev" { target { ! comdat_group } } } }
// { dg-final { scan-not-hidden "_ZN1BIiED2Ev" { target { ! comdat_group } } } }

// D is a NON-TEMPLATE class whose implicit-inline cdtor is still one-only, which
// is a separate population from B<int> above; it must be treated the same way.
// { dg-final { scan-hidden "_ZN1DC4Ei" { target { ! comdat_group } } } }
// { dg-final { scan-not-hidden "_ZN1DC1Ei" { target { ! comdat_group } } } }

// The size win, asserted where the decision is MADE: the gimple dump is the
// front end's own output, so it separates what the front end did from anything
// the optimisers later do with it.  Each clone's whole body is a single
// forwarding call to the unified body, which the dump distinguishes by its
// extra in-charge parameter.  No assembly, so no object format and no call
// mnemonic is involved.
// { dg-final { scan-tree-dump-times {void B<int>::B \(struct B \* const this, int x\)\s+\{\s+B<int>::B \(this, 1, 0B, x\);\s+\}} 1 "gimple" } }
// { dg-final { scan-tree-dump-times {void B<int>::B \(struct B \* const this, const void \* \* __vtt_parm, int x\)\s+\{\s+B<int>::B \(this, 0, __vtt_parm, x\);\s+\}} 1 "gimple" } }
// ... and the same for the destructor, whose clones are a separate population.
// { dg-final { scan-tree-dump-times {void B<int>::~B \(struct B \* const this\)\s+\{\s+B<int>::~B \(this, 2, 0B\);\s+\}} 1 "gimple" } }
// { dg-final { scan-tree-dump-times {void B<int>::~B \(struct B \* const this, const void \* \* __vtt_parm\)\s+\{\s+B<int>::~B \(this, 0, __vtt_parm\);\s+\}} 1 "gimple" } }

// And over the whole program rather than one TU: no unified body survives the
// link as a global definition.  nm's letter case is what carries that, so it is
// restricted to Darwin, where hiding a definition does make it local.  A
// wider selector would need an effective target that probes locality rather
// than mere acceptance of the attribute: PE-COFF accepts it and applies it
// to the export table, leaving the symbol global.
// { dg-final { scan-symbol-not {[ \t][TW][ \t][^\n]*_Z[^\n]*[CD]4E} { target *-*-darwin* } } }
