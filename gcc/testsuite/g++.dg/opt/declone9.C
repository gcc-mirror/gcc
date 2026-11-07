// PR c++/125359
// The source cannot name a unified body, so a visibility specified for the
// class, as libstdc++ does for namespace std, applies only to the clones.

// { dg-do compile }
// { dg-options "-fdeclone-ctor-dtor" }
// { dg-require-visibility "" }

template <typename T>
struct __attribute__((visibility ("default"))) B
{
  T n;
  __attribute__((noinline)) B (T x) : n (x * 3 + 1) {}
};

struct D : B<int>			// uses B<int>::C2
{
  D (int x) : B<int> (x) {}
};

B<int> b (2);				// uses B<int>::C1
D d (5);

// { dg-final { scan-hidden "_ZN1BIiEC4Ei" { target { ! comdat_group } } } }
// { dg-final { scan-not-hidden "_ZN1BIiEC1Ei" { target { ! comdat_group } } } }
// { dg-final { scan-not-hidden "_ZN1BIiEC2Ei" { target { ! comdat_group } } } }
