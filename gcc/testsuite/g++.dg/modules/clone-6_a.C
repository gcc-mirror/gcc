// PR c++/125359
// { dg-additional-options "-fmodules -Os" }
// { dg-module-cmi M }

export module M;

export void foo (int);

// The ctor is too large for the importer to inline.
export template <typename T> struct S {
  T n;
  inline S (T x) : n (x)
  {
    foo (1); foo (2); foo (3); foo (4); foo (5); foo (6); foo (7); foo (8);
    foo (n); foo (n+1); foo (n+2); foo (n+3); foo (n+4); foo (n+5); foo (n+6);
  }
};

template struct S<int>;
