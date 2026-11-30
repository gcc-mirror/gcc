// PR c++/77572
// { dg-do compile }
// { dg-options "-fsigned-char" }

template<char> struct A;
A<'\324'> a;	// { dg-error "A<'\\\\324'>" }

template<const char *> struct S;
S<"t\324"> s;	// { dg-error "'\"t\\\\324\"'" }
