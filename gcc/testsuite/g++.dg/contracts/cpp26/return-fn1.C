// Contracts after non-trailing-return declarators of functions
// returning function pointers or references are valid and enforced.
// { dg-do compile { target c++14 } }
// { dg-additional-options "-fcontracts" }

int (*f ())() pre (true) { return nullptr; }	// OK
int (&r ())() pre (true);			// OK
constexpr int (*g ())()
  pre (false) // { dg-error "contract predicate is false" }
{ return nullptr; }
constexpr auto v = g ();	// { dg-message "expansion" }
