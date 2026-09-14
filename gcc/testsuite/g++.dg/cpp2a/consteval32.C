// { dg-do compile { target c++20 } }

consteval int foo ()  { return 42; }
int bar () { return (*(&foo)) (); } // { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
