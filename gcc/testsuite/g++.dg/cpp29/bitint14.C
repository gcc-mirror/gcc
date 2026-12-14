// P3666R5 - Bit-precise integers
// { dg-do compile { target { c++29 && bitint575 } } }
// { dg-options "-pedantic-errors" }

enum A : _BitInt(15) { A0 = 0, A1 = 1 };
enum B : unsigned _BitInt(575) { B0 = 0, B1 = 1 };
enum C { C0 = 459875743wb, C1 = 3298437354uwb };
enum D { D0 = 61832600368276133515125630254911797508782837275302959978515764023224306276632966792579100265310761247399417856504034834837841258576687802491886538775473291979151693037174783wb, D1 };
// { dg-error "no integral type can represent all of the enumerator values for 'D'" "" { target *-*-* } .-1 } */
// { dg-error "overflow in enumeration values" "" { target *-*-* } .-2 } */
// { dg-warning "unsigned conversion from '_BitInt\\\(575\\\)' to '\[^'\n\r]*' changes value from" "" { target *-*-* } .-3 } */
