// { dg-do compile { target c++26 } }

// We also test this elsewhere but we only crashed when there were no other
// errors.
void fn (decltype(^^::)) {}
