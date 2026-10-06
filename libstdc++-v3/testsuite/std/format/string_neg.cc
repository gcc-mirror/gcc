// { dg-do compile { target c++20 } }

#include <format>

auto s = std::format(" {9} "); // { dg-error "call to consteval function" }
// { dg-error "invalid.arg.id" "" { target *-*-* } 0 }

struct X { };
std::format_string<X> str(""); // { dg-error "here" }
// { dg-error "std::formatter must be specialized" "" { target *-*-* } 0 }

auto s2 = std::format("{:?}", "abcd"); // { dg-warning "expansion of" "" { target c++20_down } 0 }
// { dg-warning "warning.*escaped output.*23 feature" "" { target c++20_down } 0 }
// { dg-bogus "warning.*escaped output.*23 feature" "" { target c++23 } 0 }

// { dg-prune-output "use of deleted function" }
