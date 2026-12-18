// { dg-do compile { target c++26 } }
// Test using enum.

enum class Color { R, G, B };
struct S { using enum Color; };

static_assert(S::R == Color::R);
static_assert(^^Color::R != ^^Color::G);
static_assert([:^^Color::R:] == Color::R);
constexpr auto r = ^^S::R; // { dg-error {'\^\^' cannot be applied to a using-declaration} }
