// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++29 } }

#include <compare>

struct A { decltype(auto) operator<=> (const A &) const = default; };
bool a = A() < A();
struct B { const auto operator<=> (const B &) const = default; };	// { dg-error "defaulted 'constexpr const auto B::operator<=>\\\(const B\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
auto b = B() <=> B();
bool c = B() < B();
template <class T> concept C = true;
struct D { C auto operator<=> (const D &) const = default; };
auto d = D() <=> D();
bool e = D() < D();
template <class T> concept E = false;
struct F { E auto operator<=> (const F &) const = default; };		// { dg-error "deduced return type does not satisfy placeholder constraints" }
auto f = F() <=> F();
bool g = F() < F();
struct G { int operator<=> (const G &) const = default; };		// { dg-error "defaulted 'int G::operator<=>\\\(const G\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
bool h = G() < G();
struct H { H (std::strong_ordering); };
struct I { H operator<=> (const I &) const = default; };		// { dg-error "defaulted 'H I::operator<=>\\\(const I\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
H i = I() <=> I();
struct J { int i; H operator<=> (const J &) const = default; };		// { dg-error "defaulted 'H J::operator<=>\\\(const J\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
H j = J() <=> J();
struct K { K (std::strong_ordering); operator int (); };
struct L { int i; K operator<=> (const L &) const = default; };		// { dg-error "defaulted 'K L::operator<=>\\\(const L\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
K k = L() <=> L();
struct M { int i; const std::strong_ordering &operator<=> (const M &) const = default; }; // { dg-error "defaulted 'const std::strong_ordering\\\& M::operator<=>\\\(const M\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
auto l = M() <=> M();
bool m = M() < M();
struct N { const std::strong_ordering &operator<=> (const N &) const = default; };	// { dg-error "defaulted 'const std::strong_ordering\\\& N::operator<=>\\\(const N\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
auto n = N() <=> N();
auto o = N() < N();
struct O { std::strong_ordering operator<=> (const O &) const noexcept (false) = default; };
static_assert (!noexcept (O() <=> O()));
static_assert (!noexcept (O() == O()));
struct P { O m; auto operator<=> (const P &) const = default; };
static_assert (!noexcept (P() <=> P()));
static_assert (!noexcept (P() == P()));
