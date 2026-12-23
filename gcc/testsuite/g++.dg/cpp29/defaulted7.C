// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++14 } }
// { dg-options "" }

namespace std {
  template <typename T>
    struct remove_reference
    { using type = T; };

  template <typename T>
    struct remove_reference <T &>
    { using type = T; };

  template <typename T>
    struct remove_reference <T &&>
    { using type = T; };

  template <typename T>
    constexpr typename std::remove_reference <T>::type &&
    move(T &&t) noexcept
    { return static_cast <typename std::remove_reference <T>::type &&>(t); }
}

struct A {
  int a;
  auto &operator= (const A &) = default;		// { dg-warning "deducing return type of 'auto\\\& A::operator=\\\(const A\\\&\\\)' only available with" "" { target c++26_down } }
  auto &operator= (A &&) = default;			// { dg-warning "deducing return type of 'auto\\\& A::operator=\\\(A\\\&\\\&\\\)' only available with" "" { target c++26_down } }
};

struct B {
  int b;
  decltype(auto) operator= (const B &) = default;	// { dg-warning "deducing return type of 'decltype\\\(auto\\\) B::operator=\\\(const B\\\&\\\)' only available with" "" { target c++26_down } }
  decltype(auto) operator= (B &&) = default;		// { dg-warning "deducing return type of 'decltype\\\(auto\\\) B::operator=\\\(B\\\&\\\&\\\)' only available with" "" { target c++26_down } }
};

struct C {
  int c;
  auto &&operator= (const C &) = default;		// { dg-warning "deducing return type of 'auto\\\&\\\& C::operator=\\\(const C\\\&\\\)' only available with" "" { target c++26_down } }
  auto &&operator= (C &&) = default;			// { dg-warning "deducing return type of 'auto\\\&\\\& C::operator=\\\(C\\\&\\\&\\\)' only available with" "" { target c++26_down } }
};

void
foo (A x, A &y)
{
  A z[2];
  z[0] = x;
  z[1] = std::move (y);
  A &(A::*copy) (const A &) = &A::operator=;
  A &(A::*move) (A &&) = &A::operator=;
}

void
bar (B x, B &y)
{
  B z[2];
  z[0] = x;
  z[1] = std::move (y);
  B &(B::*copy) (const B &) = &B::operator=;
  B &(B::*move) (B &&) = &B::operator=;
}

void
baz (C x, C &y)
{
  C z[2];
  z[0] = x;
  z[1] = std::move (y);
  C &(C::*copy) (const C &) = &C::operator=;
  C &(C::*move) (C &&) = &C::operator=;
}
