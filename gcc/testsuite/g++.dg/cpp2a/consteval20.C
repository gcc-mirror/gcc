// PR c++/102753
// { dg-do compile { target c++20 } }

struct S {
  consteval int foo () const { return 42; }
};

constexpr S s;

int
bar ()
{
  auto c = &S::foo;			// { dg-error ".c. uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
  constexpr auto d = &S::foo;
  static auto e = &S::foo;		// { dg-error ".e. uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
  return (s.*&S::foo) ();		// { dg-error "consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }
}

constexpr auto a = &S::foo;
auto b = &S::foo;			// { dg-error ".b. uses a consteval-only value" }
// { dg-message "taking address of an immediate function" "" { target *-*-* } .-1 }

consteval int
baz ()
{
  return (s.*&S::foo) ();
}

static_assert (baz () == 42);
